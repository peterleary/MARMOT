use std::collections::HashMap;
use std::fs;
use std::io::{Read, Seek, SeekFrom};

use crate::process::new_command;

#[cfg_attr(feature = "desktop", tauri::command)]
pub fn read_reload_settings(path: String) -> Result<HashMap<String, String>, String> {
    let json_path = std::path::Path::new(&path).join("pipeline_settings.json");
    if !json_path.exists() {
        return Err("No pipeline_settings.json found".into());
    }
    let content = fs::read_to_string(&json_path).map_err(|e| e.to_string())?;
    serde_json::from_str(&content).map_err(|e| e.to_string())
}

#[cfg_attr(feature = "desktop", tauri::command)]
pub fn find_latest_results_dir(fcs_folder: String) -> Result<String, String> {
    let entries = std::fs::read_dir(&fcs_folder)
        .map_err(|e| format!("Cannot read folder: {}", e))?;

    let mut dirs: Vec<(std::path::PathBuf, std::time::SystemTime)> = entries
        .filter_map(|e| e.ok())
        .filter(|e| {
            e.file_name().to_string_lossy().starts_with("Results_Files_")
                && e.path().is_dir()
        })
        .filter_map(|e| {
            let path = e.path();
            let mtime = e.metadata().ok()?.modified().ok()?;
            Some((path, mtime))
        })
        .collect();

    dirs.sort_by(|a, b| b.1.cmp(&a.1));

    dirs.into_iter()
        .next()
        .map(|(p, _)| p.to_string_lossy().to_string())
        .ok_or_else(|| "No Results_Files_* directory found in the FCS folder".to_string())
}

#[cfg_attr(feature = "desktop", tauri::command)]
pub fn open_path(path: String) -> Result<(), String> {
    #[cfg(target_os = "macos")]
    {
        new_command("open")
            .arg(&path)
            .spawn()
            .map_err(|e| format!("Failed to open '{}': {}", path, e))?;
    }
    #[cfg(target_os = "linux")]
    {
        new_command("xdg-open")
            .arg(&path)
            .spawn()
            .map_err(|e| format!("Failed to open '{}': {}", path, e))?;
    }
    #[cfg(target_os = "windows")]
    {
        // `explorer <file>` doesn't reliably launch a file's default handler —
        // it opens File Explorer instead. `cmd /c start "" "<path>"` routes
        // through ShellExecute, which opens HTML in the default browser and
        // still handles directories correctly.
        new_command("cmd")
            .args(["/c", "start", "", &path])
            .spawn()
            .map_err(|e| format!("Failed to open '{}': {}", path, e))?;
    }
    Ok(())
}

#[derive(serde::Serialize, Debug, PartialEq)]
pub struct FcsMarker {
    /// $PnN — short/channel name (e.g. "FL1-A", "FSC-A", "Ce140Di")
    pub short_name: String,
    /// $PnS — long/reagent name (e.g. "CD3", "CD4"); empty if not set
    pub long_name: String,
    /// True for channels that are not markers (scatter, time, raw detectors,
    /// instrument flags and so on): excluded from the analysis panel.
    pub is_scatter: bool,
    /// Why it is not a marker ("scatter or time", "raw detector", "no marker
    /// name"...); empty for a marker.
    pub why: String,
}

/// Extended header info — marker list + `$TOT` (event count) + `$PAR`
/// (channel count). Returned by `peek_fcs_summary`; `peek_fcs_markers`
/// keeps the old marker-only shape for the existing marker dropdown path.
#[derive(serde::Serialize, Debug)]
pub struct FcsSummary {
    pub markers: Vec<FcsMarker>,
    pub n_cells: u64,
    pub n_params: u32,
    /// Compensated in Gate first, which keeps the matrix it applied here
    pub gate_compensated: bool,
}

/// Same parse as `peek_fcs_markers` but also extracts `$TOT`. Used by the
/// pre-flight check to estimate total cells + peak RAM.
pub fn read_fcs_summary(path: &str) -> Result<FcsSummary, String> {
    let (kv, par) = read_fcs_text_segment(path)?;
    let n_cells: u64 = kv
        .get("$TOT")
        .ok_or("FCS TEXT missing required $TOT keyword")?
        .trim()
        .parse()
        .map_err(|e: std::num::ParseIntError| format!("bad $TOT: {}", e))?;
    let markers = markers_from_kv(&kv, par);
    Ok(FcsSummary { markers, n_cells, n_params: par as u32, gate_compensated: kv.contains_key("MARMOT_COMPENSATION") })
}

/// Parse the TEXT segment of an FCS 2.0/3.0/3.1 file and return one entry
/// per parameter ($P1..$PnN/$PnS). Reads only the header + TEXT segment,
/// never loads the DATA segment — cheap even on multi-GB FCS files.
#[cfg_attr(feature = "desktop", tauri::command)]
pub fn peek_fcs_markers(path: String) -> Result<Vec<FcsMarker>, String> {
    let (kv, par) = read_fcs_text_segment(&path)?;
    Ok(markers_from_kv(&kv, par))
}

/// Parse the fixed 58-byte FCS header + the TEXT segment into a keyword map
/// and return `(kv, par)`. Shared helper used by both the marker-only and
/// the summary-with-cell-count entry points.
pub fn read_fcs_text_segment(path: &str) -> Result<(HashMap<String, String>, usize), String> {
    let mut f = fs::File::open(path)
        .map_err(|e| format!("Cannot open '{}': {}", path, e))?;

    // FCS header is 58 bytes fixed:
    //   0..6   version ("FCS3.1" / "FCS3.0" / "FCS2.0")
    //   6..10  4 spaces
    //  10..18  TEXT segment start offset (8 ASCII digits, space-padded)
    //  18..26  TEXT segment end offset (inclusive)
    //  26..34  DATA start, 34..42 DATA end, 42..50 ANALYSIS start, 50..58 ANALYSIS end
    let mut header = [0u8; 58];
    f.read_exact(&mut header)
        .map_err(|e| format!("FCS header read failed: {}", e))?;

    let version = std::str::from_utf8(&header[0..6]).unwrap_or("");
    if !version.starts_with("FCS") {
        return Err(format!("'{}' is not an FCS file (version field: {:?})", path, version));
    }

    let parse_off = |bytes: &[u8]| -> Result<usize, String> {
        let s = std::str::from_utf8(bytes)
            .map_err(|e| format!("offset decode: {}", e))?
            .trim();
        s.parse::<usize>()
            .map_err(|e| format!("bad offset {:?}: {}", s, e))
    };
    let text_start = parse_off(&header[10..18])?;
    let text_end = parse_off(&header[18..26])?;
    if text_end < text_start || text_start == 0 {
        return Err("FCS TEXT segment offsets look invalid".into());
    }

    // TEXT segment is typically a few KB. Guard against pathological values
    // (some older FCS writers punt the real offsets into keywords when the
    // 8-digit field is too small — we don't handle that rare case).
    let text_len = text_end - text_start + 1;
    if text_len > 4 * 1024 * 1024 {
        return Err(format!("FCS TEXT segment unexpectedly large ({} bytes)", text_len));
    }

    f.seek(SeekFrom::Start(text_start as u64))
        .map_err(|e| format!("seek to TEXT: {}", e))?;
    let mut text = vec![0u8; text_len];
    f.read_exact(&mut text)
        .map_err(|e| format!("TEXT read: {}", e))?;

    if text.is_empty() {
        return Err("Empty TEXT segment".into());
    }
    let delim = text[0];
    let parts: Vec<&[u8]> = text[1..].split(|&b| b == delim).filter(|p| !p.is_empty()).collect();

    let mut kv: HashMap<String, String> = HashMap::new();
    let mut i = 0;
    while i + 1 < parts.len() {
        let key = String::from_utf8_lossy(parts[i]).to_ascii_uppercase();
        let val = String::from_utf8_lossy(parts[i + 1]).into_owned();
        kv.insert(key, val);
        i += 2;
    }

    let par: usize = kv
        .get("$PAR")
        .ok_or("FCS TEXT missing required $PAR keyword")?
        .trim()
        .parse()
        .map_err(|e: std::num::ParseIntError| format!("bad $PAR: {}", e))?;

    Ok((kv, par))
}

pub fn markers_from_kv(kv: &HashMap<String, String>, par: usize) -> Vec<FcsMarker> {
    let instrument = kv.get("$CYT").map(|s| s.trim().to_string()).unwrap_or_default();
    let names: Vec<(String, String)> = (1..=par)
        .map(|n| (kv.get(&format!("$P{}N", n)).cloned().unwrap_or_default(),
                  kv.get(&format!("$P{}S", n)).cloned().unwrap_or_default()))
        .collect();
    // A file with no marker names at all (some instruments write none): the
    // no-name rule would leave nothing, so it is not used
    let has_names = names.iter().any(|(s, l)| has_own_name(s, l));
    names.into_iter().map(|(short, long)| {
        let why = channel_kind(&instrument, &short)
            .or_else(|| is_non_marker_channel(&short, &long).then(|| "scatter or time".to_string()))
            .or_else(|| (has_names && !has_own_name(&short, &long)).then(|| "no marker name".to_string()))
            .unwrap_or_default();
        FcsMarker { short_name: short, long_name: long, is_scatter: !why.is_empty(), why }
    }).collect()
}

/// A marker name of its own: $PnS set, and not just the channel name again
fn has_own_name(short: &str, long: &str) -> bool {
    let l = long.trim();
    !l.is_empty() && l != short.trim()
}

/// The table of channels that are never markers, per instrument. The master
/// is inst/extdata/instrument_channels.json; this is an identical copy.
fn instrument_table() -> &'static Vec<(String, String, String)> {
    static TABLE: std::sync::OnceLock<Vec<(String, String, String)>> = std::sync::OnceLock::new();
    TABLE.get_or_init(|| {
        let v: serde_json::Value = serde_json::from_str(include_str!("../../instrument_channels.json")).unwrap_or_default();
        let mut out = Vec::new();
        if let Some(insts) = v.get("instruments").and_then(|x| x.as_object()) {
            for (inst, chans) in insts {
                if let Some(chans) = chans.as_object() {
                    for (ch, kind) in chans {
                        out.push((inst.to_lowercase(), ch.clone(), kind.as_str().unwrap_or("").to_string()));
                    }
                }
            }
        }
        out
    })
}

/// The mark FlowJo puts in front of a channel's name when it exports a file
/// with compensation applied: "FJComp-" for a matrix made or edited in
/// FlowJo, "Comp-" for the one from the instrument. Returns the mark and the
/// channel's own name ("" and the name as it is when there is no mark).
pub fn comp_mark(channel: &str) -> (&'static str, &str) {
    let ch = channel.trim();
    for mark in ["FJComp-", "Comp-"] {
        if ch.len() > mark.len() && ch.is_char_boundary(mark.len()) && ch[..mark.len()].eq_ignore_ascii_case(mark) {
            return (mark, &ch[mark.len()..]);
        }
    }
    ("", ch)
}

/// What the table says a channel is on this instrument (or on any, "*").
/// A channel exported from FlowJo ("FJComp-UV1-A") is looked up under its
/// name as written, then under its own name ("UV1-A").
pub fn channel_kind(instrument: &str, channel: &str) -> Option<String> {
    let inst = instrument.to_lowercase();
    let ch = channel.trim();
    let (mark, own) = comp_mark(ch);
    let look = |name: &str| instrument_table().iter()
        .find(|(i, pat, _)| (i == &inst || i == "*") && glob_digits(pat, name))
        .map(|(_, _, k)| k.clone());
    look(ch).or_else(|| if mark.is_empty() { None } else { look(own) })
}

/// Match a channel name against a pattern where # stands for one or more digits
fn glob_digits(pattern: &str, name: &str) -> bool {
    fn go(p: &[u8], n: &[u8]) -> bool {
        match p.first() {
            None => n.is_empty(),
            Some(b'#') => {
                let digits = n.iter().take_while(|c| c.is_ascii_digit()).count();
                (1..=digits).any(|k| go(&p[1..], &n[k..]))
            }
            Some(c) => n.first() == Some(c) && go(&p[1..], &n[1..]),
        }
    }
    go(pattern.as_bytes(), name.as_bytes())
}

/// Decide whether a given FCS channel is a scatter / time / metadata
/// channel (i.e. not an actual marker to include in analysis). Checks
/// BOTH the short name ($PnN) and long name ($PnS) case-insensitively,
/// and covers:
///   - FSC/SSC prefixes and "Forward Scatter" / "Side Scatter" full forms
///   - Time, Event_length, Cell_length
///   - CyTOF metadata: Center, Offset, Width, Residual
///   - Misc: INDEX, EVENT (anything starting with "EVENT")
pub fn is_non_marker_channel(short: &str, long: &str) -> bool {
    let s = short.trim().to_ascii_uppercase();
    let l = long.trim().to_ascii_uppercase();
    // Prefix-based (either field starting with one of these)
    const PREFIXES: &[&str] = &["FSC", "SSC", "TIME", "EVENT", "INDEX"];
    for p in PREFIXES {
        if s.starts_with(p) || l.starts_with(p) {
            return true;
        }
    }
    // Exact (case-insensitive) matches — short and unambiguous
    const EXACT: &[&str] = &[
        "TIME",
        "EVENT_LENGTH",
        "EVENTLENGTH",
        "CELL_LENGTH",
        "CELLLENGTH",
        "CENTER",
        "OFFSET",
        "WIDTH",
        "RESIDUAL",
        "FLOW RATE",
    ];
    for e in EXACT {
        if s == *e || l == *e {
            return true;
        }
    }
    // Substring matches for the verbose scatter-name forms
    const CONTAINS: &[&str] = &["FORWARD SCATTER", "SIDE SCATTER"];
    for c in CONTAINS {
        if s.contains(c) || l.contains(c) {
            return true;
        }
    }
    false
}

/// Natural (human) sort: treat runs of digits as numbers, so "A2" < "A10"
/// and "export_A9 Well_009" < "export_A10 Well_010". Otherwise compares
/// case-insensitively, character by character.
pub fn natural_cmp(a: &str, b: &str) -> std::cmp::Ordering {
    use std::cmp::Ordering;
    let mut ai = a.chars().peekable();
    let mut bi = b.chars().peekable();
    loop {
        match (ai.peek().copied(), bi.peek().copied()) {
            (None, None) => return Ordering::Equal,
            (None, _) => return Ordering::Less,
            (_, None) => return Ordering::Greater,
            (Some(ac), Some(bc)) if ac.is_ascii_digit() && bc.is_ascii_digit() => {
                // Consume digit runs on both sides and compare numerically.
                // Use u128 to avoid overflow on pathologically long numbers.
                let mut a_num: u128 = 0;
                let mut b_num: u128 = 0;
                while let Some(&c) = ai.peek() {
                    if let Some(d) = c.to_digit(10) {
                        a_num = a_num.saturating_mul(10).saturating_add(d as u128);
                        ai.next();
                    } else { break; }
                }
                while let Some(&c) = bi.peek() {
                    if let Some(d) = c.to_digit(10) {
                        b_num = b_num.saturating_mul(10).saturating_add(d as u128);
                        bi.next();
                    } else { break; }
                }
                match a_num.cmp(&b_num) {
                    Ordering::Equal => continue,
                    ord => return ord,
                }
            }
            (Some(ac), Some(bc)) => {
                let al = ac.to_ascii_lowercase();
                let bl = bc.to_ascii_lowercase();
                match al.cmp(&bl) {
                    Ordering::Equal => { ai.next(); bi.next(); }
                    ord => return ord,
                }
            }
        }
    }
}

#[cfg_attr(feature = "desktop", tauri::command)]
pub fn scan_fcs_folder(path: String) -> Result<Vec<String>, String> {
    let entries = fs::read_dir(&path)
        .map_err(|e| format!("Failed to read directory '{}': {}", path, e))?;

    let mut fcs_files: Vec<String> = entries
        .filter_map(|entry| {
            let entry = entry.ok()?;
            let name = entry.file_name().to_string_lossy().to_string();
            if name.to_lowercase().ends_with(".fcs") {
                Some(name)
            } else {
                None
            }
        })
        .collect();

    fcs_files.sort_by(|a, b| natural_cmp(a, b));
    Ok(fcs_files)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sort(mut v: Vec<&str>) -> Vec<&str> {
        v.sort_by(|a, b| natural_cmp(a, b));
        v
    }

    #[test]
    fn natural_sort_well_plate_names() {
        let input = vec!["A10", "A1", "A2", "B10", "B1", "B2"];
        assert_eq!(sort(input), vec!["A1", "A2", "A10", "B1", "B2", "B10"]);
    }

    #[test]
    fn natural_sort_real_fcs_filenames() {
        let input = vec![
            "export_A1 Well_001_FMT013.fcs",
            "export_A10 Well_010_FMT013.fcs",
            "export_A2 Well_002_FMT013.fcs",
            "export_B1 Well_013_FMT013.fcs",
            "export_B10 Well_022_FMT013.fcs",
            "export_B2 Well_014_FMT013.fcs",
        ];
        assert_eq!(
            sort(input),
            vec![
                "export_A1 Well_001_FMT013.fcs",
                "export_A2 Well_002_FMT013.fcs",
                "export_A10 Well_010_FMT013.fcs",
                "export_B1 Well_013_FMT013.fcs",
                "export_B2 Well_014_FMT013.fcs",
                "export_B10 Well_022_FMT013.fcs",
            ]
        );
    }

    #[test]
    fn natural_sort_case_insensitive() {
        let input = vec!["bar", "Apple", "apple1", "Apple2"];
        // Case-insensitive lex on letters, numeric on digits.
        // "Apple" and "apple1" share prefix "apple"; then "" < "1", so Apple first.
        assert_eq!(sort(input), vec!["Apple", "apple1", "Apple2", "bar"]);
    }

    #[test]
    fn channel_table_copy_matches_master() {
        let master = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../inst/extdata/instrument_channels.json");
        if let Ok(m) = std::fs::read_to_string(&master) {
            assert_eq!(m, include_str!("../../instrument_channels.json"), "copy differs from inst/extdata");
        }
    }

    #[test]
    fn channel_table_patterns_and_instruments() {
        assert!(glob_digits("UV# (#)-A", "UV7 (450)-A"));
        assert!(!glob_digits("UV# (#)-A", "UV (450)-A"));
        assert!(!glob_digits("V#-A", "BV421-A"));
        assert_eq!(channel_kind("FACSDiscover S8", "UV7 (450)-H").as_deref(), Some("raw detector"));
        assert_eq!(channel_kind("facsdiscover s8", "LightLoss (Violet)-A").as_deref(), Some("light loss"));
        assert_eq!(channel_kind("Aurora", "YG10-A").as_deref(), Some("raw detector"));
        assert_eq!(channel_kind("LSRII", "V450-A"), None);
        assert_eq!(channel_kind("Anything", "umap_x").as_deref(), Some("added by analysis software"));
        // FlowJo's compensation mark is looked past
        assert_eq!(channel_kind("FACSDiscover S8", "FJComp-Autofluorescence_005-A").as_deref(), Some("autofluorescence"));
        assert_eq!(channel_kind("Aurora", "Comp-UV7-A").as_deref(), Some("raw detector"));
        assert_eq!(channel_kind("Anything", "FJComp-AF-A").as_deref(), Some("autofluorescence"));
        assert_eq!(channel_kind("LSRII", "FJComp-V450-A"), None);
        assert_eq!(comp_mark("fjcomp-BV421-A"), ("FJComp-", "BV421-A"));
        assert_eq!(comp_mark("Comp-PE-A"), ("Comp-", "PE-A"));
        assert_eq!(comp_mark("Compound-A"), ("", "Compound-A"));
        assert_eq!(comp_mark("Comp-"), ("", "Comp-"));
    }

    fn kv_of(cyt: &str, chans: &[(&str, &str)]) -> HashMap<String, String> {
        let mut kv = HashMap::new();
        kv.insert("$CYT".to_string(), cyt.to_string());
        for (i, (n, s)) in chans.iter().enumerate() {
            kv.insert(format!("$P{}N", i + 1), n.to_string());
            if !s.is_empty() { kv.insert(format!("$P{}S", i + 1), s.to_string()); }
        }
        kv
    }

    #[test]
    fn markers_need_a_name_of_their_own() {
        let kv = kv_of("FACSDiscover S8", &[("FSC-A", ""), ("BUV395-A", "CD45"), ("BV421-A", "BV421-A"),
                                           ("UV7 (450)-A", "UV7 (450)-A"), ("LightLoss (Violet)-A", "LightLoss (Violet)-A")]);
        let m = markers_from_kv(&kv, 5);
        let why: Vec<&str> = m.iter().map(|x| x.why.as_str()).collect();
        assert_eq!(why, vec!["scatter", "", "no marker name", "raw detector", "light loss"]);
        assert_eq!(m.iter().filter(|x| !x.is_scatter).count(), 1);
    }

    #[test]
    fn a_file_without_any_names_keeps_its_channels() {
        let kv = kv_of("LSRII", &[("FSC-A", ""), ("V450-A", ""), ("B515-A", "")]);
        let m = markers_from_kv(&kv, 3);
        assert_eq!(m.iter().filter(|x| !x.is_scatter).count(), 2);
    }

    #[test]
    fn natural_sort_multi_digit_runs() {
        let input = vec!["file_1", "file_100", "file_20", "file_3"];
        assert_eq!(sort(input), vec!["file_1", "file_3", "file_20", "file_100"]);
    }

    #[test]
    fn natural_sort_empty_and_single() {
        assert_eq!(natural_cmp("", ""), std::cmp::Ordering::Equal);
        assert_eq!(natural_cmp("", "a"), std::cmp::Ordering::Less);
        assert_eq!(natural_cmp("a", ""), std::cmp::Ordering::Greater);
    }

    #[test]
    fn non_marker_prefix_match_short_name() {
        assert!(is_non_marker_channel("FSC-A", ""));
        assert!(is_non_marker_channel("FSC-H", ""));
        assert!(is_non_marker_channel("SSC-A", ""));
        assert!(is_non_marker_channel("SSC-B-A", ""));
        assert!(is_non_marker_channel("Time", ""));
    }

    #[test]
    fn non_marker_prefix_match_long_name() {
        // Short name is a generic descriptor; long name is SSC-A
        assert!(is_non_marker_channel("V710-A", "SSC-A"));
        assert!(is_non_marker_channel("B1-A", "FSC-H"));
    }

    #[test]
    fn non_marker_full_word_scatter() {
        assert!(is_non_marker_channel("", "Forward Scatter"));
        assert!(is_non_marker_channel("", "Side Scatter"));
        assert!(is_non_marker_channel("FS Lin", "Forward Scatter Linear"));
    }

    #[test]
    fn non_marker_cytof_metadata() {
        assert!(is_non_marker_channel("Center", ""));
        assert!(is_non_marker_channel("Offset", ""));
        assert!(is_non_marker_channel("Width", ""));
        assert!(is_non_marker_channel("Residual", ""));
        assert!(is_non_marker_channel("Event_length", ""));
        assert!(is_non_marker_channel("Cell_length", ""));
    }

    /// Benchmark: time `peek_fcs_markers` across every .fcs file in a folder.
    /// Set MARMOT_BENCH_DIR to a folder path. Run with:
    ///   MARMOT_BENCH_DIR=/path/to/fcs cargo test --release --lib -- \
    ///     --ignored --nocapture peek_all_in_dir
    #[test]
    #[ignore]
    fn peek_all_in_dir() {
        let Ok(dir) = std::env::var("MARMOT_BENCH_DIR") else {
            println!("Set MARMOT_BENCH_DIR to a folder of .fcs files");
            return;
        };
        let mut files: Vec<std::path::PathBuf> = std::fs::read_dir(&dir)
            .expect("read_dir")
            .filter_map(|e| e.ok())
            .map(|e| e.path())
            .filter(|p| p.extension().map(|e| e.eq_ignore_ascii_case("fcs")).unwrap_or(false))
            .collect();
        files.sort();
        println!("\n=== {} — {} files ===", dir, files.len());
        let start = std::time::Instant::now();
        let mut total_channels = 0usize;
        for f in &files {
            let t0 = std::time::Instant::now();
            let markers = peek_fcs_markers(f.to_string_lossy().to_string())
                .expect("peek failed");
            let dt = t0.elapsed();
            total_channels += markers.len();
            println!("  {:>8.2} ms  {} ({} chans)", dt.as_secs_f64() * 1000.0,
                f.file_name().unwrap().to_string_lossy(), markers.len());
        }
        let total = start.elapsed();
        println!("TOTAL: {:.2} ms for {} files ({} channels parsed overall, mean {:.2} ms/file)",
            total.as_secs_f64() * 1000.0, files.len(), total_channels,
            total.as_secs_f64() * 1000.0 / files.len().max(1) as f64);
    }

    #[test]
    fn real_markers_are_not_scatter() {
        assert!(!is_non_marker_channel("APC-A", "CD80"));
        assert!(!is_non_marker_channel("BUV395-A", "CD45"));
        assert!(!is_non_marker_channel("Alexa Fluor 532-A", "CD8a"));
        assert!(!is_non_marker_channel("Ce140Di", "CD45"));
        assert!(!is_non_marker_channel("Y89Di", "CD45"));
    }
}
