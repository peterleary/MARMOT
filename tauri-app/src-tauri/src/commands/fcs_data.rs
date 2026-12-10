//! Read a sample of cells from an FCS file's DATA segment, for the live
//! cofactor picker. The values must be exactly what the pipeline transforms,
//! so this follows flowCore's `read.FCS(transformation = FALSE,
//! truncate_max_range = FALSE)`:
//!
//! - `$DATATYPE` decides the type for every channel (F = 32-bit float,
//!   D = 64-bit float, I = unsigned integer). flowCore ignores FCS 3.2's
//!   per-channel `$PnDATATYPE`, so this does too.
//! - Integers are masked to the bits `$PnR` needs (flowCore does the same).
//! - Byte order from `$BYTEORD`; list mode (`$MODE L`) only.
//!
//! The cells are a seeded random sample, so the same files always give the
//! same picture.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::io::{BufReader, Read, Seek, SeekFrom};

/// The TEXT keywords, parsed strictly: a doubled delimiter inside a value is
/// a literal delimiter (FCS 3.x), and keys are upper-cased.
pub fn read_keywords(path: &str) -> Result<(HashMap<String, String>, [u8; 58]), String> {
    let mut f = fs::File::open(path).map_err(|e| format!("Cannot open '{}': {}", path, e))?;
    let mut header = [0u8; 58];
    f.read_exact(&mut header).map_err(|e| format!("FCS header read failed: {}", e))?;
    if !header.starts_with(b"FCS") {
        return Err(format!("'{}' is not an FCS file", path));
    }
    let off = |a: usize, b: usize| -> usize {
        std::str::from_utf8(&header[a..b]).ok().and_then(|s| s.trim().parse().ok()).unwrap_or(0)
    };
    let (ts, te) = (off(10, 18), off(18, 26));
    if ts == 0 || te < ts || te - ts > 16 * 1024 * 1024 {
        return Err("FCS TEXT segment offsets look invalid".into());
    }
    f.seek(SeekFrom::Start(ts as u64)).map_err(|e| e.to_string())?;
    let mut text = vec![0u8; te - ts + 1];
    f.read_exact(&mut text).map_err(|e| format!("TEXT read: {}", e))?;
    let delim = text[0];
    let mut fields: Vec<Vec<u8>> = vec![];
    let mut cur: Vec<u8> = vec![];
    let mut i = 1;
    while i < text.len() {
        if text[i] == delim {
            if i + 1 < text.len() && text[i + 1] == delim {
                cur.push(delim);
                i += 2;
                continue;
            }
            fields.push(std::mem::take(&mut cur));
        } else {
            cur.push(text[i]);
        }
        i += 1;
    }
    if !cur.is_empty() {
        fields.push(cur);
    }
    let mut kv = HashMap::new();
    for pair in fields.chunks(2) {
        if pair.len() == 2 {
            kv.insert(String::from_utf8_lossy(&pair[0]).trim().to_ascii_uppercase(),
                      String::from_utf8_lossy(&pair[1]).into_owned());
        }
    }
    Ok((kv, header))
}

/// Squash a name the way the pipeline lines files up: ignore capitals,
/// spaces, hyphens and underscores.
fn squash(s: &str) -> String {
    s.chars().filter(|c| !matches!(c, ' ' | '-' | '_')).flat_map(|c| c.to_lowercase()).collect()
}

/// One file's sample: for each wanted channel, its values (None when the
/// file lacks that channel).
pub struct FcsSample {
    pub n_total: usize,
    pub values: Vec<Option<Vec<f64>>>,
}

/// Wanted channels as (marker name, channel name). A file's channel is found
/// by its $PnN first, else by its marker name ($PnS), squashed.
pub fn read_fcs_sample(path: &str, wanted: &[(String, String)], n: usize, seed: u64) -> Result<FcsSample, String> {
    let (kv, header) = read_keywords(path)?;
    let get = |k: &str| kv.get(k).map(|s| s.trim().to_string());
    let par: usize = get("$PAR").and_then(|s| s.parse().ok()).ok_or("FCS file has no $PAR")?;
    let tot: usize = get("$TOT").and_then(|s| s.parse().ok()).ok_or("FCS file has no $TOT")?;
    if get("$MODE").map(|m| m.to_ascii_uppercase()) .is_some_and(|m| m != "L") {
        return Err("Only list-mode FCS files can be previewed".into());
    }
    let dtype = get("$DATATYPE").unwrap_or_default().to_ascii_uppercase();
    let little = match get("$BYTEORD").unwrap_or_default().replace(' ', "").as_str() {
        "1,2,3,4" | "1,2" => true,
        "4,3,2,1" | "2,1" => false,
        o => return Err(format!("Byte order '{}' can't be previewed", o)),
    };
    let bits: Vec<usize> = (1..=par)
        .map(|i| get(&format!("$P{}B", i)).and_then(|s| s.parse().ok()).unwrap_or(0))
        .collect();
    let width: Vec<usize> = match dtype.as_str() {
        "F" => vec![4; par],
        "D" => vec![8; par],
        "I" => {
            if bits.iter().any(|b| ![8, 16, 32, 64].contains(b)) {
                return Err("Integer FCS data with unusual bit widths can't be previewed".into());
            }
            bits.iter().map(|b| b / 8).collect()
        }
        o => return Err(format!("$DATATYPE '{}' can't be previewed", o)),
    };
    // Integers keep only the bits their range needs, as flowCore does
    let masks: Vec<u64> = (1..=par).map(|i| {
        let r: f64 = get(&format!("$P{}R", i)).and_then(|s| s.parse().ok()).unwrap_or(0.0);
        let used = if r > 0.0 { r.log2().ceil() as u32 } else { 64 };
        if dtype == "I" && used < (bits[i - 1] as u32) { (1u64 << used) - 1 } else { u64::MAX }
    }).collect();
    let row: usize = width.iter().sum();
    let col_off: Vec<usize> = width.iter().scan(0, |acc, w| { let o = *acc; *acc += w; Some(o) }).collect();

    // DATA offsets: the header's, or the keywords' when the header holds 0
    let hoff = |a: usize, b: usize| -> u64 {
        std::str::from_utf8(&header[a..b]).ok().and_then(|s| s.trim().parse().ok()).unwrap_or(0)
    };
    let mut begin = hoff(26, 34);
    if begin == 0 {
        begin = get("$BEGINDATA").and_then(|s| s.parse().ok()).ok_or("FCS file has no DATA offset")?;
    }

    // Which channels
    let names_n: Vec<String> = (1..=par).map(|i| get(&format!("$P{}N", i)).unwrap_or_default()).collect();
    let names_s: Vec<String> = (1..=par).map(|i| get(&format!("$P{}S", i)).unwrap_or_default()).collect();
    let cols: Vec<Option<usize>> = wanted.iter().map(|(marker, channel)| {
        names_n.iter().position(|x| x == channel)
            .or_else(|| { let m = squash(marker); names_s.iter().position(|x| !x.is_empty() && squash(x) == m) })
            .or_else(|| { let m = squash(marker); names_n.iter().position(|x| squash(x) == m) })
    }).collect();

    // Which cells: a seeded random sample, in file order
    let k = n.min(tot);
    let mut rng = seed ^ 0x9E37_79B9_7F4A_7C15;
    let mut next = || { rng ^= rng << 13; rng ^= rng >> 7; rng ^= rng << 17; rng };
    let mut pick: Vec<usize> = if k == tot {
        (0..tot).collect()
    } else {
        // Floyd's algorithm: k distinct indices
        let mut set = HashSet::with_capacity(k);
        for j in (tot - k)..tot {
            let t = (next() % (j as u64 + 1)) as usize;
            if !set.insert(t) { set.insert(j); }
        }
        set.into_iter().collect()
    };
    pick.sort_unstable();

    let file = fs::File::open(path).map_err(|e| e.to_string())?;
    let len = file.metadata().map(|m| m.len()).unwrap_or(0);
    if begin + (tot * row) as u64 > len {
        return Err("The FCS file is shorter than its header says".into());
    }
    let mut f = BufReader::new(file);
    let mut values: Vec<Vec<f64>> = cols.iter().map(|_| Vec::with_capacity(k)).collect();
    let mut buf = vec![0u8; row];
    for &r in &pick {
        f.seek(SeekFrom::Start(begin + (r * row) as u64)).map_err(|e| e.to_string())?;
        f.read_exact(&mut buf).map_err(|e| format!("DATA read: {}", e))?;
        for (v, c) in values.iter_mut().zip(&cols) {
            if let Some(c) = *c {
                let b = &buf[col_off[c]..col_off[c] + width[c]];
                v.push(decode(b, &dtype, little, masks[c]));
            }
        }
    }
    Ok(FcsSample {
        n_total: tot,
        values: values.into_iter().zip(&cols).map(|(v, c)| c.map(|_| v)).collect(),
    })
}

fn decode(b: &[u8], dtype: &str, little: bool, mask: u64) -> f64 {
    let mut a = [0u8; 8];
    let w = b.len();
    if little { a[..w].copy_from_slice(b); } else { for i in 0..w { a[i] = b[w - 1 - i]; } }
    match dtype {
        "F" => f32::from_le_bytes([a[0], a[1], a[2], a[3]]) as f64,
        "D" => f64::from_le_bytes(a),
        _ => (u64::from_le_bytes(a) & mask) as f64,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    struct Tmp(std::path::PathBuf);
    impl Tmp {
        fn new(tag: &str) -> Tmp {
            let d = std::env::temp_dir().join(format!("marmot-fcsdata-{}-{}", tag, std::process::id()));
            fs::create_dir_all(&d).unwrap();
            Tmp(d)
        }
        fn path(&self) -> &std::path::Path { &self.0 }
    }
    impl Drop for Tmp { fn drop(&mut self) { let _ = fs::remove_dir_all(&self.0); } }

    /// A small FCS 3.1 file: TEXT then DATA, header offsets filled in.
    fn write_fcs(path: &std::path::Path, kw: &[(&str, String)], data: &[u8]) {
        let mut text = String::from("|");
        for (k, v) in kw { text.push_str(&format!("{}|{}|", k, v.replace('|', "||"))); }
        let ts = 58;
        // DATA offsets go in the header, so the TEXT size doesn't depend on them
        let te = ts + text.len() - 1;
        let ds = te + 1;
        let de = ds + data.len() - 1;
        let header = format!("FCS3.1    {:>8}{:>8}{:>8}{:>8}{:>8}{:>8}", ts, te, ds, de, 0, 0);
        let mut f = fs::File::create(path).unwrap();
        f.write_all(header.as_bytes()).unwrap();
        f.write_all(text.as_bytes()).unwrap();
        f.write_all(data).unwrap();
    }

    fn base(par: usize, tot: usize, dtype: &str, order: &str, bits: usize) -> Vec<(&'static str, String)> {
        let mut kw: Vec<(&'static str, String)> = vec![
            ("$PAR", par.to_string()), ("$TOT", tot.to_string()), ("$MODE", "L".into()),
            ("$DATATYPE", dtype.into()), ("$BYTEORD", order.into()), ("$NOTE", "a|b".into())];
        for i in 1..=par {
            kw.push((Box::leak(format!("$P{}N", i).into_boxed_str()), format!("Ch{}-A", i)));
            kw.push((Box::leak(format!("$P{}S", i).into_boxed_str()), format!("CD{}", i)));
            kw.push((Box::leak(format!("$P{}B", i).into_boxed_str()), bits.to_string()));
            kw.push((Box::leak(format!("$P{}R", i).into_boxed_str()), "1024".into()));
        }
        kw
    }

    #[test]
    fn floats_little_endian_every_cell() {
        let dir = Tmp::new("t1");
        let p = dir.path().join("f.fcs");
        let mut data = vec![];
        for r in 0..5 { for c in 0..3 { data.extend_from_slice(&((r * 10 + c) as f32 - 7.5).to_le_bytes()); } }
        write_fcs(&p, &base(3, 5, "F", "1,2,3,4", 32), &data);
        let want = vec![("CD2".to_string(), "Ch2-A".to_string()), ("cd-3".to_string(), "nope".to_string()), ("X".into(), "Y".into())];
        let s = read_fcs_sample(p.to_str().unwrap(), &want, 100, 1).unwrap();
        assert_eq!(s.n_total, 5);
        assert_eq!(s.values[0].as_ref().unwrap(), &vec![-6.5, 3.5, 13.5, 23.5, 33.5]);
        // found by marker name, squashed
        assert_eq!(s.values[1].as_ref().unwrap(), &vec![-5.5, 4.5, 14.5, 24.5, 34.5]);
        assert!(s.values[2].is_none());
    }

    #[test]
    fn doubles_big_endian_and_sampling_is_seeded() {
        let dir = Tmp::new("t2");
        let p = dir.path().join("d.fcs");
        let mut data = vec![];
        for r in 0..1000 { for c in 0..2 { data.extend_from_slice(&((r * 2 + c) as f64 * 0.25).to_be_bytes()); } }
        write_fcs(&p, &base(2, 1000, "D", "4,3,2,1", 64), &data);
        let want = vec![("CD1".to_string(), "Ch1-A".to_string())];
        let a = read_fcs_sample(p.to_str().unwrap(), &want, 50, 7).unwrap();
        let b = read_fcs_sample(p.to_str().unwrap(), &want, 50, 7).unwrap();
        let v = a.values[0].as_ref().unwrap();
        assert_eq!(v.len(), 50);
        assert_eq!(v, b.values[0].as_ref().unwrap());
        // every value is a real cell's (row r, column 0 = r * 0.5), no repeats
        let mut rows: Vec<usize> = v.iter().map(|x| (x / 0.5) as usize).collect();
        assert!(v.iter().all(|x| (x / 0.5).fract() == 0.0));
        rows.dedup();
        assert_eq!(rows.len(), 50);
    }

    #[test]
    fn integers_masked_to_their_range() {
        let dir = Tmp::new("t3");
        let p = dir.path().join("i.fcs");
        // 16-bit, range 1024 → 10 bits used; 0xFFFF reads as 1023 in flowCore
        let data: Vec<u8> = [0xFFFFu16, 5, 1000, 0x0401].iter().flat_map(|x| x.to_le_bytes()).collect();
        write_fcs(&p, &base(1, 4, "I", "1,2", 16), &data);
        let s = read_fcs_sample(p.to_str().unwrap(), &[("CD1".into(), "Ch1-A".into())], 10, 1).unwrap();
        assert_eq!(s.values[0].as_ref().unwrap(), &vec![1023.0, 5.0, 1000.0, 1.0]);
    }

    #[test]
    fn doubled_delimiters_are_literal() {
        let dir = Tmp::new("t4");
        let p = dir.path().join("k.fcs");
        write_fcs(&p, &base(1, 1, "F", "1,2,3,4", 32), &1.5f32.to_le_bytes());
        let (kv, _) = read_keywords(p.to_str().unwrap()).unwrap();
        assert_eq!(kv["$NOTE"], "a|b");
        assert_eq!(kv["$P1S"], "CD1");
    }
}

/// Cross-check against flowCore (run by hand): every cell of every channel
/// of each file in MARMOT_FCS_CHECK (newline-separated paths) is written as
/// raw little-endian f64 to MARMOT_FCS_OUT/<n>.bin, for an R script to compare.
#[cfg(test)]
#[test]
#[ignore]
fn dump_for_flowcore_check() {
    let list = std::env::var("MARMOT_FCS_CHECK").unwrap();
    let out = std::path::PathBuf::from(std::env::var("MARMOT_FCS_OUT").unwrap());
    for (i, path) in list.lines().filter(|l| !l.trim().is_empty()).enumerate() {
        let (kv, _) = read_keywords(path).unwrap();
        let par: usize = kv["$PAR"].trim().parse().unwrap();
        let want: Vec<(String, String)> = (1..=par).map(|j| (String::new(), kv[&format!("$P{}N", j)].clone())).collect();
        let s = read_fcs_sample(path, &want, usize::MAX, 1).unwrap();
        let mut bytes = vec![];
        for v in &s.values { for x in v.as_ref().unwrap() { bytes.extend_from_slice(&x.to_le_bytes()); } }
        fs::write(out.join(format!("{}.bin", i + 1)), bytes).unwrap();
    }
}
