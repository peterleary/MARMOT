use std::io::{BufRead, BufReader};
use std::process::Stdio;
use serde_json::json;
use crate::process::new_command;
use crate::process::runner::{enrich_path, strip_ansi, EventSink};

// Every function here reports through an EventSink (see process/runner.rs),
// as the pipeline does: the app's local server passes its event stream, so
// the install log reaches the page the same way the pipeline log does.

/// The Git ref (branch, tag or commit) of peterleary/MARMOT that "Install
/// MARMOT" installs. Pre-release builds install from the `v2` branch, because the
/// default branch and the r-universe still serve 1.3.2.
/// AT RELEASE: Empty this, so users get the released, ready-built package from
/// the r-universe.
const MARMOT_GIT_REF: &str = "v2";

/// Where MARMOT's ready-built packages live. Mirrors `marmot_repos()` in
/// R/setup_helpers.R, which cannot be called here because MARMOT is not
/// installed yet.
const MARMOT_R_UNIVERSE: &str = "https://peterleary.r-universe.dev";

/// The R code behind "Install MARMOT", written over several lines so it can be
/// read; `marmot_install_expr` folds it into one line. Rules for editing it:
/// single quotes only, and a `;` after every statement, closing braces
/// included, because the line breaks do not survive.
///
/// Nothing here needs a compiler or git, so it works on a Mac without the
/// Xcode Command Line Tools: base R's `install.packages()` takes ready-built
/// copies, and MARMOT itself (which has no compiled code) is fetched as a
/// source archive of `__REF__` from GitHub. With no ref, MARMOT comes
/// ready-built from the r-universe like everything else.
const MARMOT_INSTALL_R: &str = r#"
tryCatch({
  ref <- '__REF__';
  options(install.packages.compile.from.source = 'never', timeout = max(600, getOption('timeout')), warn = 1);
  lib <- .libPaths()[1];
  if (file.access(lib, 2) != 0 && nzchar(Sys.getenv('R_LIBS_USER'))) {
    dir.create(Sys.getenv('R_LIBS_USER'), recursive = TRUE, showWarnings = FALSE);
    .libPaths(c(Sys.getenv('R_LIBS_USER'), .libPaths()));
  };
  if (!requireNamespace('BiocManager', quietly = TRUE)) install.packages('BiocManager', repos = 'https://cloud.r-project.org');
  bioc <- tryCatch(BiocManager::repositories(), error = function(e) c(CRAN = 'https://cloud.r-project.org'));
  repos <- c(MARMOT = '__UNIVERSE__', bioc);
  if (nzchar(ref)) {
    cat('Installing MARMOT from peterleary/MARMOT@', ref, ' ...\n', sep = '');
    tmp <- tempfile('marmot_');
    dir.create(tmp);
    tgz <- file.path(tmp, 'MARMOT.tar.gz');
    ok <- tryCatch(utils::download.file(paste0('https://github.com/peterleary/MARMOT/archive/', ref, '.tar.gz'), tgz, mode = 'wb', quiet = TRUE) == 0, error = function(e) FALSE);
    if (!ok) stop('MARMOT could not be fetched from GitHub. Check the internet connection and try again.');
    con <- gzfile(tgz, 'rb');
    head <- readBin(con, 'raw', 1024);
    close(con);
    head <- rawToChar(head[head != as.raw(0)]);
    sha <- sub('comment=', '', regmatches(head, regexpr(paste0('comment=', strrep('[0-9a-f]', 40)), head)));
    suppressWarnings(utils::untar(tgz, exdir = tmp, tar = 'internal'));
    src <- dirname(list.files(tmp, pattern = '^DESCRIPTION$', recursive = TRUE, full.names = TRUE));
    src <- src[which.min(nchar(src))];
    if (!length(src)) stop('the download from GitHub does not look like MARMOT');
    ignore <- file.path(src, '.Rbuildignore');
    if (file.exists(ignore)) {
      pat <- readLines(ignore, warn = FALSE);
      pat <- pat[nzchar(pat)];
      all_files <- list.files(src, recursive = TRUE, all.files = TRUE, include.dirs = TRUE);
      hit <- Reduce(`|`, lapply(pat, grepl, all_files, perl = TRUE, ignore.case = TRUE), logical(length(all_files)));
      unlink(file.path(src, all_files[hit]), recursive = TRUE);
    };
    desc <- read.dcf(file.path(src, 'DESCRIPTION'));
    want <- unname(desc[1, 'Version']);
    dep <- unlist(strsplit(desc[1, intersect(c('Depends', 'Imports', 'LinkingTo'), colnames(desc))], ','));
    dep <- gsub('[[:space:]]', '', dep);
    dep <- dep[nzchar(dep)];
    pkg <- sub('[(].*$', '', dep);
    min_v <- ifelse(grepl('>=', dep, fixed = TRUE), gsub('^.*>=|[)]$', '', dep), NA);
    keep <- !pkg %in% c('R', rownames(utils::installed.packages(priority = 'base')));
    pkg <- pkg[keep];
    min_v <- min_v[keep];
    have <- function(p, v) { cur <- tryCatch(utils::packageVersion(p), error = function(e) NULL); !is.null(cur) && (is.na(v) || cur >= v) };
    need <- pkg[!mapply(have, pkg, min_v)];
    if (length(need)) {
      cat('Installing ', length(need), ' package(s) MARMOT needs, ready-built: ', paste(need, collapse = ', '), '\n', sep = '');
      utils::install.packages(need, repos = repos);
    };
    still <- pkg[!mapply(have, pkg, min_v)];
    if (length(still)) stop('these packages could not be installed: ', paste(still, collapse = ', '));
    if (length(sha)) cat('RemoteType: github\nRemoteHost: api.github.com\nRemoteUsername: peterleary\nRemoteRepo: MARMOT\nRemoteRef: ', ref, '\nRemoteSha: ', sha, '\n', sep = '', file = file.path(src, 'DESCRIPTION'), append = TRUE);
    cat('Installing MARMOT ', want, ' ...\n', sep = '');
    utils::install.packages(src, repos = NULL, type = 'source');
  } else {
    cat('Installing MARMOT ...\n');
    want <- '';
    sha <- character();
    utils::install.packages('MARMOT', repos = repos);
  };
  got <- tryCatch(as.character(utils::packageVersion('MARMOT')), error = function(e) '');
  if (!nzchar(got)) stop('the MARMOT package did not install');
  if (nzchar(want) && got != want) stop('MARMOT ', want, ' did not install (MARMOT ', got, ' is what R finds)');
  cat('\nMARMOT ', got, if (length(sha)) paste0(' (', ref, ', commit ', substr(sha, 1, 7), ')'), ' installed successfully.\n', sep = '');
}, error = function(e) {
  cat('\nMARMOT could not be installed: ', conditionMessage(e), '\n', sep = '');
  quit(save = 'no', status = 1);
})
"#;

/// Build the R expression that installs MARMOT, as one line for `Rscript -e`.
/// Dependencies come ready-built from MARMOT's r-universe, CRAN and
/// Bioconductor (the same repositories as `marmot_repos()`); MARMOT itself
/// comes from GitHub at `git_ref`, or from the r-universe when it is empty.
fn marmot_install_expr(git_ref: &str) -> String {
    MARMOT_INSTALL_R
        .lines()
        .map(str::trim)
        .filter(|line| !line.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
        .replace("__REF__", git_ref.trim())
        .replace("__UNIVERSE__", MARMOT_R_UNIVERSE)
}

/// Build the R expression that runs `MARMOT::check_setup()`. If it fails, the
/// user is pointed back to the Install MARMOT button.
fn check_setup_expr() -> String {
    "if (!requireNamespace('MARMOT', quietly=TRUE)) { cat('MARMOT is not installed yet.\\nClick \"Install MARMOT\" below to install it.\\n') } else { tryCatch(MARMOT::check_setup(), error = function(e) cat('check_setup() failed:', conditionMessage(e), '\\nYour MARMOT version may be outdated. Click \"Install MARMOT\" below to reinstall it.\\n')) }".to_string()
}

/// Internal helper: spawn a command, stream lines to `event_log`, emit `event_done` on completion.
fn spawn_streamed<S: EventSink>(
    app: S,
    program: String,
    args: Vec<String>,
    event_log: &'static str,
    event_done: &'static str,
) {
    std::thread::spawn(move || {
        let enriched_path = enrich_path();
        let mut child = match new_command(&program)
            .args(&args)
            .env("PATH", &enriched_path)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
        {
            Ok(c) => c,
            Err(e) => {
                app.send(event_log, json!(format!("ERROR: {}", e)));
                app.send(event_done, json!({"success": false}));
                return;
            }
        };

        let stdout_handle = child.stdout.take().map(|stdout| {
            let app2 = app.clone();
            std::thread::spawn(move || {
                for line in BufReader::new(stdout).lines().flatten() {
                    app2.send(event_log, json!(strip_ansi(&line)));
                }
            })
        });
        let stderr_handle = child.stderr.take().map(|stderr| {
            let app2 = app.clone();
            std::thread::spawn(move || {
                for line in BufReader::new(stderr).lines().flatten() {
                    app2.send(event_log, json!(strip_ansi(&line)));
                }
            })
        });

        let result = child.wait();

        // Drain reader threads before signalling completion
        if let Some(h) = stdout_handle { let _ = h.join(); }
        if let Some(h) = stderr_handle { let _ = h.join(); }

        match result {
            Ok(status) => {
                let ok = status.success();
                app.send(
                    event_log,
                    json!(if ok {
                        "Done.".to_string()
                    } else {
                        format!("Exited with code {}", status.code().unwrap_or(-1))
                    }),
                );
                app.send(event_done, json!({"success": ok}));
            }
            Err(e) => {
                app.send(event_log, json!(format!("Error: {}", e)));
                app.send(event_done, json!({"success": false}));
            }
        }
    });
}

/// Internal helper: spawn Rscript with `r_expr`, stream lines to "install-log",
/// emit "install-done" on completion.
fn spawn_r_expr<S: EventSink>(app: S, rscript_path: String, r_expr: String) {
    spawn_streamed(
        app,
        rscript_path,
        vec!["-e".to_string(), r_expr],
        "install-log",
        "install-done",
    );
}

/// Install the MARMOT R package from GitHub, at `MARMOT_GIT_REF`.
pub fn run_install_marmot<S: EventSink>(app: S, rscript_path: String) -> Result<(), String> {
    let r_expr = marmot_install_expr(MARMOT_GIT_REF);
    spawn_r_expr(app, rscript_path, r_expr);
    Ok(())
}

/// Install extras on top of MARMOT (optional R packages + Python env).
pub fn run_install_extras<S: EventSink>(
    app: S,
    rscript_path: String,
    include_suggests: bool,
    include_python: bool,
) -> Result<(), String> {
    let r_expr = format!(
        "if (!requireNamespace('MARMOT',quietly=TRUE)) {{ \
  stop('MARMOT is not installed yet. Click \"Install MARMOT\" first.') \
}}; \
MARMOT::install_marmot_extras(include_suggests={suggests},include_python={python})",
        suggests = if include_suggests { "TRUE" } else { "FALSE" },
        python = if include_python { "TRUE" } else { "FALSE" },
    );
    spawn_r_expr(app, rscript_path, r_expr);
    Ok(())
}

/// Run MARMOT::check_setup() and stream its output to the install log.
pub fn run_check_setup<S: EventSink>(app: S, rscript_path: String) -> Result<(), String> {
    spawn_r_expr(app, rscript_path, check_setup_expr());
    Ok(())
}

/// Quick synchronous check of which optional packages are available.
/// Returns a JSON object with bool flags for each optional package/feature.
/// Delegates to `get_r_status` so we only keep one R-probe script — the
/// version/marmot fields it also returns are discarded here.
pub fn query_installed_packages(rscript_path: String) -> serde_json::Value {
    let fallback = serde_json::json!({
        "Rphenograph": false, "PeacoQC": false, "flowAI": false,
        "PARC": false, "pacmap": false
    });
    match crate::process::runner::get_r_status(&rscript_path) {
        Ok((_, _, pkgs)) => pkgs,
        Err(_) => fallback,
    }
}

/// Install Quarto automatically using the platform's package manager.
/// Streams progress to "quarto-install-log", emits "quarto-install-done".
/// Returns Err("no_method") if no suitable package manager is found.
pub fn install_quarto<S: EventSink>(app: S) -> Result<(), String> {
    let enriched_path = enrich_path();

    #[cfg(target_os = "macos")]
    {
        // Try brew first, fall back to direct .pkg download from GitHub
        let brew = new_command("which")
            .arg("brew")
            .env("PATH", &enriched_path)
            .output();
        match brew {
            Ok(out) if out.status.success() => {
                let brew_path = String::from_utf8_lossy(&out.stdout).trim().to_string();
                app.send("quarto-install-log", json!("Found Homebrew, installing Quarto..."));
                spawn_streamed(
                    app,
                    brew_path,
                    vec!["install".to_string(), "--cask".to_string(), "quarto".to_string()],
                    "quarto-install-log",
                    "quarto-install-done",
                );
                Ok(())
            }
            _ => {
                // No Homebrew — download .pkg from GitHub releases and open native installer
                let home = crate::process::runner::home_dir();
                let script = format!(
                    r#"set -e
echo "Detecting latest Quarto release..."
REDIR=$(curl -sI https://github.com/quarto-dev/quarto-cli/releases/latest 2>/dev/null | grep -i '^location:' | tr -d '\r')
VER=$(echo "$REDIR" | sed -n 's|.*/v\([0-9][0-9.]*\).*|\1|p')
if [ -z "$VER" ]; then
  echo "ERROR: Could not detect latest Quarto version"
  exit 1
fi
echo "Downloading Quarto v$VER..."
URL="https://github.com/quarto-dev/quarto-cli/releases/download/v$VER/quarto-$VER-macos.pkg"
PKG="{home}/Downloads/quarto-$VER-macos.pkg"
curl -L -o "$PKG" "$URL"
echo "Opening macOS installer..."
open "$PKG"
echo "The Quarto installer should now be open. Follow the prompts to install."
"#,
                    home = home
                );
                app.send("quarto-install-log", json!("Downloading Quarto installer from GitHub..."));
                spawn_streamed(
                    app,
                    "sh".to_string(),
                    vec!["-c".to_string(), script],
                    "quarto-install-log",
                    "quarto-install-done",
                );
                Ok(())
            }
        }
    }

    #[cfg(target_os = "linux")]
    {
        // Check if curl is available
        let curl = new_command("which")
            .arg("curl")
            .env("PATH", &enriched_path)
            .output();
        match curl {
            Ok(out) if out.status.success() => {
                let home = crate::process::runner::home_dir();
                let script = format!(
                    r#"set -e
echo "Detecting latest Quarto release..."
REDIR=$(curl -sI https://github.com/quarto-dev/quarto-cli/releases/latest 2>/dev/null | grep -i '^location:' | tr -d '\r')
VER=$(echo "$REDIR" | grep -oP 'v\K[0-9]+\.[0-9]+\.[0-9]+')
if [ -z "$VER" ]; then
  echo "ERROR: Could not detect latest Quarto version"
  exit 1
fi
echo "Downloading Quarto v$VER..."
ARCH=$(uname -m)
if [ "$ARCH" = "aarch64" ] || [ "$ARCH" = "arm64" ]; then
  SUFFIX="linux-arm64"
else
  SUFFIX="linux-amd64"
fi
URL="https://github.com/quarto-dev/quarto-cli/releases/download/v$VER/quarto-$VER-$SUFFIX.tar.gz"
mkdir -p "{home}/.local/opt" "{home}/.local/bin"
curl -L "$URL" | tar xz -C "{home}/.local/opt/"
ln -sf "{home}/.local/opt/quarto-$VER/bin/quarto" "{home}/.local/bin/quarto"
echo "Quarto v$VER installed to {home}/.local/bin/quarto"
"#,
                    home = home
                );
                app.send("quarto-install-log", json!("Installing Quarto from GitHub releases..."));
                spawn_streamed(
                    app,
                    "sh".to_string(),
                    vec!["-c".to_string(), script],
                    "quarto-install-log",
                    "quarto-install-done",
                );
                Ok(())
            }
            _ => Err("no_method".to_string()),
        }
    }

    #[cfg(target_os = "windows")]
    {
        // Try winget first, fall back to direct .exe download from GitHub
        let winget = new_command("where")
            .arg("winget")
            .env("PATH", &enriched_path)
            .output();
        match winget {
            Ok(out) if out.status.success() => {
                app.send("quarto-install-log", json!("Installing Quarto via winget..."));
                spawn_streamed(
                    app,
                    "winget".to_string(),
                    vec![
                        "install".to_string(),
                        "--id".to_string(),
                        "Posit.Quarto".to_string(),
                        "--source".to_string(),
                        "winget".to_string(),
                        "--accept-package-agreements".to_string(),
                        "--accept-source-agreements".to_string(),
                    ],
                    "quarto-install-log",
                    "quarto-install-done",
                );
                Ok(())
            }
            _ => {
                // No winget — download .exe installer from GitHub releases via PowerShell
                let script = r#"
$ErrorActionPreference = 'Stop'
Write-Output 'Detecting latest Quarto release...'
$headers = @{}
try { $headers = (Invoke-WebRequest -Uri 'https://github.com/quarto-dev/quarto-cli/releases/latest' -MaximumRedirection 0 -ErrorAction SilentlyContinue).Headers } catch { $headers = $_.Exception.Response.Headers }
$location = if ($headers['Location']) { $headers['Location'] } else { $_.Exception.Response.Headers.Location.ToString() }
if ($location -match 'v(\d+\.\d+\.\d+)') { $ver = $Matches[1] } else { Write-Error 'Could not detect latest Quarto version'; exit 1 }
Write-Output "Downloading Quarto v$ver..."
$url = "https://github.com/quarto-dev/quarto-cli/releases/download/v$ver/quarto-$ver-win.exe"
$exe = "$env:TEMP\quarto-$ver-win.exe"
Invoke-WebRequest -Uri $url -OutFile $exe
Write-Output 'Opening Quarto installer...'
Start-Process $exe
Write-Output 'The Quarto installer should now be open. Follow the prompts to install.'
"#;
                app.send("quarto-install-log", json!("Downloading Quarto installer from GitHub..."));
                spawn_streamed(
                    app,
                    "powershell".to_string(),
                    vec!["-NoProfile".to_string(), "-Command".to_string(), script.to_string()],
                    "quarto-install-log",
                    "quarto-install-done",
                );
                Ok(())
            }
        }
    }

    #[cfg(not(any(target_os = "macos", target_os = "linux", target_os = "windows")))]
    {
        Err("no_method".to_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn install_expr_installs_the_pre_release_branch() {
        let expr = marmot_install_expr("v2");
        assert!(expr.contains("ref <- 'v2';"));
        assert!(expr.contains("'https://github.com/peterleary/MARMOT/archive/', ref, '.tar.gz'"));
        assert!(expr.contains("MARMOT = 'https://peterleary.r-universe.dev'"));
        assert!(expr.contains("BiocManager::repositories()"));
        assert!(expr.contains("utils::packageVersion('MARMOT')"));
        assert!(!expr.contains("__"));
    }

    #[test]
    fn install_expr_needs_no_compiler_and_no_git() {
        let expr = marmot_install_expr("v2");
        assert!(!expr.contains("pak"));
        assert!(!expr.contains("remotes::"));
        assert!(expr.contains("install.packages.compile.from.source = 'never'"));
    }

    #[test]
    fn install_expr_empty_ref_installs_from_the_r_universe() {
        for empty in ["", "  "] {
            let expr = marmot_install_expr(empty);
            assert!(expr.contains("ref <- '';"));
            assert!(expr.contains("utils::install.packages('MARMOT', repos = repos)"));
        }
    }

    #[test]
    fn install_expr_fails_loudly() {
        let expr = marmot_install_expr("v2");
        assert!(expr.contains("MARMOT could not be installed"));
        assert!(expr.contains("quit(save = 'no', status = 1)"));
    }

    #[test]
    fn install_expr_is_one_line_with_safe_quotes() {
        let expr = marmot_install_expr(MARMOT_GIT_REF);
        // Single quotes only, and an even number of them; one line; the
        // newlines R prints are still written as backslash-n.
        assert!(!expr.contains('"'));
        assert_eq!(expr.matches('\'').count() % 2, 0);
        assert!(!expr.contains('\n'));
        assert!(expr.contains("\\n"));
        assert_eq!(expr.matches('(').count(), expr.matches(')').count());
        assert_eq!(expr.matches('{').count(), expr.matches('}').count());
        // Folded onto one line, a closing brace must be followed by `;`, `)`,
        // `,` or `else`, or R cannot tell where the statement ends.
        for (i, _) in expr.match_indices('}') {
            let rest = expr[i + 1..].trim_start();
            assert!(
                rest.is_empty()
                    || rest.starts_with(';')
                    || rest.starts_with(')')
                    || rest.starts_with(',')
                    || rest.starts_with("else"),
                "closing brace not ended: {}",
                &rest[..rest.len().min(40)]
            );
        }
    }

    #[test]
    fn check_setup_expr_points_to_the_install_button() {
        let expr = check_setup_expr();
        assert!(expr.contains("MARMOT::check_setup()"));
        assert!(expr.contains("Click \"Install MARMOT\" below to reinstall it."));
        assert!(!expr.contains("pak"));
        assert_eq!(expr.matches('{').count(), expr.matches('}').count());
    }

    #[test]
    fn the_shipped_ref_is_the_pre_release_branch() {
        // AT RELEASE: This test changes with MARMOT_GIT_REF.
        assert_eq!(MARMOT_GIT_REF, "v2");
    }
}
