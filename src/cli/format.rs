use std::{
    fs,
    io::{self, Write},
    path::PathBuf,
    sync::{Arc, atomic::AtomicI32},
};

use anstyle::{AnsiColor, Color, Style};
use futures::future::join_all;
use ropey::Rope;
use ts_query_ls::FormattingOptions;

use crate::{
    handlers::formatting,
    util::{get_scm_files, parse},
};

pub async fn format_paths(paths: &[PathBuf], check: bool, fmt_options: FormattingOptions) -> i32 {
    if paths.is_empty() {
        eprintln!("No paths were specified to be formatted. No work was done.");
        return 1;
    }

    format_files(get_scm_files(paths), check, fmt_options).await
}

pub fn format_stdin(check: bool, fmt_options: FormattingOptions) -> i32 {
    let contents = match io::read_to_string(io::stdin()) {
        Ok(contents) => contents,
        Err(error) => {
            eprintln!("Failed to read <stdin>: {error}");
            return 1;
        }
    };

    match format_input(&contents, "<stdin>", check, fmt_options) {
        Ok(Some(formatted)) => {
            let mut stdout = io::stdout().lock();
            if let Err(error) = stdout
                .write_all(formatted.as_bytes())
                .and_then(|()| stdout.flush())
            {
                eprintln!("Failed to write to stdout: {error}");
                return 1;
            }
            0
        }
        Ok(None) => 0,
        Err(()) => 1,
    }
}

pub(super) async fn format_files(
    scm_files: impl IntoIterator<Item = PathBuf>,
    check: bool,
    fmt_options: FormattingOptions,
) -> i32 {
    let exit_code = Arc::new(AtomicI32::new(0));
    let tasks = scm_files.into_iter().map(|path| {
        let exit_code = exit_code.clone();
        tokio::spawn(async move {
            let path_str = path.to_string_lossy();
            let Ok(contents) = fs::read_to_string(&path) else {
                eprintln!("Failed to read {path_str:?}");
                exit_code.store(1, std::sync::atomic::Ordering::Relaxed);
                return;
            };
            match format_input(&contents, &path_str, check, fmt_options) {
                Ok(Some(formatted)) => {
                    if fs::write(&path, formatted).is_err() {
                        exit_code.store(1, std::sync::atomic::Ordering::Relaxed);
                        eprint!("Failed to write to {path_str:?}");
                    }
                }
                Ok(None) => {}
                Err(()) => {
                    exit_code.store(1, std::sync::atomic::Ordering::Relaxed);
                }
            }
        })
    });
    join_all(tasks).await;
    exit_code.load(std::sync::atomic::Ordering::Relaxed)
}

fn format_input(
    contents: &str,
    source: &str,
    check: bool,
    fmt_options: FormattingOptions,
) -> Result<Option<String>, ()> {
    let rope = Rope::from(contents);
    let tree = parse(&rope, None);
    let Some(formatted) = formatting::format_document(&rope, &tree.root_node(), fmt_options) else {
        eprintln!("No formatting performed -- invalid syntax detected at {source:?}");
        return Err(());
    };
    if !check {
        return Ok(Some(formatted));
    }
    let mut edits = formatting::diffs(contents, &formatted, rope);
    if edits.next().is_some() {
        print_diff(contents, &formatted, source);
        return Err(());
    }
    Ok(None)
}

fn print_diff(contents: &str, formatted: &str, source: &str) {
    let use_color = std::env::var("NO_COLOR").map_or(true, |v| v.is_empty());
    let (red, green, blue, purple) = if use_color {
        (
            Some(AnsiColor::Red),
            Some(AnsiColor::Green),
            Some(AnsiColor::Blue),
            Some(AnsiColor::Magenta),
        )
    } else {
        (None, None, None, None)
    };
    eprintln!("{}", paint(purple, &format!("{source:?}:")));
    let patch = diffy::create_patch(contents, formatted).to_string();
    for line in patch.lines() {
        if line.starts_with("@@") {
            eprintln!("{}", paint(blue, line));
        } else if line.starts_with('-') {
            eprintln!("{}", paint(red, line));
        } else if line.starts_with('+') {
            eprintln!("{}", paint(green, line));
        } else {
            eprintln!("{line}");
        }
    }
    eprintln!();
}

pub fn paint(color: Option<impl Into<Color>>, text: &str) -> String {
    let style = Style::new().fg_color(color.map(Into::into));
    format!("{style}{text}{style:#}")
}
