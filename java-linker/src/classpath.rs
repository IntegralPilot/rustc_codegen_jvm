//! Optional link-time check of every outside reference against a classpath.
//!
//! A wrong `#[jvm::...]` binding otherwise surfaces only when the JVM first
//! executes it, which for a game mod means inside the game.
use std::ffi::OsStr;
use std::io;
use std::path::Path;
use std::process::Command;

pub(crate) const VARIABLE: &str = "JVM_CHECK_CLASSPATH";
const CHECKER: &str = include_str!("ClasspathCheck.java");

pub(crate) fn check(jar: &Path, classpath: &OsStr) -> io::Result<()> {
    let directory = tempfile::tempdir()?;
    let source = directory.path().join("ClasspathCheck.java");
    std::fs::write(&source, CHECKER)?;
    let java = std::env::var_os("JAVA_HOME")
        .map(|home| Path::new(&home).join("bin").join("java"))
        .unwrap_or_else(|| "java".into());
    let output = Command::new(java)
        .arg(&source)
        .arg(jar)
        .arg(classpath)
        .output()?;
    if output.status.success() {
        return Ok(());
    }
    Err(io::Error::other(format!(
        "{VARIABLE} check failed:\n{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    )))
}
