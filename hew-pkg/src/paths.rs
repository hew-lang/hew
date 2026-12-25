use std::path::{Path, PathBuf};

/// Return the user's home directory, preferring `$HOME` (Unix) then
/// `%USERPROFILE%` (Windows). Falls back to `std::env::temp_dir()` so callers
/// always get a usable path regardless of platform.
#[must_use]
pub fn home_dir() -> PathBuf {
    std::env::var("HOME")
        .or_else(|_| std::env::var("USERPROFILE"))
        .map_or_else(|_| std::env::temp_dir(), PathBuf::from)
}

/// Return the Hew package-manager home directory.
///
/// `HEW_HOME` overrides the default `~/.hew` when set. This is the one
/// choke point for package-manager state: config, the local registry cache,
/// the index, signing keys, and credentials all resolve through this
/// function rather than reading `HEW_HOME` themselves.
#[must_use]
pub fn hew_home() -> PathBuf {
    std::env::var("HEW_HOME").map_or_else(|_| home_dir().join(".hew"), PathBuf::from)
}

/// `path` as Hew shows it to people and writes it to `hew.toml` and
/// `hew.lock`: components joined by `/`, which every platform reads, so a
/// suggestion can be pasted and a manifest moves between hosts. A verbatim
/// Windows path (`\\?\...`) only works with `\`, and is kept as it is.
#[must_use]
pub fn portable(path: &Path) -> String {
    use std::path::Component;
    let mut text = String::new();
    for component in path.components() {
        match component {
            Component::Prefix(prefix) if prefix.kind().is_verbatim() => {
                return path.to_string_lossy().into_owned();
            }
            Component::Prefix(prefix) => {
                text.push_str(&prefix.as_os_str().to_string_lossy().replace('\\', "/"));
            }
            Component::RootDir => text.push('/'),
            other => {
                if !text.is_empty() && !text.ends_with('/') {
                    text.push('/');
                }
                text.push_str(&other.as_os_str().to_string_lossy());
            }
        }
    }
    if text.is_empty() {
        text.push('.');
    }
    text
}

pub(crate) fn package_link(base: &Path, package_name: &str) -> Result<PathBuf, String> {
    if !crate::package_name::is_valid(package_name) {
        return Err(crate::package_name::invalid_message(package_name));
    }

    Ok(package_name
        .split('.')
        .fold(base.to_path_buf(), |path, segment| path.join(segment)))
}

/// The installed package, below `base`, that `link` would sit inside when
/// that package is a link to a path dependency's source. Writing or
/// removing `link` there would change that source.
pub(crate) fn linked_package_above(base: &Path, link: &Path) -> Option<String> {
    let mut ancestor = link.parent()?;
    while ancestor != base && ancestor.starts_with(base) {
        if std::fs::symlink_metadata(ancestor).is_ok_and(|meta| meta.file_type().is_symlink()) {
            let segments = ancestor.strip_prefix(base).ok()?.components();
            return Some(
                segments
                    .map(|segment| segment.as_os_str().to_string_lossy())
                    .collect::<Vec<_>>()
                    .join("."),
            );
        }
        ancestor = ancestor.parent()?;
    }
    None
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;
    use std::sync::Mutex;

    use super::{hew_home, portable};

    #[test]
    fn portable_paths_join_with_forward_slashes() {
        let joined = std::path::Path::new("..").join("ws").join("util");
        assert_eq!(portable(&joined), "../ws/util");
        assert_eq!(portable(std::path::Path::new("./util")), "./util");
        assert_eq!(portable(std::path::Path::new("")), ".");
        assert_eq!(portable(std::path::Path::new("/srv/pkg")), "/srv/pkg");
        #[cfg(windows)]
        {
            assert_eq!(portable(std::path::Path::new(r"C:\src\pkg")), "C:/src/pkg");
            assert_eq!(
                portable(std::path::Path::new(r"\\host\share\pkg")),
                "//host/share/pkg"
            );
            assert_eq!(portable(std::path::Path::new(r"\\?\C:\src")), r"\\?\C:\src");
        }
    }

    // Serialize env-var–mutating tests: `std::env::set_var` / `remove_var`
    // are not thread-safe when multiple tests share the same process.
    static ENV_LOCK: Mutex<()> = Mutex::new(());

    #[test]
    fn hew_home_honours_env() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::set_var("HEW_HOME", "/tmp/custom-hew-home");
        let resolved = hew_home();
        std::env::remove_var("HEW_HOME");
        assert_eq!(resolved, PathBuf::from("/tmp/custom-hew-home"));
    }

    #[test]
    fn hew_home_defaults_when_env_absent() {
        let _guard = ENV_LOCK.lock().unwrap();
        std::env::remove_var("HEW_HOME");
        let resolved = hew_home();
        assert!(resolved.ends_with(".hew"));
    }
}
