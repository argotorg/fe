use camino::{Utf8Path, Utf8PathBuf};
#[cfg(any(unix, windows))]
use common::file::MAX_ASSET_BYTES;
use common::paths::{file_url_to_utf8_path, glob_pattern};
use glob::glob;
use std::io;
use std::path::{Path, PathBuf};
use std::sync::Arc;
use std::{fmt, fs};
use url::Url;

use crate::Resolver;

#[derive(Clone)]
pub struct FilesResolver {
    pub file_patterns: Vec<String>,
    pub required_files: Vec<RequiredFile>,
    pub required_directories: Vec<RequiredDirectory>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RequiredFile {
    pub path: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RequiredDirectory {
    pub path: String,
}

#[derive(Debug)]
pub struct File {
    pub path: Utf8PathBuf,
    pub content: String,
}

#[derive(Debug)]
pub struct FilesResource {
    pub files: Vec<File>,
}

#[derive(Debug)]
pub enum FilesResolutionError {
    DirectoryDoesNotExist(Url),
    GlobError(glob::GlobError),
    PatternError(glob::PatternError),
    IoError(io::Error),
}

#[derive(Debug)]
pub enum FilesResolutionDiagnostic {
    SkippedNonUtf8(PathBuf),
    FileIoError(Utf8PathBuf, io::Error),
    RequiredFileMissing(Url, String),
    RequiredDirectoryMissing(Url, String),
}

impl fmt::Display for FilesResolutionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FilesResolutionError::DirectoryDoesNotExist(url) => {
                write!(f, "Directory does not exist: {url}")
            }
            FilesResolutionError::GlobError(err) => {
                write!(f, "Glob pattern error: {err}")
            }
            FilesResolutionError::PatternError(err) => {
                write!(f, "Pattern error: {err}")
            }
            FilesResolutionError::IoError(err) => {
                write!(f, "IO error: {err}")
            }
        }
    }
}

impl std::error::Error for FilesResolutionError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            FilesResolutionError::GlobError(err) => Some(err),
            FilesResolutionError::PatternError(err) => Some(err),
            FilesResolutionError::IoError(err) => Some(err),
            _ => None,
        }
    }
}

impl fmt::Display for FilesResolutionDiagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FilesResolutionDiagnostic::SkippedNonUtf8(path) => {
                write!(f, "Skipped non-UTF8 file: {}", path.display())
            }
            FilesResolutionDiagnostic::FileIoError(path, err) => {
                write!(f, "IO error reading file {path}: {err}")
            }
            FilesResolutionDiagnostic::RequiredFileMissing(url, path) => {
                write!(f, "Missing required file '{path}' in ingot at {url}")
            }
            FilesResolutionDiagnostic::RequiredDirectoryMissing(url, path) => {
                write!(f, "Missing required directory '{path}' in ingot at {url}")
            }
        }
    }
}

impl FilesResolutionDiagnostic {
    pub fn url(&self) -> Option<&Url> {
        match self {
            FilesResolutionDiagnostic::SkippedNonUtf8(_) => None,
            FilesResolutionDiagnostic::FileIoError(_, _) => None,
            FilesResolutionDiagnostic::RequiredFileMissing(url, _) => Some(url),
            FilesResolutionDiagnostic::RequiredDirectoryMissing(url, _) => Some(url),
        }
    }
}

impl Default for FilesResolver {
    fn default() -> Self {
        Self::new()
    }
}

impl FilesResolver {
    pub fn new() -> Self {
        Self {
            file_patterns: vec![],
            required_files: vec![],
            required_directories: vec![],
        }
    }

    pub fn with_patterns(patterns: &[&str]) -> Self {
        Self {
            file_patterns: patterns.iter().map(|p| p.to_string()).collect(),
            required_files: vec![],
            required_directories: vec![],
        }
    }

    pub fn with_required_file(mut self, path: &str) -> Self {
        self.required_files.push(RequiredFile {
            path: path.to_string(),
        });
        self
    }

    pub fn with_required_directory(mut self, path: &str) -> Self {
        self.required_directories.push(RequiredDirectory {
            path: path.to_string(),
        });
        self
    }

    pub fn with_pattern(mut self, pattern: &str) -> Self {
        self.file_patterns.push(pattern.to_string());
        self
    }
}

pub fn read_file_text(path: &Path) -> Result<String, io::Error> {
    fs::read_to_string(path)
}

pub fn path_exists(path: &Path) -> bool {
    fs::metadata(path).is_ok()
}

/// Errors encountered when loading a manifest-declared compile-time asset from disk.
#[derive(Debug)]
pub enum AssetReadError {
    InvalidIngotRoot,
    NotFound,
    SymlinkRefused,
    OutsideIngotRoot,
    NotRegularFile,
    TooLarge { size: usize, max: usize },
    Io(io::Error),
}

impl fmt::Display for AssetReadError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::InvalidIngotRoot => write!(f, "ingot root URL is not a local filesystem path"),
            Self::NotFound => write!(f, "asset file does not exist"),
            Self::SymlinkRefused => write!(f, "symlinks are not permitted in asset paths"),
            Self::OutsideIngotRoot => write!(f, "asset resolves outside the ingot root directory"),
            Self::NotRegularFile => write!(f, "asset path is not a regular file"),
            Self::TooLarge { size, max } => {
                write!(f, "asset size ({size} bytes) exceeds limit ({max} bytes)")
            }
            Self::Io(err) => write!(f, "IO error reading asset: {err}"),
        }
    }
}

#[cfg(windows)]
mod windows;
#[cfg(windows)]
use windows::AssetRoot;

/// Resolve asset paths relative to a pinned ingot directory. Never reopen a
/// checked pathname, even when an entry is replaced during resolution.
#[cfg(unix)]
struct AssetRoot(rustix::fd::OwnedFd);

#[cfg(unix)]
impl AssetRoot {
    fn open(root: &Path) -> Result<Self, AssetReadError> {
        use rustix::fs::{Mode, OFlags, open};
        let flags = OFlags::DIRECTORY | OFlags::CLOEXEC | OFlags::NOFOLLOW;
        #[cfg(target_os = "linux")]
        let flags = flags | OFlags::PATH;
        open(root, flags, Mode::empty())
            .map(Self)
            .map_err(asset_open_error)
    }

    fn open_file(&self, path: &Utf8Path) -> Result<fs::File, AssetReadError> {
        common::config::parse_asset_path(path.as_str()).ok_or(AssetReadError::OutsideIngotRoot)?;
        #[cfg(target_os = "linux")]
        {
            use rustix::fs::{Mode, ResolveFlags, openat2};
            let result = openat2(
                &self.0,
                path.as_std_path(),
                Self::asset_flags(),
                Mode::empty(),
                ResolveFlags::BENEATH | ResolveFlags::NO_SYMLINKS,
            );
            // Fall back only when the syscall itself is absent. Never
            // retry a failed containment check with different semantics.
            if !matches!(result, Err(rustix::io::Errno::NOSYS)) {
                return result.map(fs::File::from).map_err(asset_open_error);
            }
        }
        self.open_components(path)
    }

    // NONBLOCK avoids waiting for a writer if an entry becomes a FIFO.
    fn asset_flags() -> rustix::fs::OFlags {
        use rustix::fs::OFlags;
        OFlags::RDONLY | OFlags::CLOEXEC | OFlags::NOFOLLOW | OFlags::NONBLOCK | OFlags::NOCTTY
    }

    fn open_components(&self, path: &Utf8Path) -> Result<fs::File, AssetReadError> {
        use rustix::fs::{Mode, OFlags, openat};
        let flags = Self::asset_flags();
        let mut parent = None;
        let mut components = path.as_str().split('/').peekable();
        while let Some(name) = components.next() {
            let dir = parent.as_ref().unwrap_or(&self.0);
            if components.peek().is_none() {
                return openat(dir, name, flags, Mode::empty())
                    .map(fs::File::from)
                    .map_err(asset_open_error);
            }
            parent = Some(
                openat(dir, name, flags | OFlags::DIRECTORY, Mode::empty())
                    .map_err(asset_open_error)?,
            );
        }
        Err(AssetReadError::OutsideIngotRoot)
    }
}

#[cfg(unix)]
fn asset_open_error(err: rustix::io::Errno) -> AssetReadError {
    use rustix::io::Errno;
    match err {
        Errno::NOENT => AssetReadError::NotFound,
        Errno::LOOP => AssetReadError::SymlinkRefused,
        Errno::XDEV => AssetReadError::OutsideIngotRoot,
        _ => AssetReadError::Io(err.into()),
    }
}

/// Reads only from the validated descriptor and bounds reads even if the file grows.
#[cfg(any(unix, windows))]
pub fn read_ingot_asset(ingot_url: &Url, rel_path: &Utf8Path) -> Result<Arc<[u8]>, AssetReadError> {
    let ingot_root = file_url_to_utf8_path(ingot_url).ok_or(AssetReadError::InvalidIngotRoot)?;
    // Directory URLs end in a slash. Strip trailing separators lexically so
    // the final directory is subject to no-follow checks during the open.
    let root = AssetRoot::open(ingot_root.as_std_path().components().as_path())?;
    let file = root.open_file(rel_path)?;
    let opened_meta = file.metadata().map_err(AssetReadError::Io)?;
    if !opened_meta.is_file() {
        return Err(AssetReadError::NotRegularFile);
    }
    let size = usize::try_from(opened_meta.len()).unwrap_or(usize::MAX);
    if size > MAX_ASSET_BYTES {
        return Err(AssetReadError::TooLarge {
            size,
            max: MAX_ASSET_BYTES,
        });
    }
    let mut bytes = Vec::new();
    io::Read::read_to_end(
        &mut io::Read::take(file, (MAX_ASSET_BYTES as u64) + 1),
        &mut bytes,
    )
    .map_err(AssetReadError::Io)?;
    if bytes.len() > MAX_ASSET_BYTES {
        return Err(AssetReadError::TooLarge {
            size: bytes.len(),
            max: MAX_ASSET_BYTES,
        });
    }
    Ok(Arc::from(bytes))
}

#[cfg(not(any(unix, windows)))]
pub fn read_ingot_asset(_: &Url, _: &Utf8Path) -> Result<Arc<[u8]>, AssetReadError> {
    Err(AssetReadError::Io(io::Error::new(
        io::ErrorKind::Unsupported,
        "secure directory-relative asset opening is unavailable on this platform",
    )))
}

pub fn find_fe_toml_paths(root: &Path) -> Result<Vec<PathBuf>, FilesResolutionError> {
    let pattern = root.join("**").join("fe.toml");
    let entries = glob(&glob_pattern(&pattern)).map_err(FilesResolutionError::PatternError)?;
    let mut paths = Vec::new();
    for entry in entries {
        match entry {
            Ok(path) => paths.push(path),
            Err(error) => return Err(FilesResolutionError::GlobError(error)),
        }
    }
    Ok(paths)
}

pub fn ancestor_fe_toml_dirs(start: &Path) -> Vec<PathBuf> {
    let mut dirs = Vec::new();
    let mut current = if start.is_file() {
        start.parent().map(PathBuf::from)
    } else {
        Some(start.to_path_buf())
    };

    while let Some(dir) = current {
        if dir.join("fe.toml").is_file() {
            dirs.push(dir.clone());
        }
        current = dir.parent().map(PathBuf::from);
    }

    dirs
}

impl Resolver for FilesResolver {
    type Description = Url;
    type Resource = FilesResource;
    type Error = FilesResolutionError;
    type Diagnostic = FilesResolutionDiagnostic;
    type Event = ();

    fn resolve<H>(&mut self, handler: &mut H, url: &Url) -> Result<H::Item, Self::Error>
    where
        H: crate::ResolutionHandler<Self>,
    {
        tracing::info!(target: "resolver", "Starting file resolution for URL: {}", url);
        let mut files = vec![];

        let ingot_path = file_url_to_utf8_path(url)
            .ok_or_else(|| FilesResolutionError::DirectoryDoesNotExist(url.clone()))?;
        tracing::info!(target: "resolver", "Resolving files in path: {}", ingot_path);

        if ingot_path.exists() && ingot_path.is_file() {
            let content = fs::read_to_string(ingot_path.as_std_path())
                .map_err(FilesResolutionError::IoError)?;
            files.push(File {
                path: ingot_path,
                content,
            });
            tracing::info!(target: "resolver", "File resolution completed successfully, found {} files", files.len());
            let resource = FilesResource { files };
            return Ok(handler.handle_resolution(url, resource));
        }

        // Check if the directory exists
        if !ingot_path.exists() || !ingot_path.is_dir() {
            return Err(FilesResolutionError::DirectoryDoesNotExist(url.clone()));
        }

        for required_dir in self.required_directories.clone() {
            let required_dir_path = ingot_path.join(&required_dir.path);
            if !required_dir_path.exists() || !required_dir_path.is_dir() {
                handler.on_resolution_diagnostic(
                    FilesResolutionDiagnostic::RequiredDirectoryMissing(
                        url.clone(),
                        required_dir.path.clone(),
                    ),
                );
            }
        }

        for required_file in self.required_files.clone() {
            let required_path = ingot_path.join(&required_file.path);
            if !required_path.exists() {
                handler.on_resolution_diagnostic(FilesResolutionDiagnostic::RequiredFileMissing(
                    url.clone(),
                    required_file.path.clone(),
                ));
                continue;
            }

            match fs::read_to_string(&required_path) {
                Ok(content) => {
                    tracing::info!(target: "resolver", "Successfully read required file: {}", required_path);
                    files.push(File {
                        path: required_path,
                        content,
                    });
                }
                Err(error) => {
                    tracing::warn!(target: "resolver", "Failed to read required file {}: {}", required_path, error);
                    handler.on_resolution_diagnostic(FilesResolutionDiagnostic::FileIoError(
                        required_path,
                        error,
                    ));
                }
            }
        }

        for pattern in self.file_patterns.clone() {
            let pattern_path = ingot_path.join(&pattern);
            let entries = glob(&glob_pattern(pattern_path.as_std_path()))
                .map_err(FilesResolutionError::PatternError)?;

            for entry in entries {
                match entry {
                    Ok(path) => {
                        if path.is_file() {
                            match Utf8PathBuf::from_path_buf(path) {
                                Ok(path) => {
                                    // Skip if this file was already loaded as a required file
                                    if files.iter().any(|f| f.path == path) {
                                        continue;
                                    }

                                    match fs::read_to_string(&path) {
                                        Ok(content) => {
                                            tracing::info!(target: "resolver", "Successfully read file: {}", path);
                                            files.push(File { path, content });
                                        }
                                        Err(error) => {
                                            tracing::warn!(target: "resolver", "Failed to read file {}: {}", path, error);
                                            handler.on_resolution_diagnostic(
                                                FilesResolutionDiagnostic::FileIoError(path, error),
                                            );
                                        }
                                    }
                                }
                                Err(error) => {
                                    handler.on_resolution_diagnostic(
                                        FilesResolutionDiagnostic::SkippedNonUtf8(error),
                                    );
                                }
                            }
                        }
                    }
                    Err(e) => return Err(FilesResolutionError::GlobError(e)),
                }
            }
        }

        tracing::info!(target: "resolver", "File resolution completed successfully, found {} files", files.len());
        let resource = FilesResource { files };
        Ok(handler.handle_resolution(url, resource))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ResolutionHandler, Resolver};

    #[cfg(any(unix, windows))]
    #[test]
    fn asset_root_survives_directory_replacement() {
        let tmp = tempfile::tempdir().unwrap();
        let path = tmp.path().join("pkg");
        fs::create_dir(&path).unwrap();
        fs::write(path.join("input"), "safe").unwrap();
        let root = AssetRoot::open(&path).unwrap();
        fs::rename(&path, tmp.path().join("old")).unwrap();
        fs::create_dir(&path).unwrap();
        fs::write(path.join("input"), "other").unwrap();
        let file = root.open_file(Utf8Path::new("input")).unwrap();
        assert_eq!(io::read_to_string(file).unwrap(), "safe");
        assert!(root.open_file(Utf8Path::new("../pkg/input")).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn asset_directory_url_rejects_symlinked_root() {
        let tmp = tempfile::tempdir().unwrap();
        let root = tmp.path().join("pkg");
        let replacement = tmp.path().join("replacement");
        fs::create_dir(&root).unwrap();
        fs::create_dir(&replacement).unwrap();
        fs::write(replacement.join("input"), "secret").unwrap();
        let url = Url::from_directory_path(&root).unwrap();
        fs::remove_dir(&root).unwrap();
        std::os::unix::fs::symlink(&replacement, &root).unwrap();
        assert!(read_ingot_asset(&url, Utf8Path::new("input")).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn asset_open_rejects_replaced_components() {
        use std::os::unix::fs::symlink;
        for component in ["data", "data/input"] {
            let dir = tempfile::tempdir().unwrap();
            let root = dir.path().join("pkg");
            let outside = dir.path().join("outside");
            fs::create_dir_all(root.join("data")).unwrap();
            fs::create_dir(&outside).unwrap();
            fs::write(root.join("data/input"), "safe").unwrap();
            fs::write(outside.join("input"), "secret").unwrap();
            let handle = AssetRoot::open(&root).unwrap();
            let rel = Utf8Path::new("data/input");
            assert!(handle.open_file(rel).is_ok());
            assert!(handle.open_components(rel).is_ok());
            fs::rename(root.join(component), root.join("old")).unwrap();
            let target = if component == "data" {
                outside
            } else {
                outside.join("input")
            };
            symlink(target, root.join(component)).unwrap();
            assert!(handle.open_components(rel).is_err());
            assert!(
                handle.open_file(rel).is_err(),
                "followed replaced {component}"
            );
        }
    }

    struct EchoHandler;

    impl ResolutionHandler<FilesResolver> for EchoHandler {
        type Item = FilesResource;

        fn handle_resolution(&mut self, _description: &Url, resource: FilesResource) -> Self::Item {
            resource
        }
    }

    #[test]
    fn resolves_directory_urls_created_from_paths() {
        let temp = tempfile::tempdir().expect("create temp dir");
        let source_file = temp.path().join("main.fe");
        fs::write(&source_file, "fn main() {}\n").expect("write source file");

        let url = Url::from_directory_path(temp.path()).expect("directory url");
        let mut resolver = FilesResolver::new().with_pattern("*.fe");
        let mut handler = EchoHandler;
        let files = resolver
            .resolve(&mut handler, &url)
            .expect("resolve directory url");

        assert_eq!(files.files.len(), 1);
        assert_eq!(files.files[0].path.file_name(), Some("main.fe"));
    }

    #[test]
    fn resolves_file_urls_created_from_paths() {
        let temp = tempfile::tempdir().expect("create temp dir");
        let source_file = temp.path().join("entry.fe");
        fs::write(&source_file, "fn entry() {}\n").expect("write source file");

        let url = Url::from_file_path(&source_file).expect("file url");
        let mut resolver = FilesResolver::new();
        let mut handler = EchoHandler;
        let files = resolver
            .resolve(&mut handler, &url)
            .expect("resolve file url");

        assert_eq!(files.files.len(), 1);
        assert_eq!(files.files[0].path.file_name(), Some("entry.fe"));
    }
}
