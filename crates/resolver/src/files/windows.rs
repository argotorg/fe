//! Open an asset in one NT lookup relative to the pinned directory. Win32
//! pathname opens cannot prevent traversal through a replaced junction.
use super::{AssetReadError, Path, Utf8Path, fs, io};
use std::mem::size_of_val;
use std::os::windows::{
    fs::{MetadataExt, OpenOptionsExt},
    io::{AsRawHandle, FromRawHandle},
};
use windows_sys::{
    Wdk::{
        Foundation::OBJECT_ATTRIBUTES,
        Storage::FileSystem::{
            FILE_NON_DIRECTORY_FILE, FILE_OPEN, FILE_SYNCHRONOUS_IO_NONALERT, NtCreateFile,
        },
    },
    Win32::{
        Foundation::{
            OBJ_CASE_INSENSITIVE, OBJ_DONT_REPARSE, RtlNtStatusToDosError,
            STATUS_REPARSE_POINT_ENCOUNTERED, UNICODE_STRING,
        },
        Storage::FileSystem::{
            FILE_ATTRIBUTE_REPARSE_POINT, FILE_FLAG_BACKUP_SEMANTICS, FILE_FLAG_OPEN_REPARSE_POINT,
            FILE_GENERIC_READ, FILE_SHARE_DELETE, FILE_SHARE_READ, FILE_SHARE_WRITE,
        },
        System::IO::IO_STATUS_BLOCK,
    },
};

pub(super) struct AssetRoot(fs::File);

impl AssetRoot {
    pub(super) fn open(root: &Path) -> Result<Self, AssetReadError> {
        let dir = fs::OpenOptions::new()
            .read(true)
            .custom_flags(FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT)
            .open(root)
            .map_err(AssetReadError::Io)?;
        let meta = dir.metadata().map_err(AssetReadError::Io)?;
        if meta.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT != 0 {
            return Err(AssetReadError::SymlinkRefused);
        }
        if !meta.is_dir() {
            return Err(AssetReadError::InvalidIngotRoot);
        }
        Ok(Self(dir))
    }

    pub(super) fn open_file(&self, path: &Utf8Path) -> Result<fs::File, AssetReadError> {
        // In addition to absolute paths, reject NT alternate data streams.
        if path.as_str().contains(':') || common::config::parse_asset_path(path.as_str()).is_none()
        {
            return Err(AssetReadError::OutsideIngotRoot);
        }
        let mut buf: Vec<u16> = path.as_str().replace('/', "\\").encode_utf16().collect();
        let len = u16::try_from(size_of_val(buf.as_slice()))
            .map_err(|_| AssetReadError::OutsideIngotRoot)?;
        let name = UNICODE_STRING {
            Length: len,
            MaximumLength: len,
            Buffer: buf.as_mut_ptr(),
        };
        let attrs = OBJECT_ATTRIBUTES {
            Length: size_of::<OBJECT_ATTRIBUTES>() as u32,
            RootDirectory: self.0.as_raw_handle(),
            ObjectName: &name,
            Attributes: OBJ_CASE_INSENSITIVE | OBJ_DONT_REPARSE,
            ..Default::default()
        };
        let mut handle = std::ptr::null_mut();
        let mut status = IO_STATUS_BLOCK::default();
        // SAFETY: The directory, counted UTF-16 buffer and output slots live
        // through this synchronous call. FILE_OPEN cannot create a file.
        let result = unsafe {
            NtCreateFile(
                &mut handle,
                FILE_GENERIC_READ,
                &attrs,
                &mut status,
                std::ptr::null(),
                0,
                FILE_SHARE_DELETE | FILE_SHARE_READ | FILE_SHARE_WRITE,
                FILE_OPEN,
                FILE_NON_DIRECTORY_FILE | FILE_SYNCHRONOUS_IO_NONALERT,
                std::ptr::null(),
                0,
            )
        };
        if result == STATUS_REPARSE_POINT_ENCOUNTERED {
            return Err(AssetReadError::SymlinkRefused);
        }
        if result < 0 {
            // SAFETY: The API translates the NT status without dereferencing any pointers.
            let err = io::Error::from_raw_os_error(unsafe { RtlNtStatusToDosError(result) } as i32);
            return Err(if err.kind() == io::ErrorKind::NotFound {
                AssetReadError::NotFound
            } else {
                AssetReadError::Io(err)
            });
        }
        // SAFETY: A successful open transfers one owned handle to the caller.
        Ok(unsafe { fs::File::from_raw_handle(handle) })
    }
}
