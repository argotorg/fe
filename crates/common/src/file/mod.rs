pub mod workspace;

use std::sync::Arc;

use camino::Utf8PathBuf;
use url::Url;
pub use workspace::Workspace;

use crate::{InputDb, ingot::Ingot};

/// Maximum permitted byte size for a single compile-time manifest asset (1 MiB).
pub const MAX_ASSET_BYTES: usize = 1_048_576;

#[salsa::input(constructor = __new_impl)]
#[derive(Debug, PartialOrd, Ord)]
pub struct File {
    pub text: String,
}

/// Salsa-tracked immutable byte array for a manifest-declared compile-time asset.
#[salsa::input(constructor = __new_impl)]
#[derive(Debug, PartialOrd, Ord)]
pub struct AssetFile {
    pub bytes: Arc<[u8]>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IngotFileKind {
    /// A source file containing Fe code.
    Source,

    /// A configuration file for the ingot.
    Config,
}

#[salsa::tracked]
impl File {
    #[salsa::tracked(returns(copy))]
    pub fn containing_ingot(self, db: &dyn InputDb) -> Option<Ingot<'_>> {
        self.url(db)
            .and_then(|url| db.workspace().containing_ingot(db, url))
    }

    #[salsa::tracked]
    pub fn path(self, db: &dyn InputDb) -> Option<Utf8PathBuf> {
        let ingot = self.containing_ingot(db)?;
        db.workspace()
            .get_relative_path(db, ingot.base(db).clone(), self)
            .clone()
    }

    #[salsa::tracked(returns(copy))]
    pub fn kind(self, db: &dyn InputDb) -> Option<IngotFileKind> {
        self.path(db).as_ref().and_then(|path| {
            if path.as_str().ends_with(".fe") {
                Some(IngotFileKind::Source)
            } else if path.as_str().ends_with("fe.toml") {
                Some(IngotFileKind::Config)
            } else {
                None
            }
        })
    }

    pub fn url(self, db: &dyn InputDb) -> Option<Url> {
        db.workspace().get_path(db, self)
    }
}
