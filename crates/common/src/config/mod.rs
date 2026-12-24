use std::{collections::BTreeMap, fmt::Display};

use smol_str::SmolStr;
use toml::Value;
use url::Url;

use crate::{
    compilation::Target,
    dependencies::{Dependency, DependencyLocation, LocalFiles},
    urlext::UrlExt,
};

mod dependency;
mod ingot;
mod workspace;

pub use dependency::{DependencyEntry, DependencyEntryLocation, parse_dependencies_table};
pub use ingot::{IngotConfig, IngotMetadata, join_asset_url, parse_asset_path};
pub use workspace::{
    WorkspaceConfig, WorkspaceMemberSelection, WorkspaceResolution, WorkspaceSettings,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ArithmeticMode {
    Checked,
    Unchecked,
}

impl ArithmeticMode {
    pub fn parse(value: &str) -> Option<Self> {
        match value {
            "checked" => Some(Self::Checked),
            "unchecked" => Some(Self::Unchecked),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DependencyArithmeticMode {
    Defer,
    Checked,
    Unchecked,
}

impl DependencyArithmeticMode {
    pub fn parse(value: &str) -> Option<Self> {
        match value {
            "defer" => Some(Self::Defer),
            "checked" => Some(Self::Checked),
            "unchecked" => Some(Self::Unchecked),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct ProfileSettings {
    pub arithmetic: Option<ArithmeticMode>,
    pub dependency_arithmetic: Option<DependencyArithmeticMode>,
    pub extra: toml::value::Table,
}

impl Eq for ProfileSettings {}

#[derive(Debug, Clone, PartialEq)]
pub enum Config {
    Ingot(IngotConfig),
    Workspace(Box<WorkspaceConfig>),
}

impl Config {
    pub fn parse(content: &str) -> Result<Self, String> {
        let parsed: Value = content
            .parse()
            .map_err(|e: toml::de::Error| e.to_string())?;

        let has_ingot_table = parsed.get("ingot").is_some();
        let has_workspace_table = parsed.get("workspace").is_some();

        if has_ingot_table && has_workspace_table {
            return Err("config cannot contain both [ingot] and [workspace] sections".to_string());
        }

        if has_ingot_table {
            return Ok(Config::Ingot(ingot::IngotConfig::parse_from_value(&parsed)));
        }

        if has_workspace_table || looks_like_workspace(&parsed) {
            return workspace::parse_workspace_config(&parsed)
                .map(|config| Config::Workspace(Box::new(config)));
        }

        Ok(Config::Ingot(ingot::IngotConfig::parse_from_value(&parsed)))
    }
}

pub fn looks_like_workspace(parsed: &Value) -> bool {
    let Some(table) = parsed.as_table() else {
        return false;
    };

    table.contains_key("members")
        || table.contains_key("default-members")
        || table.contains_key("exclude")
        || table.contains_key("resolution")
        || table.contains_key("scripts")
}

pub fn is_workspace_content(content: &str) -> bool {
    let parsed: Value = match content.parse() {
        Ok(parsed) => parsed,
        Err(_) => return false,
    };
    parsed.get("workspace").is_some() || looks_like_workspace(&parsed)
}

impl IngotConfig {
    pub fn dependencies(&self, base_url: &Url) -> (Vec<Dependency>, Vec<ConfigDiagnostic>) {
        let mut dependencies = Vec::new();
        let mut diagnostics = Vec::new();
        for dependency in &self.dependency_entries {
            match &dependency.location {
                DependencyEntryLocation::RelativePath(path) => {
                    match base_url.join_directory(path) {
                        Ok(url) => dependencies.push(Dependency {
                            alias: dependency.alias.clone(),
                            arguments: dependency.arguments.clone(),
                            location: DependencyLocation::Local(LocalFiles {
                                path: path.clone(),
                                url,
                            }),
                        }),
                        Err(_) => diagnostics.push(ConfigDiagnostic::InvalidDependencyPath {
                            alias: dependency.alias.clone(),
                            value: path.as_str().into(),
                        }),
                    }
                }
                DependencyEntryLocation::Remote(remote) => dependencies.push(Dependency {
                    alias: dependency.alias.clone(),
                    arguments: dependency.arguments.clone(),
                    location: DependencyLocation::Remote(remote.clone()),
                }),
                DependencyEntryLocation::WorkspaceCurrent => dependencies.push(Dependency {
                    alias: dependency.alias.clone(),
                    arguments: dependency.arguments.clone(),
                    location: DependencyLocation::WorkspaceCurrent,
                }),
            }
        }
        (dependencies, diagnostics)
    }

    pub fn formatted_diagnostics(&self) -> Option<String> {
        if self.diagnostics.is_empty() {
            None
        } else {
            Some(
                self.diagnostics
                    .iter()
                    .map(|diag| format!("  {diag}"))
                    .collect::<Vec<_>>()
                    .join("\n"),
            )
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ConfigDiagnostic {
    MissingIngotMetadata,
    MissingName,
    MissingVersion,
    InvalidName(SmolStr),
    InvalidVersion(SmolStr),
    MissingWorkspaceMembers,
    InvalidWorkspaceMember(SmolStr),
    InvalidWorkspaceDevMember(SmolStr),
    InvalidWorkspaceDefaultMember(SmolStr),
    InvalidWorkspaceExclude(SmolStr),
    InvalidWorkspaceMemberName(SmolStr),
    InvalidWorkspaceMemberVersion(SmolStr),
    InvalidWorkspaceVersion(SmolStr),
    MissingWorkspaceSection,
    MissingWorkspaceMemberPath,
    ConflictingWorkspaceMembersSpec,
    InvalidDependencyAlias(SmolStr),
    InvalidDependencyName(SmolStr),
    InvalidDependencyVersion(SmolStr),
    InvalidDependencyPath {
        alias: SmolStr,
        value: SmolStr,
    },
    MissingDependencyPath {
        alias: SmolStr,
        description: String,
    },
    MissingDependencySource {
        alias: SmolStr,
    },
    MissingDependencyRev {
        alias: SmolStr,
    },
    InvalidDependencySource {
        alias: SmolStr,
        value: SmolStr,
    },
    InvalidArithmeticMode {
        field: SmolStr,
        value: SmolStr,
    },
    InvalidTarget {
        field: SmolStr,
        value: SmolStr,
    },
    InvalidDependencyArithmeticMode {
        field: SmolStr,
        value: SmolStr,
    },
    InvalidAssetPath {
        value: SmolStr,
    },
    DuplicateAssetPath {
        value: SmolStr,
    },
    DuplicateAssetsField,
    UnexpectedTomlData {
        field: SmolStr,
        found: SmolStr,
        expected: Option<SmolStr>,
    },
}

impl Display for ConfigDiagnostic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::MissingIngotMetadata => write!(f, "Missing ingot metadata"),
            Self::MissingName => write!(f, "Missing ingot name"),
            Self::MissingVersion => write!(f, "Missing ingot version"),
            Self::InvalidName(name) => write!(f, "Invalid ingot name \"{name}\""),
            Self::InvalidVersion(version) => write!(f, "Invalid ingot version \"{version}\""),
            Self::MissingWorkspaceMembers => write!(f, "Missing workspace members"),
            Self::InvalidWorkspaceMember(value) => {
                write!(f, "Invalid workspace member entry \"{value}\"")
            }
            Self::InvalidWorkspaceDevMember(value) => {
                write!(f, "Invalid workspace dev member entry \"{value}\"")
            }
            Self::InvalidWorkspaceDefaultMember(value) => {
                write!(f, "Invalid workspace default member entry \"{value}\"")
            }
            Self::InvalidWorkspaceExclude(value) => {
                write!(f, "Invalid workspace exclude entry \"{value}\"")
            }
            Self::InvalidWorkspaceMemberName(value) => {
                write!(f, "Invalid workspace member name \"{value}\"")
            }
            Self::InvalidWorkspaceMemberVersion(value) => {
                write!(f, "Invalid workspace member version \"{value}\"")
            }
            Self::InvalidWorkspaceVersion(value) => {
                write!(f, "Invalid workspace version \"{value}\"")
            }
            Self::MissingWorkspaceSection => {
                write!(f, "Workspace config is missing a [workspace] section")
            }
            Self::MissingWorkspaceMemberPath => write!(f, "Workspace member is missing a path"),
            Self::ConflictingWorkspaceMembersSpec => {
                write!(f, "Cannot mix flat and categorized workspace members")
            }
            Self::InvalidDependencyAlias(alias) => {
                write!(f, "Invalid dependency alias \"{alias}\"")
            }
            Self::InvalidDependencyName(name) => {
                write!(f, "Invalid dependency name \"{name}\"")
            }
            Self::InvalidDependencyVersion(version) => {
                write!(f, "Invalid dependency version \"{version}\"")
            }
            Self::InvalidDependencyPath { alias, value } => {
                write!(
                    f,
                    "The dependency \"{alias}\" has an invalid path \"{value}\""
                )
            }
            Self::MissingDependencyPath { alias, description } => write!(
                f,
                "The dependency \"{alias}\" is missing a path argument \"{description}\""
            ),
            Self::MissingDependencySource { alias } => {
                write!(f, "The dependency \"{alias}\" is missing a source field")
            }
            Self::MissingDependencyRev { alias } => {
                write!(f, "The dependency \"{alias}\" is missing a rev field")
            }
            Self::InvalidDependencySource { alias, value } => write!(
                f,
                "The dependency \"{alias}\" has an invalid source \"{value}\""
            ),
            Self::InvalidArithmeticMode { field, value } => write!(
                f,
                "Invalid arithmetic mode \"{value}\" in field {field}; expected \"checked\" or \"unchecked\""
            ),
            Self::InvalidTarget { field, value } => write!(
                f,
                "Invalid target \"{value}\" in field {field}; expected \"evm\", \"native\", \"wasm\" or \"gpu\""
            ),
            Self::InvalidDependencyArithmeticMode { field, value } => write!(
                f,
                "Invalid dependency arithmetic mode \"{value}\" in field {field}; expected \"defer\", \"checked\", or \"unchecked\""
            ),
            Self::InvalidAssetPath { value } => {
                write!(f, "Invalid asset path \"{value}\"")
            }
            Self::DuplicateAssetPath { value } => {
                write!(f, "Duplicate asset path \"{value}\"")
            }
            Self::DuplicateAssetsField => {
                write!(
                    f,
                    "Duplicate `assets` field specified in both `[ingot]` and root table"
                )
            }
            Self::UnexpectedTomlData {
                field,
                found,
                expected,
            } => {
                if let Some(expected) = expected {
                    write!(
                        f,
                        "Expected a {expected} in field {field}, but found a {found}"
                    )
                } else {
                    write!(f, "Unexpected field {field}")
                }
            }
        }
    }
}

pub(crate) fn is_valid_name_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

pub(crate) fn is_valid_name(s: &str) -> bool {
    s.chars().all(is_valid_name_char)
}

pub(crate) fn parse_string_array_field(
    parent: &str,
    key: &str,
    value: &Value,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> Vec<SmolStr> {
    match value {
        Value::Array(entries) => {
            let mut parsed = Vec::new();
            for entry in entries {
                if let Some(value) = entry.as_str() {
                    parsed.push(SmolStr::new(value));
                } else {
                    diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
                        field: format_field_path(parent, key).into(),
                        found: entry.type_str().to_lowercase().into(),
                        expected: Some("string".into()),
                    });
                }
            }
            parsed
        }
        other => {
            diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
                field: format_field_path(parent, key).into(),
                found: other.type_str().to_lowercase().into(),
                expected: Some("array".into()),
            });
            vec![]
        }
    }
}

pub(crate) fn parse_target_field(
    parent: &str,
    table: &toml::value::Table,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> Option<Target> {
    let value = table.get("target")?;
    let field = SmolStr::new(format!("{parent}.target"));
    let Some(value) = value.as_str() else {
        diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
            field,
            found: value.type_str().to_lowercase().into(),
            expected: Some("string".into()),
        });
        return None;
    };
    let target = Target::parse(value);
    if target.is_none() {
        diagnostics.push(ConfigDiagnostic::InvalidTarget {
            field,
            value: value.into(),
        });
    }
    target
}

pub(crate) fn parse_arithmetic_field(
    parent: &str,
    table: &toml::value::Table,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> Option<ArithmeticMode> {
    let value = table.get("arithmetic")?;
    let field = if parent.is_empty() {
        SmolStr::new("arithmetic")
    } else {
        SmolStr::new(format!("{parent}.arithmetic"))
    };
    let Some(value) = value.as_str() else {
        diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
            field,
            found: value.type_str().to_lowercase().into(),
            expected: Some("string".into()),
        });
        return None;
    };
    if let Some(mode) = ArithmeticMode::parse(value) {
        Some(mode)
    } else {
        diagnostics.push(ConfigDiagnostic::InvalidArithmeticMode {
            field,
            value: value.into(),
        });
        None
    }
}

pub(crate) fn parse_dependency_arithmetic_field(
    parent: &str,
    table: &toml::value::Table,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> Option<DependencyArithmeticMode> {
    let value = table.get("dependency-arithmetic")?;
    let field = if parent.is_empty() {
        SmolStr::new("dependency-arithmetic")
    } else {
        SmolStr::new(format!("{parent}.dependency-arithmetic"))
    };
    let Some(value) = value.as_str() else {
        diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
            field,
            found: value.type_str().to_lowercase().into(),
            expected: Some("string".into()),
        });
        return None;
    };
    if let Some(mode) = DependencyArithmeticMode::parse(value) {
        Some(mode)
    } else {
        diagnostics.push(ConfigDiagnostic::InvalidDependencyArithmeticMode {
            field,
            value: value.into(),
        });
        None
    }
}

pub(crate) fn parse_profiles_table(
    table: &toml::value::Table,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> BTreeMap<SmolStr, ProfileSettings> {
    let Some(value) = table.get("profiles") else {
        return BTreeMap::new();
    };
    let Some(entries) = value.as_table() else {
        diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
            field: "profiles".into(),
            found: value.type_str().to_lowercase().into(),
            expected: Some("table".into()),
        });
        return BTreeMap::new();
    };

    let mut profiles = BTreeMap::new();
    for (name, value) in entries {
        let Some(profile_table) = value.as_table() else {
            diagnostics.push(ConfigDiagnostic::UnexpectedTomlData {
                field: format!("profiles.{name}").into(),
                found: value.type_str().to_lowercase().into(),
                expected: Some("table".into()),
            });
            continue;
        };

        let arithmetic =
            parse_arithmetic_field(&format!("profiles.{name}"), profile_table, diagnostics);
        let dependency_arithmetic = parse_dependency_arithmetic_field(
            &format!("profiles.{name}"),
            profile_table,
            diagnostics,
        );
        let mut extra = profile_table.clone();
        extra.remove("arithmetic");
        extra.remove("dependency-arithmetic");
        profiles.insert(
            name.clone().into(),
            ProfileSettings {
                arithmetic,
                dependency_arithmetic,
                extra,
            },
        );
    }
    profiles
}

pub fn resolve_arithmetic_mode(
    ingot: Option<&IngotConfig>,
    workspace: Option<&WorkspaceConfig>,
    profile: &str,
) -> Option<ArithmeticMode> {
    ingot
        .and_then(|config| config.arithmetic_for_profile(profile).or(config.arithmetic))
        .or_else(|| {
            workspace.and_then(|config| {
                config
                    .workspace
                    .arithmetic_for_profile(profile)
                    .or(config.workspace.arithmetic)
            })
        })
}

pub fn resolve_dependency_arithmetic_mode(
    ingot: Option<&IngotConfig>,
    workspace: Option<&WorkspaceConfig>,
    profile: &str,
) -> DependencyArithmeticMode {
    ingot
        .and_then(|config| {
            config
                .dependency_arithmetic_for_profile(profile)
                .or(config.dependency_arithmetic)
        })
        .or_else(|| {
            workspace.and_then(|config| {
                config
                    .workspace
                    .dependency_arithmetic_for_profile(profile)
                    .or(config.workspace.dependency_arithmetic)
            })
        })
        .unwrap_or(DependencyArithmeticMode::Defer)
}

fn format_field_path(parent: &str, key: &str) -> String {
    if parent.is_empty() {
        key.to_string()
    } else {
        format!("{parent}.{key}")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::dependencies::DependencyArguments;

    fn dependencies(config: &IngotConfig, base: &Url) -> Vec<Dependency> {
        let (dependencies, diagnostics) = config.dependencies(base);
        assert!(
            diagnostics.is_empty(),
            "unexpected dependency diagnostics: {diagnostics:?}"
        );
        dependencies
    }

    #[test]
    fn parses_git_dependency_entry() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
remote = { source = "https://example.com/fe.git", rev = "abcd1234", path = "contracts" }
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        assert!(
            config.diagnostics.is_empty(),
            "unexpected diagnostics: {:?}",
            config.diagnostics
        );
        let base = Url::parse("file:///workspace/root/").unwrap();
        let dependencies = dependencies(&config, &base);
        assert_eq!(dependencies.len(), 1);
        match &dependencies[0].location {
            DependencyLocation::Remote(remote) => {
                assert_eq!(remote.source.as_str(), "https://example.com/fe.git");
                assert_eq!(remote.rev, "abcd1234");
                assert_eq!(
                    remote.path.as_ref().map(|path| path.as_str()),
                    Some("contracts")
                );
            }
            other => panic!("expected git dependency, found {other:?}"),
        }
    }

    #[test]
    fn reports_diagnostics_for_incomplete_git_dependency() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
missing_rev = { source = "https://example.com/repo.git" }
invalid_source = { source = "not a url", rev = "1234" }
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        assert!(
            config
                .diagnostics
                .iter()
                .any(|diag| matches!(diag, ConfigDiagnostic::MissingDependencyRev { .. }))
        );
        assert!(
            config
                .diagnostics
                .iter()
                .any(|diag| matches!(diag, ConfigDiagnostic::InvalidDependencySource { .. }))
        );
    }

    #[test]
    fn reports_diagnostics_for_invalid_dependency_paths() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
invalid_url = "http://[::1"
invalid_file = { path = "file:///tmp/dep" }
invalid_absolute = { path = "/tmp/dep" }
invalid_windows_root = { path = '\tmp\dep' }
invalid_windows_unc = { path = '\\server\share\dep' }
invalid_empty = { path = "" }
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        assert!(config.dependency_entries.is_empty());

        for (expected_alias, expected_value) in [
            ("invalid_url", "http://[::1"),
            ("invalid_file", "file:///tmp/dep"),
            ("invalid_absolute", "/tmp/dep"),
            ("invalid_windows_root", r"\tmp\dep"),
            ("invalid_windows_unc", r"\\server\share\dep"),
            ("invalid_empty", ""),
        ] {
            assert!(config.diagnostics.iter().any(|diag| {
                matches!(
                    diag,
                    ConfigDiagnostic::InvalidDependencyPath { alias, value }
                        if alias.as_str() == expected_alias && value.as_str() == expected_value
                )
            }));
        }
    }

    #[test]
    fn parses_targets() {
        let parse = |text: &str| Config::parse(text).unwrap();
        let Config::Ingot(ingot) =
            parse("[ingot]\nname = \"a\"\nversion = \"0.1.0\"\ntarget = \"native\"\n")
        else {
            panic!("expected an ingot config");
        };
        assert_eq!(ingot.target, Some(Target::Native));
        assert!(ingot.diagnostics.is_empty());

        let Config::Workspace(workspace) = parse("[workspace]\ntarget = \"evm\"\nmembers = []\n")
        else {
            panic!("expected a workspace config");
        };
        assert_eq!(workspace.workspace.target, Some(Target::Evm));

        let Config::Ingot(ingot) =
            parse("[ingot]\nname = \"a\"\nversion = \"0.1.0\"\ntarget = 1\n")
        else {
            panic!("expected an ingot config");
        };
        assert_eq!(ingot.target, None);
        assert!(matches!(
            ingot.diagnostics.as_slice(),
            [ConfigDiagnostic::UnexpectedTomlData { .. }]
        ));
    }

    #[test]
    fn reports_diagnostics_for_dependency_url_join_errors() {
        let config = IngotConfig {
            metadata: IngotMetadata::default(),
            target: None,
            arithmetic: None,
            dependency_arithmetic: None,
            profiles: BTreeMap::new(),
            dependency_entries: vec![DependencyEntry::new(
                SmolStr::new("dep"),
                DependencyEntryLocation::RelativePath("http://[::1".into()),
                DependencyArguments::default(),
            )],
            assets: Vec::new(),
            diagnostics: Vec::new(),
        };

        let (dependencies, diagnostics) =
            config.dependencies(&Url::parse("file:///workspace/root/").unwrap());

        assert!(dependencies.is_empty());
        assert_eq!(diagnostics.len(), 1);
        assert!(matches!(
            &diagnostics[0],
            ConfigDiagnostic::InvalidDependencyPath { alias, value }
                if alias.as_str() == "dep" && value.as_str() == "http://[::1"
        ));
    }

    #[test]
    fn parses_name_only_dependency() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
util = { name = "utils" }
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        assert_eq!(
            dependencies(&config, &Url::parse("file:///workspace/root/").unwrap()).len(),
            1
        );
        let dependencies = dependencies(&config, &Url::parse("file:///workspace/root/").unwrap());
        let dependency = &dependencies[0];
        assert_eq!(dependency.arguments.name.as_deref(), Some("utils"));
        assert!(matches!(
            dependency.location,
            DependencyLocation::WorkspaceCurrent
        ));
    }

    #[test]
    fn parses_allow_unsafe_dependency_flag() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
trusted = { path = "../trusted", allow_unsafe = true }
plain = { path = "../plain" }
bad = { path = "../bad", allow_unsafe = "yes" }
"#;
        let Config::Ingot(config) = Config::parse(toml).expect("config parses") else {
            panic!("expected ingot config");
        };
        let (dependencies, diagnostics) =
            config.dependencies(&Url::parse("file:///workspace/root/").unwrap());
        let allows = |alias: &str| {
            dependencies
                .iter()
                .find(|dependency| dependency.alias == alias)
                .expect("dependency parsed")
                .arguments
                .allow_unsafe
        };
        assert!(allows("trusted"));
        assert!(!allows("plain"));
        assert!(!allows("bad"));
        assert_eq!(
            config.diagnostics,
            vec![ConfigDiagnostic::UnexpectedTomlData {
                field: "dependencies.bad.allow_unsafe".into(),
                found: "string".into(),
                expected: Some("boolean".into()),
            }],
            "{diagnostics:?}"
        );
    }

    #[test]
    fn parses_alias_only_dependency() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
util = true
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        let dependencies = dependencies(&config, &Url::parse("file:///workspace/root/").unwrap());
        let dependency = &dependencies[0];
        assert_eq!(dependency.arguments.name.as_deref(), Some("util"));
        assert!(matches!(
            dependency.location,
            DependencyLocation::WorkspaceCurrent
        ));
    }

    #[test]
    fn parses_alias_version_dependency() {
        let toml = r#"
[ingot]
name = "root"
version = "1.0.0"

[dependencies]
util = "0.1.0"
"#;
        let config_file = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config_file else {
            panic!("expected ingot config");
        };
        let dependencies = dependencies(&config, &Url::parse("file:///workspace/root/").unwrap());
        let dependency = &dependencies[0];
        assert_eq!(dependency.arguments.name.as_deref(), Some("util"));
        assert_eq!(
            dependency
                .arguments
                .version
                .as_ref()
                .map(|version| version.to_string()),
            Some("0.1.0".to_string())
        );
        assert!(matches!(
            dependency.location,
            DependencyLocation::WorkspaceCurrent
        ));
    }

    #[test]
    fn resolves_arithmetic_mode_with_ingot_profile_precedence() {
        let ingot = IngotConfig {
            metadata: IngotMetadata::default(),
            target: None,
            arithmetic: Some(ArithmeticMode::Unchecked),
            dependency_arithmetic: None,
            profiles: BTreeMap::from([(
                SmolStr::new("release"),
                ProfileSettings {
                    arithmetic: Some(ArithmeticMode::Checked),
                    dependency_arithmetic: None,
                    extra: toml::value::Table::new(),
                },
            )]),
            dependency_entries: vec![],
            assets: vec![],
            diagnostics: vec![],
        };
        let workspace = WorkspaceConfig {
            workspace: WorkspaceSettings {
                arithmetic: Some(ArithmeticMode::Checked),
                profiles: BTreeMap::from([(
                    SmolStr::new("release"),
                    ProfileSettings {
                        arithmetic: Some(ArithmeticMode::Unchecked),
                        dependency_arithmetic: None,
                        extra: toml::value::Table::new(),
                    },
                )]),
                ..WorkspaceSettings::default()
            },
            diagnostics: vec![],
        };

        assert_eq!(
            resolve_arithmetic_mode(Some(&ingot), Some(&workspace), "release"),
            Some(ArithmeticMode::Checked)
        );
        assert_eq!(
            resolve_arithmetic_mode(Some(&ingot), Some(&workspace), "dev"),
            Some(ArithmeticMode::Unchecked)
        );
    }

    #[test]
    fn resolves_arithmetic_mode_from_workspace_when_ingot_has_no_override() {
        let workspace = WorkspaceConfig {
            workspace: WorkspaceSettings {
                arithmetic: Some(ArithmeticMode::Unchecked),
                profiles: BTreeMap::from([(
                    SmolStr::new("release"),
                    ProfileSettings {
                        arithmetic: Some(ArithmeticMode::Checked),
                        dependency_arithmetic: None,
                        extra: toml::value::Table::new(),
                    },
                )]),
                ..WorkspaceSettings::default()
            },
            diagnostics: vec![],
        };

        assert_eq!(
            resolve_arithmetic_mode(None, Some(&workspace), "release"),
            Some(ArithmeticMode::Checked)
        );
        assert_eq!(
            resolve_arithmetic_mode(None, Some(&workspace), "dev"),
            Some(ArithmeticMode::Unchecked)
        );
        assert_eq!(resolve_arithmetic_mode(None, None, "dev"), None);
    }

    #[test]
    fn parses_root_profiles_as_ingot_config() {
        let toml = r#"
[ingot]
name = "root"
version = "0.1.0"

[profiles.release]
arithmetic = "unchecked"
dependency-arithmetic = "checked"
"#;
        let config = Config::parse(toml).expect("config parses");
        let Config::Ingot(config) = config else {
            panic!("expected ingot config");
        };
        assert_eq!(
            config.arithmetic_for_profile("release"),
            Some(ArithmeticMode::Unchecked)
        );
        assert_eq!(
            config.dependency_arithmetic_for_profile("release"),
            Some(DependencyArithmeticMode::Checked)
        );
    }

    #[test]
    fn resolves_dependency_arithmetic_mode_with_profile_precedence() {
        let ingot = IngotConfig {
            metadata: IngotMetadata::default(),
            target: None,
            arithmetic: None,
            dependency_arithmetic: Some(DependencyArithmeticMode::Checked),
            profiles: BTreeMap::from([(
                SmolStr::new("release"),
                ProfileSettings {
                    arithmetic: None,
                    dependency_arithmetic: Some(DependencyArithmeticMode::Unchecked),
                    extra: toml::value::Table::new(),
                },
            )]),
            dependency_entries: vec![],
            assets: vec![],
            diagnostics: vec![],
        };
        let workspace = WorkspaceConfig {
            workspace: WorkspaceSettings {
                dependency_arithmetic: Some(DependencyArithmeticMode::Unchecked),
                profiles: BTreeMap::from([(
                    SmolStr::new("release"),
                    ProfileSettings {
                        arithmetic: None,
                        dependency_arithmetic: Some(DependencyArithmeticMode::Checked),
                        extra: toml::value::Table::new(),
                    },
                )]),
                ..WorkspaceSettings::default()
            },
            diagnostics: vec![],
        };

        assert_eq!(
            resolve_dependency_arithmetic_mode(Some(&ingot), Some(&workspace), "release"),
            DependencyArithmeticMode::Unchecked
        );
        assert_eq!(
            resolve_dependency_arithmetic_mode(Some(&ingot), Some(&workspace), "dev"),
            DependencyArithmeticMode::Checked
        );
        assert_eq!(
            resolve_dependency_arithmetic_mode(None, Some(&workspace), "release"),
            DependencyArithmeticMode::Checked
        );
        assert_eq!(
            resolve_dependency_arithmetic_mode(None, None, "dev"),
            DependencyArithmeticMode::Defer
        );
    }

    #[test]
    fn parses_valid_and_rejects_invalid_and_duplicate_asset_paths() {
        let valid_toml = r#"
[ingot]
name = "app"
version = "0.1.0"
assets = ["idl/webgpu.webidl", "abi/erc20.json", "schema.txt"]
"#;
        let Config::Ingot(cfg) = Config::parse(valid_toml).unwrap() else {
            panic!("expected ingot config");
        };
        assert!(cfg.diagnostics.is_empty());
        assert_eq!(
            cfg.assets.iter().map(|p| p.as_str()).collect::<Vec<_>>(),
            vec!["idl/webgpu.webidl", "abi/erc20.json", "schema.txt"]
        );

        let invalid_toml = r#"
[ingot]
name = "app"
version = "0.1.0"
assets = [
    "",
    "../secret.txt",
    "a/../b",
    "./a.txt",
    "a/./b",
    "a//b",
    "dir/",
    "/abs/path",
    "a\\b",
    "file:///etc/passwd",
    "a#1",
    "a?x=1",
    "a%20b.txt",
    "ok.txt",
    "ok.txt",
]
"#;
        let Config::Ingot(cfg) = Config::parse(invalid_toml).unwrap() else {
            panic!("expected ingot config");
        };
        assert_eq!(
            cfg.assets.iter().map(|p| p.as_str()).collect::<Vec<_>>(),
            vec!["ok.txt"]
        );
        let invalid_count = cfg
            .diagnostics
            .iter()
            .filter(|d| matches!(d, ConfigDiagnostic::InvalidAssetPath { .. }))
            .count();
        let dup_count = cfg
            .diagnostics
            .iter()
            .filter(|d| matches!(d, ConfigDiagnostic::DuplicateAssetPath { .. }))
            .count();
        assert_eq!(invalid_count, 13);
        assert_eq!(dup_count, 1);

        let both_toml = r#"
assets = ["a.txt"]

[ingot]
name = "app"
version = "0.1.0"
assets = ["b.txt"]
"#;
        let Config::Ingot(cfg) = Config::parse(both_toml).unwrap() else {
            panic!("expected ingot config");
        };
        assert!(
            cfg.diagnostics
                .iter()
                .any(|d| matches!(d, ConfigDiagnostic::DuplicateAssetsField))
        );

        let non_array_toml = r#"
[ingot]
name = "app"
version = "0.1.0"
assets = "not-an-array"
"#;
        let Config::Ingot(cfg) = Config::parse(non_array_toml).unwrap() else {
            panic!("expected ingot config");
        };
        assert!(cfg.diagnostics.iter().any(|d| matches!(
            d,
            ConfigDiagnostic::UnexpectedTomlData { field, .. } if field == "ingot.assets"
        )));
    }
}
