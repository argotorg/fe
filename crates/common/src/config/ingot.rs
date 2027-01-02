use std::collections::{BTreeMap, BTreeSet};

use camino::Utf8PathBuf;
use smol_str::SmolStr;
use toml::Value;

use crate::{compilation::Target, ingot::Version};

use super::{
    ArithmeticMode, ConfigDiagnostic, DependencyArithmeticMode, ProfileSettings, dependency,
    is_valid_name, parse_arithmetic_field, parse_dependency_arithmetic_field, parse_profiles_table,
    parse_string_array_field, parse_target_field,
};

#[derive(Debug, Default, Clone, PartialEq, Eq, Hash)]
pub struct IngotMetadata {
    pub name: Option<SmolStr>,
    pub version: Option<Version>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IngotConfig {
    pub metadata: IngotMetadata,
    pub target: Option<Target>,
    pub arithmetic: Option<ArithmeticMode>,
    pub dependency_arithmetic: Option<DependencyArithmeticMode>,
    pub profiles: BTreeMap<SmolStr, ProfileSettings>,
    pub dependency_entries: Vec<dependency::DependencyEntry>,
    pub assets: Vec<Utf8PathBuf>,
    pub diagnostics: Vec<ConfigDiagnostic>,
}

/// Validates and normalizes a manifest asset path.
///
/// Rejects empty paths, roots, URL schemes, backslashes, ASCII control
/// characters, URL-significant characters (`#`, `?`, `%`), leading or trailing
/// slashes, empty path segments, `.`, and `..`.
pub fn parse_asset_path(value: &str) -> Option<Utf8PathBuf> {
    if value.is_empty()
        || dependency::has_root(value)
        || dependency::has_url_scheme(value)
        || value.starts_with('/')
        || value.ends_with('/')
        || value.contains('\\')
        || value
            .chars()
            .any(|c| c.is_ascii_control() || matches!(c, '#' | '?' | '%'))
    {
        return None;
    }
    for segment in value.split('/') {
        if segment.is_empty() || segment == "." || segment == ".." {
            return None;
        }
    }
    Some(Utf8PathBuf::from(value))
}

/// Joins a validated relative asset path onto an ingot base URL using
/// `path_segments_mut` so no fragment, query, or percent-encoding aliasing occurs.
pub fn join_asset_url(base: &url::Url, rel_path: &str) -> Option<url::Url> {
    let mut url = base.clone();
    url.set_query(None);
    url.set_fragment(None);
    {
        let mut segments = url.path_segments_mut().ok()?;
        segments.pop_if_empty();
        for segment in rel_path.split('/') {
            segments.push(segment);
        }
    }
    Some(url)
}

fn parse_assets(parsed: &Value, diagnostics: &mut Vec<ConfigDiagnostic>) -> Vec<Utf8PathBuf> {
    let ingot_assets = parsed
        .get("ingot")
        .and_then(|value| value.as_table())
        .and_then(|table| table.get("assets"));
    let root_assets = parsed
        .as_table()
        .and_then(|table| table.get("assets"))
        .filter(|_| parsed.get("ingot").is_some());
    if ingot_assets.is_some() && root_assets.is_some() {
        diagnostics.push(ConfigDiagnostic::DuplicateAssetsField);
    }
    let Some((parent, value)) = ingot_assets.map(|v| ("ingot", v)).or_else(|| {
        parsed
            .as_table()
            .and_then(|t| t.get("assets").map(|v| ("", v)))
    }) else {
        return Vec::new();
    };
    let raw_entries = parse_string_array_field(parent, "assets", value, diagnostics);
    let mut assets = Vec::new();
    let mut seen = BTreeSet::new();
    for entry in raw_entries {
        let Some(path) = parse_asset_path(entry.as_str()) else {
            diagnostics.push(ConfigDiagnostic::InvalidAssetPath { value: entry });
            continue;
        };
        if !seen.insert(path.clone()) {
            diagnostics.push(ConfigDiagnostic::DuplicateAssetPath { value: entry });
            continue;
        }
        assets.push(path);
    }
    assets
}

impl IngotConfig {
    pub fn parse_from_value(parsed: &Value) -> Self {
        let mut diagnostics = Vec::new();
        let (metadata, target, arithmetic, dependency_arithmetic) =
            parse_ingot(parsed, &mut diagnostics);
        let profiles = parsed
            .as_table()
            .map(|table| parse_profiles_table(table, &mut diagnostics))
            .unwrap_or_default();
        let dependency_entries = dependency::parse_root_dependencies(parsed, &mut diagnostics);
        let assets = parse_assets(parsed, &mut diagnostics);
        Self {
            metadata,
            target,
            arithmetic,
            dependency_arithmetic,
            profiles,
            dependency_entries,
            assets,
            diagnostics,
        }
    }

    pub fn arithmetic_for_profile(&self, profile: &str) -> Option<ArithmeticMode> {
        self.profiles
            .get(profile)
            .and_then(|settings| settings.arithmetic)
    }

    pub fn dependency_arithmetic_for_profile(
        &self,
        profile: &str,
    ) -> Option<DependencyArithmeticMode> {
        self.profiles
            .get(profile)
            .and_then(|settings| settings.dependency_arithmetic)
    }
}

pub(crate) fn parse_ingot(
    parsed: &Value,
    diagnostics: &mut Vec<ConfigDiagnostic>,
) -> (
    IngotMetadata,
    Option<Target>,
    Option<ArithmeticMode>,
    Option<DependencyArithmeticMode>,
) {
    let mut metadata = IngotMetadata::default();
    let mut target = None;
    let mut arithmetic = None;
    let mut dependency_arithmetic = None;

    let table = match parsed.get("ingot").and_then(|value| value.as_table()) {
        Some(table) => Some(table),
        None => parsed.as_table(),
    };

    if let Some(table) = table {
        if let Some(name) = table.get("name") {
            match name.as_str() {
                Some(name) if is_valid_name(name) => metadata.name = Some(SmolStr::new(name)),
                Some(name) => diagnostics.push(ConfigDiagnostic::InvalidName(SmolStr::new(name))),
                None => diagnostics.push(ConfigDiagnostic::InvalidName(SmolStr::new(
                    name.to_string(),
                ))),
            }
        } else {
            diagnostics.push(ConfigDiagnostic::MissingName);
        }

        if let Some(version) = table.get("version") {
            match version.as_str().and_then(|value| value.parse().ok()) {
                Some(version) => metadata.version = Some(version),
                None => diagnostics.push(ConfigDiagnostic::InvalidVersion(SmolStr::from(
                    version.to_string(),
                ))),
            }
        } else {
            diagnostics.push(ConfigDiagnostic::MissingVersion);
        }

        target = parse_target_field("ingot", table, diagnostics);
        arithmetic = parse_arithmetic_field("ingot", table, diagnostics);
        dependency_arithmetic = parse_dependency_arithmetic_field("ingot", table, diagnostics);
    } else {
        diagnostics.push(ConfigDiagnostic::MissingIngotMetadata);
    }

    (metadata, target, arithmetic, dependency_arithmetic)
}
