#![allow(clippy::too_many_arguments)] // salsa-generated input constructor takes multiple fields

use std::collections::{HashMap, HashSet};

use petgraph::Direction::Incoming;
use petgraph::graph::{DiGraph, NodeIndex};
use petgraph::visit::{Dfs, EdgeRef};
use salsa::Setter;
use smol_str::SmolStr;
use url::Url;

use super::{DependencyAlias, DependencyArguments, RemoteFiles, WorkspaceMemberRecord};
use crate::{InputDb, config::ArithmeticMode, ingot::Version, stdlib::is_embedded_builtin};

type EdgeWeight = (DependencyAlias, DependencyArguments);
pub type OutgoingDependencyEdge = (Url, DependencyAlias, DependencyArguments);

struct WorkspaceBuiltinTargets {
    selected_core: Option<Url>,
    selected_std: Option<Url>,
    auth_core: Option<Url>,
    auth_std: Option<Url>,
}

impl WorkspaceBuiltinTargets {
    fn is_empty(&self) -> bool {
        self.selected_core.is_none() && self.selected_std.is_none()
    }

    fn implicit_targets_for(
        &self,
        url: &Url,
        has_explicit_core: bool,
        has_explicit_std: bool,
    ) -> [Option<(&'static str, &Url)>; 2] {
        let is_core =
            self.selected_core.as_ref() == Some(url) || self.auth_core.as_ref() == Some(url);
        let is_std = self.selected_std.as_ref() == Some(url) || self.auth_std.as_ref() == Some(url);

        // `core` is not given `std`, as the embedded one is not: a grant that
        // `std` makes is no grant to `core`.
        let core_target = (!is_core && !has_explicit_core)
            .then_some(self.selected_core.as_ref())
            .flatten()
            .map(|target| ("core", target));
        let std_target = (!is_core && !is_std && !has_explicit_std)
            .then_some(self.selected_std.as_ref())
            .flatten()
            .map(|target| ("std", target));
        [core_target, std_target]
    }
}

fn explicit_builtin_overrides(
    graph: &DiGraph<Url, EdgeWeight>,
    idx: Option<NodeIndex>,
) -> (bool, bool) {
    let Some(idx) = idx else {
        return (false, false);
    };
    let (mut has_core, mut has_std) = (false, false);
    for edge in graph.edges(idx) {
        match edge.weight().0.as_str() {
            "core" => has_core = true,
            "std" => has_std = true,
            _ => {}
        }
        if has_core && has_std {
            break;
        }
    }
    (has_core, has_std)
}

#[salsa::input]
#[derive(Debug)]
pub struct DependencyGraph {
    graph: DiGraph<Url, EdgeWeight>,
    node_map: HashMap<Url, NodeIndex>,
    git_locations: HashMap<Url, RemoteFiles>,
    reverse_git_map: HashMap<RemoteFiles, Url>,
    ingots_by_metadata: HashMap<(SmolStr, Version), Url>,
    workspace_members: HashMap<Url, Vec<WorkspaceMemberRecord>>,
    /// Unique `core` or `std` member URLs per workspace.
    /// Kept separate from `workspace_members` so tracking a non-default
    /// builtin dependency does not add it to a workspace's selected targets.
    workspace_builtin_members: HashMap<(Url, SmolStr), Url>,
    workspace_root_by_member: HashMap<Url, Url>,
    /// Reference counts of workspace roots appearing as values in
    /// `workspace_root_by_member`, keeping `is_workspace_root` O(1).
    workspace_root_member_counts: HashMap<Url, usize>,
    expected_member_metadata: HashMap<Url, (Url, SmolStr, Version)>,
    forced_dependency_arithmetic: HashMap<Url, ArithmeticMode>,
    /// The ingots and workspaces a build was asked for, not reached as
    /// dependencies.
    root_ingots: HashSet<Url>,
    /// Raw `(ingot fe.toml, optional workspace fe.toml)` text last resolved
    /// into dependency edges for an ingot.
    resolved_manifest_snapshots: HashMap<Url, (String, Option<String>)>,
}

#[salsa::tracked]
impl DependencyGraph {
    pub fn default(db: &dyn InputDb) -> Self {
        DependencyGraph::new(
            db,
            DiGraph::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashMap::new(),
            HashSet::new(),
            HashMap::new(),
        )
    }

    fn allocate_node(
        graph: &mut DiGraph<Url, EdgeWeight>,
        node_map: &mut HashMap<Url, NodeIndex>,
        url: &Url,
    ) -> NodeIndex {
        if let Some(&idx) = node_map.get(url) {
            idx
        } else {
            let idx = graph.add_node(url.clone());
            node_map.insert(url.clone(), idx);
            idx
        }
    }

    fn insert_member_root_entry(
        roots: &mut HashMap<Url, Url>,
        counts: &mut HashMap<Url, usize>,
        member_url: Url,
        workspace_root: Url,
    ) -> bool {
        if roots.get(&member_url) == Some(&workspace_root) {
            return false;
        }
        if let Some(prev_ws) = roots.insert(member_url, workspace_root.clone()) {
            Self::decrement_workspace_root_count(counts, &prev_ws);
        }
        *counts.entry(workspace_root).or_insert(0) += 1;
        true
    }

    fn remove_member_root_entry(
        roots: &mut HashMap<Url, Url>,
        counts: &mut HashMap<Url, usize>,
        member_url: &Url,
    ) -> bool {
        let Some(prev_ws) = roots.remove(member_url) else {
            return false;
        };
        Self::decrement_workspace_root_count(counts, &prev_ws);
        true
    }

    fn decrement_workspace_root_count(counts: &mut HashMap<Url, usize>, workspace_root: &Url) {
        if let Some(count) = counts.get_mut(workspace_root) {
            if *count <= 1 {
                counts.remove(workspace_root);
            } else {
                *count -= 1;
            }
        }
    }

    pub fn ensure_node(&self, db: &mut dyn InputDb, url: &Url) {
        if self.node_map(db).contains_key(url) {
            return;
        }
        let mut graph = self.graph(db).clone();
        let mut node_map = self.node_map(db).clone();
        Self::allocate_node(&mut graph, &mut node_map, url);
        self.set_graph(db).to(graph);
        self.set_node_map(db).to(node_map);
    }

    pub fn register_ingot_metadata(
        &self,
        db: &mut dyn InputDb,
        url: &Url,
        name: SmolStr,
        version: Version,
    ) {
        let mut map = self.ingots_by_metadata(db).clone();
        map.entry((name, version)).or_insert_with(|| url.clone());
        self.set_ingots_by_metadata(db).to(map);
    }

    pub fn ingot_by_name_version(
        &self,
        db: &dyn InputDb,
        name: &SmolStr,
        version: &Version,
    ) -> Option<Url> {
        self.ingots_by_metadata(db)
            .get(&(name.clone(), version.clone()))
            .cloned()
    }

    pub fn register_workspace_member(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        member: WorkspaceMemberRecord,
    ) {
        let mut members = self.workspace_members(db).clone();
        let entry = members.entry(workspace_root.clone()).or_default();
        let prev_name = entry
            .iter()
            .find(|record| record.url == member.url)
            .map(|record| record.name.clone());
        if let Some(existing) = entry.iter_mut().find(|record| record.url == member.url) {
            *existing = member.clone();
        } else {
            entry.push(member.clone());
        }
        let mut updated_names = Vec::new();
        if let Some(prev) = prev_name.as_deref()
            && matches!(prev, "core" | "std")
        {
            updated_names.push(SmolStr::new(prev));
        }
        if matches!(member.name.as_str(), "core" | "std") && !updated_names.contains(&member.name) {
            updated_names.push(member.name.clone());
        }
        let mut builtin_updates = Vec::new();
        for name in updated_names {
            let mut matches = entry
                .iter()
                .filter(|record| record.name == name)
                .map(|record| record.url.clone());
            let first = matches.next();
            let unique = if matches.next().is_some() {
                None
            } else {
                first
            };
            builtin_updates.push((name, unique));
        }
        self.set_workspace_members(db).to(members);

        if !builtin_updates.is_empty() {
            let mut builtins = self.workspace_builtin_members(db).clone();
            let mut builtins_changed = false;
            for (name, unique) in builtin_updates {
                let key = (workspace_root.clone(), name);
                match unique {
                    Some(url) => {
                        if builtins.get(&key) != Some(&url) {
                            builtins.insert(key, url);
                            builtins_changed = true;
                        }
                    }
                    None => {
                        builtins_changed |= builtins.remove(&key).is_some();
                    }
                }
            }
            if builtins_changed {
                self.set_workspace_builtin_members(db).to(builtins);
            }
        }

        self.register_workspace_member_root(db, workspace_root, &member.url);
    }

    pub fn workspace_builtin_member(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
        name: &str,
    ) -> Option<Url> {
        self.workspace_builtin_members(db)
            .get(&(workspace_root.clone(), SmolStr::new(name)))
            .cloned()
    }

    /// Registers `member_url` as the workspace's unique `core` or `std` member
    /// without adding it to `workspace_members`, so non-default builtin
    /// dependencies are not promoted to selected top-level build targets.
    pub fn register_workspace_builtin_member(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        name: SmolStr,
        member_url: &Url,
    ) {
        if !matches!(name.as_str(), "core" | "std") {
            return;
        }
        let mut builtins = self.workspace_builtin_members(db).clone();
        let key = (workspace_root.clone(), name);
        if builtins.get(&key) != Some(member_url) {
            builtins.insert(key, member_url.clone());
            self.set_workspace_builtin_members(db).to(builtins);
        }
        self.register_workspace_member_root(db, workspace_root, member_url);
    }

    pub fn unregister_workspace_builtin_name(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        name: &str,
    ) {
        let mut builtins = self.workspace_builtin_members(db).clone();
        if builtins
            .remove(&(workspace_root.clone(), SmolStr::new(name)))
            .is_some()
        {
            self.set_workspace_builtin_members(db).to(builtins);
        }
    }

    /// Removes any registered `core` or `std` builtin entry matching
    /// `member_url`, the workspace root itself, or `(workspace_root, name)` so
    /// stale builtin selections never outlive revalidation on a warm database.
    pub fn unregister_workspace_builtin_member(
        &self,
        db: &mut dyn InputDb,
        workspace_root: Option<&Url>,
        name: Option<&str>,
        member_url: &Url,
    ) {
        let mut builtins = self.workspace_builtin_members(db).clone();
        let matching_keys: Vec<_> = builtins
            .iter()
            .filter_map(|((ws, reserved_name), url)| {
                let matches = url == member_url
                    || ws == member_url
                    || (workspace_root == Some(ws)
                        && name.is_some_and(|n| reserved_name.as_str() == n));
                matches.then(|| (ws.clone(), reserved_name.clone()))
            })
            .collect();
        if matching_keys.is_empty() {
            return;
        }
        for key in matching_keys {
            builtins.remove(&key);
        }
        self.set_workspace_builtin_members(db).to(builtins);
    }

    /// Removes every `core` or `std` builtin entry under `workspace_root`
    /// before re-evaluating the workspace's members.
    pub fn clear_workspace_builtin_members(&self, db: &mut dyn InputDb, workspace_root: &Url) {
        let mut builtins = self.workspace_builtin_members(db).clone();
        let removed_core = builtins
            .remove(&(workspace_root.clone(), SmolStr::new_inline("core")))
            .is_some();
        let removed_std = builtins
            .remove(&(workspace_root.clone(), SmolStr::new_inline("std")))
            .is_some();
        if removed_core || removed_std {
            self.set_workspace_builtin_members(db).to(builtins);
        }
    }

    /// Clears selected member records and any `core` or `std` builtin entries
    /// under `workspace_root` while keeping `workspace_root` registered as a
    /// known workspace root before re-evaluating its manifest.
    pub fn clear_workspace_members(&self, db: &mut dyn InputDb, workspace_root: &Url) {
        let mut members = self.workspace_members(db).clone();
        let had_key = members.contains_key(workspace_root);
        let entry = members.entry(workspace_root.clone()).or_default();
        let had_members = !entry.is_empty();
        entry.clear();
        if had_members || !had_key {
            self.set_workspace_members(db).to(members);
        }
        self.clear_workspace_builtin_members(db, workspace_root);
    }

    /// Removes `workspace_root` as a known workspace and clears all member
    /// records, reverse member mappings, expected member metadata, and builtin
    /// entries associated with it.
    pub fn remove_workspace_root(&self, db: &mut dyn InputDb, workspace_root: &Url) {
        if !self.is_workspace_root(db, workspace_root) {
            return;
        }
        let mut members = self.workspace_members(db).clone();
        if members.remove(workspace_root).is_some() {
            self.set_workspace_members(db).to(members);
        }
        self.clear_workspace_builtin_members(db, workspace_root);
        self.reconcile_workspace_member_roots(db, workspace_root, &HashSet::new());
    }

    pub fn has_workspace_members_entry(&self, db: &dyn InputDb, workspace_root: &Url) -> bool {
        self.workspace_members(db).contains_key(workspace_root)
    }

    /// Replaces the selected member records under `workspace_root` with `records`
    /// (keeping `workspace_root` registered) and updates `workspace_root_by_member`
    /// and `workspace_builtin_members` for any unique `core`/`std` entries in
    /// `records`.
    pub fn replace_workspace_members(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        records: Vec<WorkspaceMemberRecord>,
    ) {
        let unchanged = self
            .workspace_members(db)
            .get(workspace_root)
            .is_some_and(|existing| existing == &records);
        if !unchanged {
            let mut members = self.workspace_members(db).clone();
            members.insert(workspace_root.clone(), records.clone());
            self.set_workspace_members(db).to(members);
        }

        // Ensure reverse member roots exist for newly selected records without
        // overwriting ownership already assigned to another workspace.
        let missing_roots: Vec<Url> = {
            let roots = self.workspace_root_by_member(db);
            records
                .iter()
                .filter(|record| !roots.contains_key(&record.url))
                .map(|record| record.url.clone())
                .collect()
        };
        if !missing_roots.is_empty() {
            let mut roots = self.workspace_root_by_member(db).clone();
            let mut counts = self.workspace_root_member_counts(db).clone();
            for url in missing_roots {
                Self::insert_member_root_entry(
                    &mut roots,
                    &mut counts,
                    url,
                    workspace_root.clone(),
                );
            }
            self.set_workspace_root_by_member(db).to(roots);
            self.set_workspace_root_member_counts(db).to(counts);
        }

        // Sync any unique selected `core`/`std` records into `workspace_builtin_members`
        // without clobbering a valid non-default builtin already registered under
        // `workspace_root`.
        for reserved in ["core", "std"] {
            let mut matches = records
                .iter()
                .filter(|record| record.name.as_str() == reserved)
                .map(|record| record.url.clone());
            if let Some(url) = matches.next()
                && matches.next().is_none()
                && self
                    .workspace_root_by_member(db)
                    .get(&url)
                    .is_none_or(|owner| owner == workspace_root)
            {
                self.register_workspace_builtin_member(
                    db,
                    workspace_root,
                    SmolStr::new_inline(reserved),
                    &url,
                );
            }
        }
    }

    /// Removes `member_url` from `workspace_root`'s selected member records
    /// without removing `workspace_root` itself.
    pub fn remove_workspace_member_record(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        member_url: &Url,
    ) {
        let has_member = self
            .workspace_members(db)
            .get(workspace_root)
            .is_some_and(|records| records.iter().any(|record| record.url == *member_url));
        if !has_member {
            return;
        }
        let mut members = self.workspace_members(db).clone();
        if let Some(records) = members.get_mut(workspace_root) {
            records.retain(|record| record.url != *member_url);
        }
        self.set_workspace_members(db).to(members);
    }

    pub fn register_workspace_member_root(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        member_url: &Url,
    ) {
        if self.workspace_root_by_member(db).get(member_url) == Some(workspace_root) {
            return;
        }
        let mut roots = self.workspace_root_by_member(db).clone();
        let mut counts = self.workspace_root_member_counts(db).clone();
        if Self::insert_member_root_entry(
            &mut roots,
            &mut counts,
            member_url.clone(),
            workspace_root.clone(),
        ) {
            self.set_workspace_root_by_member(db).to(roots);
            self.set_workspace_root_member_counts(db).to(counts);
        }
    }

    /// Removes `member_url` from `workspace_root_by_member` and clears any
    /// expected workspace member metadata for it.
    pub fn unregister_workspace_member_root(&self, db: &mut dyn InputDb, member_url: &Url) {
        if self.workspace_root_by_member(db).contains_key(member_url) {
            let mut roots = self.workspace_root_by_member(db).clone();
            let mut counts = self.workspace_root_member_counts(db).clone();
            if Self::remove_member_root_entry(&mut roots, &mut counts, member_url) {
                self.set_workspace_root_by_member(db).to(roots);
                self.set_workspace_root_member_counts(db).to(counts);
            }
        }
        let mut expected = self.expected_member_metadata(db).clone();
        if expected.remove(member_url).is_some() {
            self.set_expected_member_metadata(db).to(expected);
        }
    }

    /// Removes stale reverse workspace-member mappings under `workspace_root`
    /// for URLs not present in `retained_member_urls`, preserving legitimate
    /// non-default and out-of-tree workspace members while revoking removed ones.
    pub fn reconcile_workspace_member_roots(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        retained_member_urls: &HashSet<Url>,
    ) {
        let removed: Vec<Url> = self
            .workspace_root_by_member(db)
            .iter()
            .filter(|&(member_url, ws)| {
                ws == workspace_root && !retained_member_urls.contains(member_url)
            })
            .map(|(member_url, _)| member_url.clone())
            .collect();
        if !removed.is_empty() {
            let mut roots = self.workspace_root_by_member(db).clone();
            let mut counts = self.workspace_root_member_counts(db).clone();
            for member_url in &removed {
                Self::remove_member_root_entry(&mut roots, &mut counts, member_url);
            }
            self.set_workspace_root_by_member(db).to(roots);
            self.set_workspace_root_member_counts(db).to(counts);
        }

        let current_expected = self.expected_member_metadata(db);
        let expected_to_remove: Vec<Url> = current_expected
            .iter()
            .filter(|&(member_url, (owner_ws, _, _))| {
                removed.contains(member_url)
                    || (owner_ws == workspace_root && !retained_member_urls.contains(member_url))
            })
            .map(|(member_url, _)| member_url.clone())
            .collect();
        if !expected_to_remove.is_empty() {
            let mut expected = current_expected.clone();
            for member_url in expected_to_remove {
                expected.remove(&member_url);
            }
            self.set_expected_member_metadata(db).to(expected);
        }
    }

    pub fn workspace_member_records(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
    ) -> Vec<WorkspaceMemberRecord> {
        self.workspace_members(db)
            .get(workspace_root)
            .cloned()
            .unwrap_or_default()
    }

    pub fn selected_workspace_builtins(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
    ) -> (Option<Url>, Option<Url>) {
        let Some(members) = self.workspace_members(db).get(workspace_root) else {
            return (None, None);
        };
        let mut core_url = None;
        let mut std_url = None;
        for member in members {
            if core_url.is_none() && member.name.as_str() == "core" {
                core_url = Some(member.url.clone());
            } else if std_url.is_none() && member.name.as_str() == "std" {
                std_url = Some(member.url.clone());
            }
            if core_url.is_some() && std_url.is_some() {
                break;
            }
        }
        (core_url, std_url)
    }

    pub fn workspace_roots(&self, db: &dyn InputDb) -> Vec<Url> {
        self.workspace_members(db).keys().cloned().collect()
    }

    /// Ensure the workspace root has an entry in the members map even when
    /// it has zero named members (e.g. a workspace with only glob patterns
    /// that match nothing yet). Without this the root would be invisible to
    /// `workspace_roots()`.
    pub fn ensure_workspace_root(&self, db: &mut dyn InputDb, workspace_root: &Url) {
        let mut members = self.workspace_members(db).clone();
        if members.contains_key(workspace_root) {
            return;
        }
        members.entry(workspace_root.clone()).or_default();
        self.set_workspace_members(db).to(members);
    }

    pub fn workspace_members_by_name(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
        name: &SmolStr,
    ) -> Vec<WorkspaceMemberRecord> {
        self.workspace_members(db)
            .get(workspace_root)
            .map(|members| {
                members
                    .iter()
                    .filter(|member| member.name == *name)
                    .cloned()
                    .collect()
            })
            .unwrap_or_default()
    }

    pub fn workspace_root_for_member(&self, db: &dyn InputDb, url: &Url) -> Option<Url> {
        self.workspace_root_by_member(db).get(url).cloned()
    }

    pub fn register_expected_member_metadata(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        url: &Url,
        name: SmolStr,
        version: Version,
    ) {
        let mut map = self.expected_member_metadata(db).clone();
        map.insert(url.clone(), (workspace_root.clone(), name, version));
        self.set_expected_member_metadata(db).to(map);
    }

    pub fn expected_member_metadata_for(
        &self,
        db: &dyn InputDb,
        url: &Url,
    ) -> Option<(SmolStr, Version)> {
        self.expected_member_metadata(db)
            .get(url)
            .map(|(_, name, version)| (name.clone(), version.clone()))
    }

    pub fn clear_expected_member_metadata(&self, db: &mut dyn InputDb, url: &Url) {
        if !self.expected_member_metadata(db).contains_key(url) {
            return;
        }
        let mut map = self.expected_member_metadata(db).clone();
        map.remove(url);
        self.set_expected_member_metadata(db).to(map);
    }

    pub fn reconcile_workspace_expected_member_metadata(
        &self,
        db: &mut dyn InputDb,
        workspace_root: &Url,
        expected_by_member: &HashMap<Url, (SmolStr, Version)>,
    ) {
        let current = self.expected_member_metadata(db);
        let to_remove: Vec<Url> = current
            .iter()
            .filter(|&(member_url, (owner_ws, _, _))| {
                owner_ws == workspace_root && !expected_by_member.contains_key(member_url)
            })
            .map(|(member_url, _)| member_url.clone())
            .collect();
        let to_upsert: Vec<(Url, (Url, SmolStr, Version))> = expected_by_member
            .iter()
            .filter(|&(member_url, (name, version))| {
                !matches!(
                    current.get(member_url),
                    Some((ws, n, v)) if ws == workspace_root && n == name && v == version
                )
            })
            .map(|(member_url, (name, version))| {
                (
                    member_url.clone(),
                    (workspace_root.clone(), name.clone(), version.clone()),
                )
            })
            .collect();
        if to_remove.is_empty() && to_upsert.is_empty() {
            return;
        }
        let mut updated = current.clone();
        for member_url in to_remove {
            updated.remove(&member_url);
        }
        for (member_url, desired) in to_upsert {
            updated.insert(member_url, desired);
        }
        self.set_expected_member_metadata(db).to(updated);
    }

    pub fn contains_url(&self, db: &dyn InputDb, url: &Url) -> bool {
        self.node_map(db).contains_key(url)
    }

    pub fn record_resolved_manifest_snapshot(
        &self,
        db: &mut dyn InputDb,
        url: &Url,
        ingot_manifest: String,
        workspace_manifest: Option<String>,
    ) {
        let desired = (ingot_manifest, workspace_manifest);
        let current = self.resolved_manifest_snapshots(db);
        if current.get(url) == Some(&desired) {
            return;
        }
        let mut snapshots = current.clone();
        snapshots.insert(url.clone(), desired);
        self.set_resolved_manifest_snapshots(db).to(snapshots);
    }

    pub fn clear_resolved_manifest_snapshot(&self, db: &mut dyn InputDb, url: &Url) {
        if !self.resolved_manifest_snapshots(db).contains_key(url) {
            return;
        }
        let mut snapshots = self.resolved_manifest_snapshots(db).clone();
        snapshots.remove(url);
        self.set_resolved_manifest_snapshots(db).to(snapshots);
    }

    pub fn resolved_manifest_snapshot_matches(
        &self,
        db: &dyn InputDb,
        url: &Url,
        ingot_manifest: &str,
        workspace_manifest: Option<&str>,
    ) -> bool {
        matches!(
            self.resolved_manifest_snapshots(db).get(url),
            Some((saved_ingot, saved_ws))
                if saved_ingot == ingot_manifest && saved_ws.as_deref() == workspace_manifest
        )
    }

    /// Records `url` as an ingot or workspace a build was asked for.
    pub fn register_root_ingot(&self, db: &mut dyn InputDb, url: &Url) {
        let mut roots = self.root_ingots(db).clone();
        if roots.insert(url.clone()) {
            self.set_root_ingots(db).to(roots);
        }
    }

    /// Whether `url` is a workspace container manifest rather than an ingot.
    pub fn is_workspace_root(&self, db: &dyn InputDb, url: &Url) -> bool {
        self.workspace_members(db).contains_key(url)
            || self.workspace_root_member_counts(db).contains_key(url)
    }

    /// Whether `url` is the user's own code rather than a dependency: an
    /// ingot a build was asked for or a member of its workspace, an ingot
    /// nothing in the graph depends on, or one the graph does not know (a
    /// standalone file). Workspace container manifests and members of a
    /// dependency's workspace are not trust roots.
    pub fn is_trust_root(&self, db: &dyn InputDb, url: &Url) -> bool {
        if self.is_workspace_root(db, url) {
            return false;
        }
        let Some(&idx) = self.node_map(db).get(url) else {
            return true;
        };
        let members = self.workspace_root_by_member(db);
        let workspace = |url: &Url| members.get(url).unwrap_or(url).clone();
        let roots = self.root_ingots(db);
        if roots
            .iter()
            .any(|root| root == url || workspace(root) == workspace(url))
        {
            return true;
        }
        if !roots.is_empty() && members.contains_key(url) {
            return false;
        }
        self.graph(db)
            .edges_directed(idx, Incoming)
            .next()
            .is_none()
            && self.implicit_builtin_dependents(db, url).is_empty()
    }

    /// The ingots that depend on `url`, each with whether it declares the
    /// dependency with `allow_unsafe = true`.
    pub fn dependents(&self, db: &dyn InputDb, url: &Url) -> Vec<(Url, bool)> {
        self.dependent_aliases(db, url)
            .into_iter()
            .map(|(source, _, allow_unsafe)| (source, allow_unsafe))
            .collect()
    }

    /// The ingots that depend on `url`, each with the alias it uses for `url`
    /// and whether that dependency allows unsafe code.
    pub fn dependent_aliases(
        &self,
        db: &dyn InputDb,
        url: &Url,
    ) -> Vec<(Url, DependencyAlias, bool)> {
        let Some(&idx) = self.node_map(db).get(url) else {
            return Vec::new();
        };
        let graph = self.graph(db);
        graph
            .edges_directed(idx, Incoming)
            .map(|edge| {
                let (alias, desc) = edge.weight();
                (
                    graph[edge.source()].clone(),
                    alias.clone(),
                    desc.allow_unsafe,
                )
            })
            .collect()
    }

    /// Whether `workspace_root` is a workspace a build was asked for, either
    /// directly or through one of its members. When no roots were recorded
    /// (such as synthetic unit-test databases), every workspace counts as
    /// checked.
    pub fn is_checked_workspace(&self, db: &dyn InputDb, workspace_root: &Url) -> bool {
        let roots = self.root_ingots(db);
        if roots.is_empty() {
            return true;
        }
        let members = self.workspace_root_by_member(db);
        roots
            .iter()
            .any(|root| root == workspace_root || members.get(root) == Some(workspace_root))
    }

    /// Returns the unique selected `core` or `std` member URL for
    /// `workspace_root`, independent of whether `workspace_root` is a checked
    /// workspace root. Builtin authority (such as calling non-`const` `extern`
    /// functions without `unsafe`) is gated separately by
    /// `is_authorized_builtin_library`.
    pub fn selected_workspace_builtin(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
        name: &str,
    ) -> Option<Url> {
        let registered = self.workspace_members_by_name(db, workspace_root, &SmolStr::new(name));
        let builtin_url = self.workspace_builtin_member(db, workspace_root, name)?;
        matches!(registered.as_slice(), [member] if member.url == builtin_url)
            .then_some(builtin_url)
    }

    fn workspace_builtin_targets_for(
        &self,
        db: &dyn InputDb,
        workspace_root: &Url,
    ) -> WorkspaceBuiltinTargets {
        WorkspaceBuiltinTargets {
            selected_core: self.selected_workspace_builtin(db, workspace_root, "core"),
            selected_std: self.selected_workspace_builtin(db, workspace_root, "std"),
            auth_core: self.workspace_builtin_member(db, workspace_root, "core"),
            auth_std: self.workspace_builtin_member(db, workspace_root, "std"),
        }
    }

    fn implicit_builtin_targets(
        &self,
        db: &dyn InputDb,
        graph: &DiGraph<Url, EdgeWeight>,
        members: &HashMap<Url, Url>,
        url: &Url,
        idx: Option<NodeIndex>,
    ) -> Vec<Url> {
        let Some(node_ws) = members.get(url) else {
            return Vec::new();
        };
        let builtins = self.workspace_builtin_targets_for(db, node_ws);
        if builtins.is_empty() {
            return Vec::new();
        }
        let (has_explicit_core, has_explicit_std) = explicit_builtin_overrides(graph, idx);
        builtins
            .implicit_targets_for(url, has_explicit_core, has_explicit_std)
            .into_iter()
            .flatten()
            .map(|(_, target)| target.clone())
            .collect()
    }

    /// Workspace members that implicitly depend on `url` because `url` is their
    /// workspace's selected `core` or `std` member and they do not declare an
    /// explicit override with that alias.
    pub fn implicit_builtin_dependents(&self, db: &dyn InputDb, url: &Url) -> Vec<Url> {
        let Some(ws) = self.workspace_root_for_member(db, url) else {
            return Vec::new();
        };
        let is_selected_core =
            self.selected_workspace_builtin(db, &ws, "core").as_ref() == Some(url);
        let is_selected_std = self.selected_workspace_builtin(db, &ws, "std").as_ref() == Some(url);
        if !is_selected_core && !is_selected_std {
            return Vec::new();
        }

        let graph = self.graph(db);
        let node_map = self.node_map(db);
        let members = self.workspace_root_by_member(db);
        let mut dependents: Vec<Url> = members
            .iter()
            .filter_map(|(candidate, candidate_ws)| {
                if candidate_ws != &ws || candidate == url || self.is_workspace_root(db, candidate)
                {
                    return None;
                }
                let idx = node_map.get(candidate).copied();
                self.implicit_builtin_targets(db, graph, members, candidate, idx)
                    .contains(url)
                    .then(|| candidate.clone())
            })
            .collect();
        dependents.sort_by(|left, right| left.as_str().cmp(right.as_str()));
        dependents.dedup();
        dependents
    }

    fn collect_ingots_for(
        &self,
        db: &dyn InputDb,
        root: &Url,
        include_foreign_implicit_builtins: bool,
        mut allow_edge: impl FnMut(
            &DiGraph<Url, EdgeWeight>,
            Option<&Url>,
            &HashMap<Url, Url>,
            petgraph::graph::EdgeReference<'_, EdgeWeight>,
        ) -> bool,
    ) -> HashSet<Url> {
        let graph = self.graph(db);
        let node_map = self.node_map(db);
        let members = self.workspace_root_by_member(db);
        let root_workspace = members.get(root);
        let mut pending = Vec::new();
        let mut collected = HashSet::new();

        let enqueue_implicit = |url: &Url,
                                idx: Option<NodeIndex>,
                                pending: &mut Vec<NodeIndex>,
                                collected: &mut HashSet<Url>| {
            let Some(node_ws) = members.get(url) else {
                return;
            };
            let same_workspace = root_workspace == Some(node_ws);
            if !include_foreign_implicit_builtins && !same_workspace {
                return;
            }
            for target in self.implicit_builtin_targets(db, graph, members, url, idx) {
                if let Some(&target_idx) = node_map.get(&target) {
                    if !collected.contains(&target) {
                        pending.push(target_idx);
                    }
                } else {
                    collected.insert(target);
                }
            }
        };

        if let Some(&idx) = node_map.get(root) {
            pending.push(idx);
        } else if collected.insert(root.clone()) {
            enqueue_implicit(root, None, &mut pending, &mut collected);
        }

        for idx in graph.node_indices() {
            if is_embedded_builtin(&graph[idx]) {
                pending.push(idx);
            }
        }

        while let Some(idx) = pending.pop() {
            let url = &graph[idx];
            if collected.insert(url.clone()) {
                enqueue_implicit(url, Some(idx), &mut pending, &mut collected);
                pending.extend(
                    graph
                        .edges(idx)
                        .filter(|&edge| allow_edge(graph, root_workspace, members, edge))
                        .map(|edge| edge.target()),
                );
            }
        }
        collected
    }

    /// The ingots whose unsafe code `root` may use: `root` itself, embedded
    /// `core` and `std`, any unique workspace `core` or `std` member resolved
    /// for a member of `root`'s workspace, and every dependency reached from a
    /// trusted ingot either with `allow_unsafe = true` or as a member of
    /// `root`'s own workspace. An unrelated sibling's `allow_unsafe = true`
    /// grants nothing to `root`, and an untrusted ingot's `allow_unsafe` grants
    /// nothing.
    pub fn trusted_ingots_for(&self, db: &dyn InputDb, root: &Url) -> HashSet<Url> {
        self.collect_ingots_for(db, root, false, |graph, root_workspace, members, edge| {
            edge.weight().1.allow_unsafe
                || root_workspace.is_some_and(|ws| members.get(&graph[edge.target()]) == Some(ws))
        })
    }

    /// Every ingot reachable from `root`, including embedded `core` and `std`,
    /// any workspace `core` or `std` member resolved implicitly or explicitly,
    /// and transitive dependencies following outgoing edges.
    pub fn reachable_ingots_for(&self, db: &dyn InputDb, root: &Url) -> HashSet<Url> {
        self.collect_ingots_for(db, root, true, |_, _, _, _| true)
    }

    pub fn force_dependency_arithmetic(
        &self,
        db: &mut dyn InputDb,
        url: &Url,
        arithmetic: ArithmeticMode,
    ) {
        let mut forced = self.forced_dependency_arithmetic(db).clone();
        forced.insert(url.clone(), arithmetic);
        self.set_forced_dependency_arithmetic(db).to(forced);
    }

    pub fn forced_dependency_arithmetic_for(
        &self,
        db: &dyn InputDb,
        url: &Url,
    ) -> Option<ArithmeticMode> {
        self.forced_dependency_arithmetic(db).get(url).copied()
    }

    pub fn add_dependency(
        &self,
        db: &mut dyn InputDb,
        source: &Url,
        target: &Url,
        alias: DependencyAlias,
        arguments: DependencyArguments,
    ) {
        let mut graph = self.graph(db).clone();
        let mut node_map = self.node_map(db).clone();
        let source_idx = Self::allocate_node(&mut graph, &mut node_map, source);
        let target_idx = Self::allocate_node(&mut graph, &mut node_map, target);

        // Avoid duplicate edges when re-resolving (e.g. workspace re-init after
        // a new member ingot appears). If an edge with the same alias already
        // exists, update its arguments in case they changed.
        let existing = graph
            .edges(source_idx)
            .find(|e| e.target() == target_idx && e.weight().0 == alias)
            .map(|e| e.id());
        if let Some(edge_id) = existing {
            if graph[edge_id].1 != arguments {
                graph[edge_id] = (alias, arguments);
            }
        } else {
            graph.add_edge(source_idx, target_idx, (alias, arguments));
        }

        self.set_graph(db).to(graph);
        self.set_node_map(db).to(node_map);
    }

    /// Reconciles outgoing dependency edges for every `(source, dependencies)`
    /// pair in `updates` in at most one graph/node-map mutation, avoiding any
    /// clone when every source already exists with identical outgoing edges.
    pub fn reconcile_outgoing_dependencies(
        &self,
        db: &mut dyn InputDb,
        updates: &[(Url, Vec<OutgoingDependencyEdge>)],
    ) {
        let mut dirty = Vec::new();
        {
            let graph = self.graph(db);
            let node_map = self.node_map(db);
            for (source, dependencies) in updates {
                let mut desired = Vec::new();
                for (target, alias, arguments) in dependencies {
                    if let Some(existing) = desired
                        .iter_mut()
                        .find(|(t, a, _)| t == target && a == alias)
                    {
                        existing.2 = arguments.clone();
                    } else {
                        desired.push((target.clone(), alias.clone(), arguments.clone()));
                    }
                }
                let unchanged = node_map.get(source).is_some_and(|&source_idx| {
                    let mut count = 0usize;
                    let all_match = graph.edges(source_idx).all(|edge| {
                        count += 1;
                        let target = &graph[edge.target()];
                        let (alias, args) = edge.weight();
                        desired
                            .iter()
                            .any(|(t, a, d_args)| t == target && a == alias && d_args == args)
                    });
                    all_match && count == desired.len()
                });
                if !unchanged {
                    dirty.push((source.clone(), desired));
                }
            }
        }
        if dirty.is_empty() {
            return;
        }

        let mut graph = self.graph(db).clone();
        let mut node_map = self.node_map(db).clone();
        for (source, desired) in dirty {
            let source_idx = Self::allocate_node(&mut graph, &mut node_map, &source);
            // Re-fetch a live EdgeIndex each iteration because petgraph swap-removes edges.
            while let Some(edge_id) = graph.edges(source_idx).next().map(|edge| edge.id()) {
                graph.remove_edge(edge_id);
            }
            for (target, alias, arguments) in desired {
                let target_idx = Self::allocate_node(&mut graph, &mut node_map, &target);
                graph.add_edge(source_idx, target_idx, (alias, arguments));
            }
        }

        self.set_graph(db).to(graph);
        self.set_node_map(db).to(node_map);
    }

    pub fn petgraph(&self, db: &dyn InputDb) -> DiGraph<Url, EdgeWeight> {
        self.graph(db).clone()
    }

    pub fn cyclic_subgraph(&self, db: &dyn InputDb) -> DiGraph<Url, EdgeWeight> {
        use petgraph::algo::tarjan_scc;

        let original_graph = self.graph(db);
        let graph_node_map = self.node_map(db);
        let members = self.workspace_root_by_member(db);
        let ws_members = self.workspace_members(db);

        let mut builtins_by_workspace: HashMap<&Url, WorkspaceBuiltinTargets> = HashMap::new();
        for ws_root in ws_members.keys() {
            let builtins = self.workspace_builtin_targets_for(db, ws_root);
            if !builtins.is_empty() {
                builtins_by_workspace.insert(ws_root, builtins);
            }
        }

        let augmented;
        let graph: &DiGraph<Url, EdgeWeight> = if builtins_by_workspace.is_empty() {
            original_graph
        } else {
            let mut tmp = original_graph.clone();
            for node_idx in original_graph.node_indices() {
                let url = &original_graph[node_idx];
                if self.is_workspace_root(db, url) {
                    continue;
                }
                let Some(node_ws) = members.get(url) else {
                    continue;
                };
                let Some(builtins) = builtins_by_workspace.get(node_ws) else {
                    continue;
                };
                let (has_explicit_core, has_explicit_std) =
                    explicit_builtin_overrides(original_graph, Some(node_idx));
                for (alias, target_url) in builtins
                    .implicit_targets_for(url, has_explicit_core, has_explicit_std)
                    .into_iter()
                    .flatten()
                {
                    if let Some(&target_idx) = graph_node_map.get(target_url)
                        && tmp.find_edge(node_idx, target_idx).is_none()
                    {
                        tmp.add_edge(
                            node_idx,
                            target_idx,
                            (SmolStr::new_inline(alias), DependencyArguments::default()),
                        );
                    }
                }
            }
            augmented = tmp;
            &augmented
        };

        let sccs = tarjan_scc(graph);

        let mut cyclic_nodes = HashSet::new();
        for scc in sccs {
            if scc.len() > 1 {
                for node_idx in scc {
                    cyclic_nodes.insert(node_idx);
                }
            }
        }

        if cyclic_nodes.is_empty() {
            return DiGraph::new();
        }

        let mut nodes_to_include = cyclic_nodes.clone();
        let mut visited = HashSet::new();
        let mut queue: Vec<NodeIndex> = cyclic_nodes.iter().copied().collect();

        while let Some(current) = queue.pop() {
            if !visited.insert(current) {
                continue;
            }
            nodes_to_include.insert(current);

            for pred in graph.node_indices() {
                if graph.find_edge(pred, current).is_some() && !visited.contains(&pred) {
                    queue.push(pred);
                }
            }
        }

        let mut subgraph = DiGraph::new();
        let mut subgraph_nodes = HashMap::new();

        for &node_idx in &nodes_to_include {
            let url = &graph[node_idx];
            let new_idx = subgraph.add_node(url.clone());
            subgraph_nodes.insert(node_idx, new_idx);
        }

        for edge in graph.edge_references() {
            if let (Some(&from_new), Some(&to_new)) = (
                subgraph_nodes.get(&edge.source()),
                subgraph_nodes.get(&edge.target()),
            ) {
                subgraph.add_edge(from_new, to_new, edge.weight().clone());
            }
        }

        subgraph
    }

    pub fn dependency_urls(&self, db: &dyn InputDb, url: &Url) -> Vec<Url> {
        let node_map = self.node_map(db);
        let graph = self.graph(db);

        if let Some(&root) = node_map.get(url) {
            let mut dfs = Dfs::new(&graph, root);
            let mut visited = Vec::new();
            while let Some(node) = dfs.next(&graph) {
                if node != root {
                    visited.push(graph[node].clone());
                }
            }
            visited
        } else {
            Vec::new()
        }
    }

    pub fn direct_dependencies(&self, db: &dyn InputDb, url: &Url) -> Vec<(DependencyAlias, Url)> {
        let node_map = self.node_map(db);
        let graph = self.graph(db);

        let Some(&root) = node_map.get(url) else {
            return Vec::new();
        };

        graph
            .edges(root)
            .map(|edge| {
                let (alias, _arguments) = edge.weight();
                (alias.clone(), graph[edge.target()].clone())
            })
            .collect()
    }

    pub fn register_remote_checkout(
        &self,
        db: &mut dyn InputDb,
        local_url: Url,
        remote: RemoteFiles,
    ) {
        let mut git_map = self.git_locations(db).clone();
        git_map.insert(local_url.clone(), remote.clone());
        self.set_git_locations(db).to(git_map);

        let mut reverse = self.reverse_git_map(db).clone();
        reverse.insert(remote, local_url);
        self.set_reverse_git_map(db).to(reverse);
    }

    pub fn remote_git_for_local(&self, db: &dyn InputDb, local_url: &Url) -> Option<RemoteFiles> {
        self.git_locations(db).get(local_url).cloned()
    }

    pub fn local_for_remote_git(&self, db: &dyn InputDb, remote: &RemoteFiles) -> Option<Url> {
        self.reverse_git_map(db).get(remote).cloned()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::define_input_db;

    define_input_db!(TestDatabase);

    #[test]
    fn finds_ingot_by_metadata() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);

        let url = Url::parse("file:///workspace/ingot/").unwrap();
        let version = Version::parse("0.1.0").unwrap();
        graph.register_ingot_metadata(&mut db, &url, "foo".into(), version.clone());

        let found = graph.ingot_by_name_version(&db, &"foo".into(), &version);
        assert_eq!(found, Some(url));
    }

    #[test]
    fn trust_flows_only_from_trusted_ingots() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let url = |name: &str| Url::parse(&format!("file:///workspace/{name}/")).unwrap();
        let depend = |db: &mut TestDatabase, from: &str, to: &str, allow_unsafe: bool| {
            let arguments = DependencyArguments {
                allow_unsafe,
                ..Default::default()
            };
            graph.add_dependency(db, &url(from), &url(to), to.into(), arguments);
        };
        // root trusts a, which vouches for b; root does not trust c, whose
        // vouching for d therefore grants nothing.
        depend(&mut db, "root", "a", true);
        depend(&mut db, "a", "b", true);
        depend(&mut db, "root", "c", false);
        depend(&mut db, "c", "d", true);

        let trusted = graph.trusted_ingots_for(&db, &url("root"));
        for name in ["root", "a", "b"] {
            assert!(trusted.contains(&url(name)), "{name} should be trusted");
        }
        for name in ["c", "d"] {
            assert!(
                !trusted.contains(&url(name)),
                "{name} should not be trusted"
            );
        }
        assert!(graph.is_trust_root(&db, &url("root")));
        assert!(!graph.is_trust_root(&db, &url("a")));
        assert_eq!(graph.dependents(&db, &url("d")), vec![(url("c"), true)]);
    }

    #[test]
    fn sibling_allow_unsafe_does_not_leak_to_other_workspace_members() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws = Url::parse("file:///ws/").unwrap();
        let app = ws.join("app/").unwrap();
        let sib = ws.join("sib/").unwrap();
        let local_lib = ws.join("local_lib/").unwrap();
        let ext = Url::parse("file:///ext/u/").unwrap();

        for member in [&app, &sib, &local_lib] {
            graph.register_workspace_member_root(&mut db, &ws, member);
        }
        graph.register_root_ingot(&mut db, &ws);

        graph.add_dependency(
            &mut db,
            &app,
            &ext,
            "u".into(),
            DependencyArguments::default(),
        );
        graph.add_dependency(
            &mut db,
            &app,
            &local_lib,
            "local_lib".into(),
            DependencyArguments::default(),
        );
        graph.add_dependency(
            &mut db,
            &sib,
            &ext,
            "u".into(),
            DependencyArguments {
                allow_unsafe: true,
                ..Default::default()
            },
        );

        let app_trusted = graph.trusted_ingots_for(&db, &app);
        assert!(app_trusted.contains(&app));
        assert!(app_trusted.contains(&local_lib));
        assert!(!app_trusted.contains(&ext));

        let sib_trusted = graph.trusted_ingots_for(&db, &sib);
        assert!(sib_trusted.contains(&sib));
        assert!(sib_trusted.contains(&ext));
    }

    #[test]
    fn a_workspace_std_grants_nothing_to_the_workspace_core() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws = Url::parse("file:///ws/").unwrap();
        let ext = Url::parse("file:///ext/u/").unwrap();
        let member = |name: &str| WorkspaceMemberRecord {
            name: name.into(),
            version: None,
            path: camino::Utf8PathBuf::from(name),
            url: ws.join(&format!("{name}/")).unwrap(),
        };
        let (core, std, app) = (member("core"), member("std"), member("app"));
        for record in [&core, &std, &app] {
            graph.register_workspace_member(&mut db, &ws, record.clone());
        }
        graph.register_root_ingot(&mut db, &ws);
        // `std` vouches for `u`; `core` and `app` use it without a grant.
        graph.add_dependency(
            &mut db,
            &std.url,
            &ext,
            "u".into(),
            DependencyArguments {
                allow_unsafe: true,
                ..Default::default()
            },
        );
        for user in [&core, &app] {
            graph.add_dependency(
                &mut db,
                &user.url,
                &ext,
                "u".into(),
                DependencyArguments::default(),
            );
        }

        // `core` has no `std`, so `std`'s grant is none for it, as when `core`
        // is checked on its own.
        let core_trusted = graph.trusted_ingots_for(&db, &core.url);
        assert!(core_trusted.contains(&core.url));
        assert!(!core_trusted.contains(&ext));
        // Every other member has `std`, and its grant stands.
        let app_trusted = graph.trusted_ingots_for(&db, &app.url);
        assert!(app_trusted.contains(&std.url) && app_trusted.contains(&ext));
        let std_trusted = graph.trusted_ingots_for(&db, &std.url);
        assert!(std_trusted.contains(&core.url) && std_trusted.contains(&ext));
    }

    #[test]
    fn explicit_std_override_does_not_inherit_workspace_std_grants() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws = Url::parse("file:///ws/").unwrap();
        let ext = Url::parse("file:///ext/u/").unwrap();
        let custom_std = Url::parse("file:///ext/custom_std/").unwrap();
        let member = |name: &str| WorkspaceMemberRecord {
            name: name.into(),
            version: None,
            path: camino::Utf8PathBuf::from(name),
            url: ws.join(&format!("{name}/")).unwrap(),
        };
        let (std, app, other) = (member("std"), member("app"), member("other"));
        for record in [&std, &app, &other] {
            graph.register_workspace_member(&mut db, &ws, record.clone());
        }
        graph.register_root_ingot(&mut db, &ws);
        graph.add_dependency(
            &mut db,
            &std.url,
            &ext,
            "u".into(),
            DependencyArguments {
                allow_unsafe: true,
                ..Default::default()
            },
        );
        graph.add_dependency(
            &mut db,
            &app.url,
            &custom_std,
            "std".into(),
            DependencyArguments::default(),
        );
        for user in [&app, &other] {
            graph.add_dependency(
                &mut db,
                &user.url,
                &ext,
                "u".into(),
                DependencyArguments::default(),
            );
        }

        let app_trusted = graph.trusted_ingots_for(&db, &app.url);
        assert!(!app_trusted.contains(&std.url));
        assert!(!app_trusted.contains(&ext));

        let other_trusted = graph.trusted_ingots_for(&db, &other.url);
        assert!(other_trusted.contains(&std.url));
        assert!(other_trusted.contains(&ext));
    }

    #[test]
    fn reachable_ingots_includes_dependency_workspace_implicit_builtins_without_trusting_them() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws_a = Url::parse("file:///ws_a/").unwrap();
        let dep_ws = Url::parse("file:///dep_ws/").unwrap();
        let ext_u = Url::parse("file:///ext/u/").unwrap();
        let member = |ws: &Url, name: &str| WorkspaceMemberRecord {
            name: name.into(),
            version: None,
            path: camino::Utf8PathBuf::from(name),
            url: ws.join(&format!("{name}/")).unwrap(),
        };
        let app = member(&ws_a, "app");
        let dep_lib = member(&dep_ws, "dep_lib");
        let dep_std = member(&dep_ws, "std");

        graph.register_workspace_member(&mut db, &ws_a, app.clone());
        graph.register_root_ingot(&mut db, &ws_a);
        graph.register_workspace_member(&mut db, &dep_ws, dep_lib.clone());
        graph.register_workspace_member(&mut db, &dep_ws, dep_std.clone());

        graph.add_dependency(
            &mut db,
            &app.url,
            &dep_lib.url,
            "dep_lib".into(),
            DependencyArguments {
                allow_unsafe: true,
                ..Default::default()
            },
        );
        graph.add_dependency(
            &mut db,
            &dep_std.url,
            &ext_u,
            "u".into(),
            DependencyArguments {
                allow_unsafe: true,
                ..Default::default()
            },
        );

        // Even when `dep_ws` is not a checked workspace root, `reachable_ingots_for`
        // and `implicit_builtin_dependents` resolve `dep_lib`'s implicit `std`
        // identically to a warm database, while `trusted_ingots_for` never trusts
        // foreign workspace implicit builtins.
        let reachable = graph.reachable_ingots_for(&db, &app.url);
        assert!(reachable.contains(&dep_lib.url));
        assert!(reachable.contains(&dep_std.url));
        assert!(reachable.contains(&ext_u));

        let trusted = graph.trusted_ingots_for(&db, &app.url);
        assert!(trusted.contains(&dep_lib.url));
        assert!(!trusted.contains(&dep_std.url));
        assert!(!trusted.contains(&ext_u));

        assert_eq!(
            graph.implicit_builtin_dependents(&db, &dep_std.url),
            vec![dep_lib.url.clone()]
        );
        assert!(
            !graph.is_trust_root(&db, &dep_std.url),
            "dependency workspace implicit builtin must not be promoted to a trust root"
        );
        assert!(
            !graph.is_trust_root(&db, &dep_lib.url),
            "dependency workspace member must not be promoted to a trust root"
        );

        // Marking `dep_ws` as a checked root preserves identical reachability
        // and keeps foreign implicit builtins untrusted for `app`.
        graph.register_root_ingot(&mut db, &dep_ws);

        assert_eq!(graph.reachable_ingots_for(&db, &app.url), reachable);
        assert_eq!(graph.trusted_ingots_for(&db, &app.url), trusted);
        assert_eq!(
            graph.implicit_builtin_dependents(&db, &dep_std.url),
            vec![dep_lib.url]
        );
    }

    #[test]
    fn cyclic_subgraph_includes_cycles_reachable_through_implicit_workspace_builtins() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws = Url::parse("file:///ws/").unwrap();
        let cyc_a = Url::parse("file:///ext/cyc_a/").unwrap();
        let cyc_b = Url::parse("file:///ext/cyc_b/").unwrap();
        let custom_std = Url::parse("file:///ext/custom_std/").unwrap();
        let member = |name: &str| WorkspaceMemberRecord {
            name: name.into(),
            version: None,
            path: camino::Utf8PathBuf::from(name),
            url: ws.join(&format!("{name}/")).unwrap(),
        };
        let core = member("core");
        let std = member("std");
        let app = member("app");
        let override_app = member("override_app");
        for record in [&core, &std, &app, &override_app] {
            graph.register_workspace_member(&mut db, &ws, record.clone());
        }
        graph.register_root_ingot(&mut db, &ws);
        graph.ensure_node(&mut db, &core.url);
        graph.ensure_node(&mut db, &app.url);
        graph.add_dependency(
            &mut db,
            &override_app.url,
            &custom_std,
            "std".into(),
            DependencyArguments::default(),
        );
        graph.add_dependency(
            &mut db,
            &std.url,
            &cyc_a,
            "cyc_a".into(),
            DependencyArguments::default(),
        );
        graph.add_dependency(
            &mut db,
            &cyc_a,
            &cyc_b,
            "cyc_b".into(),
            DependencyArguments::default(),
        );
        graph.add_dependency(
            &mut db,
            &cyc_b,
            &cyc_a,
            "cyc_a".into(),
            DependencyArguments::default(),
        );

        let cyclic = graph.cyclic_subgraph(&db);
        let cyclic_urls: HashSet<Url> = cyclic
            .node_indices()
            .map(|idx| cyclic[idx].clone())
            .collect();
        assert!(cyclic_urls.contains(&app.url));
        assert!(cyclic_urls.contains(&std.url));
        assert!(cyclic_urls.contains(&cyc_a));
        assert!(cyclic_urls.contains(&cyc_b));
        assert!(!cyclic_urls.contains(&core.url));
        assert!(!cyclic_urls.contains(&override_app.url));
    }

    #[test]
    fn workspace_root_index_tracks_member_registrations_and_removals() {
        let mut db = TestDatabase::default();
        let graph = DependencyGraph::default(&db);
        let ws_a = Url::parse("file:///ws_a/").unwrap();
        let ws_b = Url::parse("file:///ws_b/").unwrap();
        let m1 = ws_a.join("m1/").unwrap();
        let m2 = ws_a.join("m2/").unwrap();

        assert!(!graph.is_workspace_root(&db, &ws_a));
        graph.register_workspace_member_root(&mut db, &ws_a, &m1);
        graph.register_workspace_member_root(&mut db, &ws_a, &m2);
        assert!(graph.is_workspace_root(&db, &ws_a));

        // Reassigning `m1` to `ws_b` keeps `ws_a` active via `m2` and activates `ws_b`.
        graph.register_workspace_member_root(&mut db, &ws_b, &m1);
        assert!(graph.is_workspace_root(&db, &ws_a));
        assert!(graph.is_workspace_root(&db, &ws_b));

        // Removing `m2` drops `ws_a` from the root index.
        graph.unregister_workspace_member_root(&mut db, &m2);
        assert!(!graph.is_workspace_root(&db, &ws_a));
        assert!(graph.is_workspace_root(&db, &ws_b));

        graph.reconcile_workspace_member_roots(&mut db, &ws_b, &HashSet::new());
        assert!(!graph.is_workspace_root(&db, &ws_b));
    }
}
