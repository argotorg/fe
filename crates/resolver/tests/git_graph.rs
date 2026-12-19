#![cfg(not(target_arch = "wasm32"))]

use std::{
    collections::{HashSet, VecDeque},
    fs,
};

use camino::Utf8PathBuf;
use fe_resolver::{
    ResolutionHandler,
    git::{GitDescription, GitResolutionError, GitResolver, GitResource},
    graph::{
        AsyncGraphResolverImpl, DiGraph, GraphResolutionHandler, GraphResolver, GraphResolverImpl,
        UnresolvedNode,
    },
};
use test_utils::git::{commit_all, git};
use url::Url;

fn write_deps(repo: &camino::Utf8Path, deps: &[GitDescription]) {
    let mut toml = String::from("deps = [\n");
    for dep in deps {
        toml.push_str("  { source = \"");
        toml.push_str(dep.source.as_str());
        toml.push_str("\", rev = \"");
        toml.push_str(&dep.rev);
        toml.push('"');
        if let Some(path) = &dep.path {
            toml.push_str(&format!(", path = \"{path}\""));
        }
        toml.push_str(" },\n");
    }
    toml.push_str("]\n");
    fs::write(repo.join("deps.toml").as_std_path(), toml).expect("write deps.toml");
}

#[derive(Default)]
struct GitGraphHandler {
    errors: VecDeque<(GitDescription, GitResolutionError)>,
}

impl ResolutionHandler<GitResolver> for GitGraphHandler {
    type Item = Vec<UnresolvedNode<usize, GitDescription, ()>>;

    fn on_resolution_error(&mut self, description: &GitDescription, error: GitResolutionError) {
        self.errors.push_back((description.clone(), error));
    }

    fn handle_resolution(
        &mut self,
        _description: &GitDescription,
        resource: GitResource,
    ) -> Self::Item {
        let deps_path = resource.checkout_path.join("deps.toml");
        if !deps_path.is_file() {
            return Vec::new();
        }

        let content = fs::read_to_string(deps_path.as_std_path()).expect("read deps.toml");
        let parsed: toml::Value = content.parse().expect("parse deps.toml");
        let Some(array) = parsed.get("deps").and_then(|v| v.as_array()) else {
            return Vec::new();
        };

        array
            .iter()
            .map(|item| {
                let table = item.as_table().expect("dep table");
                let source = table
                    .get("source")
                    .and_then(|v| v.as_str())
                    .expect("dep source");
                let rev = table.get("rev").and_then(|v| v.as_str()).expect("dep rev");
                let source = Url::parse(source).expect("dep url");
                let mut description = GitDescription::new(source, rev.to_owned());
                description.path = table
                    .get("path")
                    .and_then(|v| v.as_str())
                    .map(Utf8PathBuf::from);
                UnresolvedNode {
                    priority: 0,
                    description,
                    edge: (),
                }
            })
            .collect()
    }
}

impl GraphResolutionHandler<GitDescription, DiGraph<GitDescription, ()>> for GitGraphHandler {
    type Item = DiGraph<GitDescription, ()>;

    fn handle_graph_resolution(
        &mut self,
        _source: &GitDescription,
        graph: DiGraph<GitDescription, ()>,
    ) -> Self::Item {
        graph
    }
}

fn node_set(graph: &DiGraph<GitDescription, ()>) -> HashSet<GitDescription> {
    graph.node_indices().map(|idx| graph[idx].clone()).collect()
}

fn edge_set(graph: &DiGraph<GitDescription, ()>) -> HashSet<(GitDescription, GitDescription)> {
    graph
        .edge_indices()
        .map(|idx| graph.edge_endpoints(idx).expect("edge endpoints"))
        .map(|(a, b)| (graph[a].clone(), graph[b].clone()))
        .collect()
}

#[test]
fn async_git_graph_resolution_matches_sync() {
    let temp = tempfile::tempdir().expect("tempdir");
    let root = Utf8PathBuf::from_path_buf(temp.path().to_path_buf()).unwrap();

    let remote_root = root.join("remotes");
    fs::create_dir_all(remote_root.as_std_path()).expect("create remotes dir");

    let repo_b = remote_root.join("b");
    let repo_c = remote_root.join("c");
    let repo_a = remote_root.join("a");

    for repo in [&repo_a, &repo_b, &repo_c] {
        fs::create_dir_all(repo.as_std_path()).expect("create repo dir");
        git(repo, &["init"]);
    }

    fs::write(repo_b.join("b.txt").as_std_path(), "b\n").unwrap();
    for dir in ["left", "right"] {
        fs::create_dir_all(repo_b.join(dir)).unwrap();
        fs::write(repo_b.join(dir).join("file.txt"), dir).unwrap();
    }
    write_deps(repo_b.as_path(), &[]);
    let rev_b = commit_all(repo_b.as_path(), "b");
    let url_b = Url::from_directory_path(repo_b.as_std_path()).unwrap();

    fs::write(repo_c.join("c.txt").as_std_path(), "c\n").unwrap();
    write_deps(repo_c.as_path(), &[]);
    let rev_c = commit_all(repo_c.as_path(), "c");
    let url_c = Url::from_directory_path(repo_c.as_std_path()).unwrap();

    let dep_b = GitDescription::new(url_b, rev_b);
    let dep_c = GitDescription::new(url_c, rev_c);
    let mut left = dep_b.clone();
    left.path = Some("left".into());
    let mut right = dep_b.clone();
    right.path = Some("right".into());
    // These distinct graph nodes share one cache directory. Concurrent sparse
    // and full requests must preserve the union of their required files.
    write_deps(
        repo_a.as_path(),
        &[left, right, dep_b.clone(), dep_c.clone()],
    );
    fs::write(repo_a.join("a.txt").as_std_path(), "a\n").unwrap();
    let rev_a = commit_all(repo_a.as_path(), "a");
    let url_a = Url::from_directory_path(repo_a.as_std_path()).unwrap();
    let root_desc = GitDescription::new(url_a, rev_a);

    let checkout_root = root.join("sync-cache");

    let mut sync = GraphResolverImpl::new(GitResolver::new(checkout_root.clone()));
    let mut sync_handler = GitGraphHandler::default();
    let sync_graph = sync
        .graph_resolve(&mut sync_handler, &root_desc)
        .expect("sync graph resolve");
    assert!(
        sync_handler.errors.is_empty(),
        "sync resolve errors: {:?}",
        sync_handler.errors
    );

    let checkout_root_for_workers = root.join("async-cache");
    let shared_checkout = GitResolver::new(checkout_root_for_workers.clone()).checkout_path(&dep_b);
    let mut async_resolver =
        AsyncGraphResolverImpl::new(move || GitResolver::new(checkout_root_for_workers.clone()))
            .with_max_concurrency(4);
    for _ in 0..2 {
        let mut async_handler = GitGraphHandler::default();
        let async_graph = async_resolver
            .graph_resolve(&mut async_handler, &root_desc)
            .expect("async graph resolve");
        assert!(
            async_handler.errors.is_empty(),
            "async resolve errors: {:?}",
            async_handler.errors
        );

        assert_eq!(node_set(&async_graph), node_set(&sync_graph));
        assert_eq!(edge_set(&async_graph), edge_set(&sync_graph));
        for path in ["left/file.txt", "right/file.txt", "b.txt"] {
            assert!(shared_checkout.join(path).is_file(), "missing {path}");
        }
    }
}
