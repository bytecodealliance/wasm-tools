//! Regression test for reproducible `SourceMap::push_dir` / `Resolve::push_dir`.
//!
//! `read_dir` yields entries in an unspecified, filesystem-dependent order.
//! If that order leaks into the resulting source map then bindings generated
//! from a multi-file WIT directory are not reproducible across machines or
//! filesystems (see issue #2840). These tests pin the order to ascending
//! file-name order regardless of the order files were created in.

use std::fs;

use wit_parser::Resolve;

fn write_wit(dir: &std::path::Path, name: &str, iface: &str) {
    fs::write(
        dir.join(name),
        format!("package t:p;\ninterface {iface} {{}}\n"),
    )
    .unwrap();
}

fn file_names(paths: impl Iterator<Item = impl AsRef<std::path::Path>>) -> Vec<String> {
    paths
        .map(|p| {
            p.as_ref()
                .file_name()
                .unwrap()
                .to_owned()
                .into_string()
                .unwrap()
        })
        .collect()
}

#[test]
fn source_map_push_dir_is_sorted_by_file_name() {
    // Create the same two files in opposite creation orders in two directories.
    // The resulting source maps must list the files in the same (sorted) order.
    let base = std::env::temp_dir().join("wit-push-dir-repro-2840");
    let _ = fs::remove_dir_all(&base);

    let mut observed = Vec::new();
    for (dir, order) in [
        ("a", ["b.wit", "a.wit"]),
        ("b", ["a.wit", "b.wit"]),
    ] {
        let path = base.join(dir);
        fs::create_dir_all(&path).unwrap();
        for (i, f) in order.iter().enumerate() {
            write_wit(&path, f, &["x", "y"][i]);
        }

        let mut map = wit_parser::SourceMap::default();
        map.push_dir(&path).unwrap();
        observed.push(file_names(map.source_names()));
    }

    let _ = fs::remove_dir_all(&base);

    assert_eq!(
        observed[0], observed[1],
        "source map order depends on filesystem creation order: {observed:?}"
    );
    assert_eq!(
        observed[0],
        vec!["a.wit".to_string(), "b.wit".to_string()],
        "expected ascending file-name order, got {:?}",
        observed[0]
    );
}

#[test]
fn resolve_push_dir_paths_are_sorted_by_file_name() {
    let base = std::env::temp_dir().join("wit-resolve-push-dir-2840");
    let _ = fs::remove_dir_all(&base);
    let path = base.join("pkg");
    fs::create_dir_all(&path).unwrap();
    // Create out of order on purpose.
    write_wit(&path, "c.wit", "c");
    write_wit(&path, "a.wit", "a");
    write_wit(&path, "b.wit", "b");

    let (_id, sources) = Resolve::default().push_dir(&path).unwrap();
    let names = file_names(sources.paths());

    let _ = fs::remove_dir_all(&base);

    assert_eq!(
        names,
        vec!["a.wit".to_string(), "b.wit".to_string(), "c.wit".to_string()],
        "expected Resolve::push_dir paths sorted by file name, got {names:?}"
    );
}