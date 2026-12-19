use wit_encoder::{NestedPackage, packages_from_parsed};

fn print(wit: &str) -> String {
    let mut resolve = wit_parser::Resolve::new();
    resolve.push_str("test.wit", wit).unwrap();
    let mut out = String::new();
    for package in packages_from_parsed(&resolve) {
        out.push_str(&package.to_string());
    }
    out
}

fn assert_round_trips(wit: &str) -> String {
    let printed = print(wit);
    let mut resolve = wit_parser::Resolve::new();
    resolve
        .push_str("printed.wit", &printed)
        .unwrap_or_else(|e| panic!("failed to re-parse:\n{printed}\n{e:?}"));
    let reprinted = {
        let mut out = String::new();
        for package in packages_from_parsed(&resolve) {
            out.push_str(&package.to_string());
        }
        out
    };
    assert_eq!(printed, reprinted);
    printed
}

#[test]
fn package_types_used_from_interface_and_world() {
    let printed = assert_round_trips(
        "package a:b;
record point { x: u32 }
type pair = tuple<point, point>;
interface api { f: func(p: point) -> pair; }
world w { import g: func() -> point; }
",
    );
    assert!(printed.contains("record point"), "{printed}");
    assert!(printed.contains("type pair"), "{printed}");
}

#[test]
fn renamed_use_of_package_type() {
    let printed = assert_round_trips(
        "package a:b;
record point { x: u32 }
type pt = point;
interface api { type pt2 = pt; f: func(p: pt2); }
world w { type wpt = point; import g: func() -> wpt; }
",
    );
    assert!(printed.contains("type pt = point;"), "{printed}");
    assert!(printed.contains("type wpt = point;"), "{printed}");
}

#[test]
fn cross_package_nested() {
    let wit = "package c:d;
use a:b/point;
use a:b/point as other;
record line { a: point, b: other }
interface api { f: func(l: line, p: point); }
world w { import g: func() -> other; }

package a:b {
  record point { x: u32 }
}
";
    let mut resolve = wit_parser::Resolve::new();
    resolve.push_str("test.wit", wit).unwrap();
    let packages = packages_from_parsed(&resolve);
    let mut out = String::new();
    // The main package uses the `package x;` form and the rest are nested.
    let main = packages
        .iter()
        .position(|p| p.name().to_string() == "c:d")
        .unwrap();
    out.push_str(&packages[main].to_string());
    for (i, package) in packages.iter().enumerate() {
        if i == main {
            continue;
        }
        let mut nested = NestedPackage::new(package.name().clone());
        nested.items_mut().extend(package.items().iter().cloned());
        out.push_str(&nested.to_string());
    }
    println!("{out}");
    assert!(out.contains("use a:b/point;"), "{out}");
    assert!(out.contains("use a:b/point as other;"), "{out}");
    let mut reparsed = wit_parser::Resolve::new();
    reparsed
        .push_str("printed.wit", &out)
        .unwrap_or_else(|e| panic!("failed to re-parse:\n{out}\n{e:?}"));
}
