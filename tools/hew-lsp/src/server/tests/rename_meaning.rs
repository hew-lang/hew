//! A rename changes every use of a declaration and nothing else, or refuses.

use super::*;

const SHAPES: &str = "\
pub const LIMIT: i64 = 10;
pub type Point { x: i64; y: i64; }
impl Point { pub fn total(self) -> i64 { self.x + self.y } }
pub actor Counter {
    var count: i64 = 0;
    receive fn bump(by: i64) -> i64 { count = count + by; count }
}
pub fn scaled(value: i64, factor: i64) -> i64 { value * factor }
";

const MAIN: &str = "\
import app.shapes;
fn main() {
    let p = shapes.Point { x: 1, y: 2 };
    println(f\"{p.total()} {shapes.LIMIT}\");
    let c = spawn shapes.Counter;
    let n = match c.bump(3) { .Ok(v) => v, .Err(_) => -1 };
    println(f\"{n} {shapes.scaled(value: 2, factor: 3)}\");
}
";

struct Workspace {
    root: PathBuf,
    service: tower_lsp_server::LspService<HewLanguageServer>,
}

impl Workspace {
    fn new(files: &[(&str, &str)]) -> Self {
        let manifest = "[package]\nname = \"app\"\nversion = \"0.1.0\"\nedition = \"2026\"\n";
        let mut all = vec![("hew.toml", manifest)];
        all.extend(files);
        let root = make_temp_workspace_dir(&all);
        let (service, _socket) = tower_lsp_server::LspService::new(|client| {
            HewLanguageServer::new_with_options(client, Vec::new())
        });
        *service.inner().workspace_roots.write().unwrap() = vec![root.clone()];
        Self { root, service }
    }

    fn text(&self, file: &str) -> String {
        std::fs::read_to_string(self.root.join(file)).unwrap()
    }

    /// Rename what `at` starts with in `file`, and give each changed file as
    /// the edits leave it.
    async fn rename(
        &self,
        file: &str,
        at: &str,
        new_name: &str,
    ) -> std::result::Result<Vec<(String, String)>, String> {
        let text = self.text(file);
        let uri = Url::from_checked_file_path(self.root.join(file)).unwrap();
        let server = self.service.inner();
        server
            .did_open(DidOpenTextDocumentParams {
                text_document: tower_lsp_server::ls_types::TextDocumentItem {
                    uri: uri.clone(),
                    language_id: "hew".into(),
                    version: 1,
                    text: text.clone(),
                },
            })
            .await;
        let offset = text.find(at).expect("rename position");
        let lines = compute_line_offsets(&text);
        let edit = server
            .rename(RenameParams {
                text_document_position: TextDocumentPositionParams {
                    text_document: TextDocumentIdentifier { uri },
                    position: offset_range_to_lsp(&text, &lines, offset, offset).start,
                },
                new_name: new_name.into(),
                work_done_progress_params: WorkDoneProgressParams::default(),
            })
            .await
            .map_err(|error| error.message.to_string())?
            .expect("a rename without edits");
        let mut changed: Vec<_> = edit
            .changes
            .unwrap()
            .into_iter()
            .map(|(uri, mut edits)| {
                let path = uri.to_checked_file_path().unwrap().into_owned();
                let mut text = std::fs::read_to_string(&path).unwrap();
                let lines = compute_line_offsets(&text);
                edits.sort_by_key(|edit| std::cmp::Reverse(edit.range.start));
                for edit in edits {
                    let start = position_to_offset(&text, &lines, edit.range.start);
                    let end = position_to_offset(&text, &lines, edit.range.end);
                    text.replace_range(start..end, &edit.new_text);
                }
                (
                    path.file_name().unwrap().to_string_lossy().into_owned(),
                    text,
                )
            })
            .collect();
        changed.sort();
        Ok(changed)
    }

    async fn refusal(&self, file: &str, at: &str, new_name: &str) -> String {
        self.rename(file, at, new_name)
            .await
            .expect_err("this rename must be refused")
    }
}

/// The source of a one-file rename that must succeed.
async fn renamed(source: &str, at: &str, new_name: &str) -> String {
    let workspace = Workspace::new(&[("main.hew", source)]);
    let mut changed = workspace.rename("main.hew", at, new_name).await.unwrap();
    assert_eq!(changed.len(), 1);
    changed.remove(0).1
}

#[tokio::test(flavor = "multi_thread")]
async fn a_rename_reaches_the_uses_in_other_files() {
    let workspace = Workspace::new(&[("shapes.hew", SHAPES), ("main.hew", MAIN)]);
    let expected = |old: &str, new: &str| {
        [("main.hew", MAIN), ("shapes.hew", SHAPES)]
            .map(|(file, text)| (file.to_string(), text.replace(old, new)))
            .to_vec()
    };
    for (at, old, new) in [
        ("Point", "Point", "Spot"),
        ("total", "total", "sum"),
        ("bump", "bump", "add"),
        ("LIMIT", "LIMIT", "MOST"),
        ("factor", "factor", "times"),
    ] {
        assert_eq!(
            workspace.rename("shapes.hew", at, new).await.unwrap(),
            expected(old, new),
            "{at}"
        );
    }
    // The same rename can start from a use.
    for (at, old, new) in [
        ("Counter", "Counter", "Tally"),
        ("total", "total", "sum"),
        ("factor", "factor", "times"),
    ] {
        assert_eq!(
            workspace.rename("main.hew", at, new).await.unwrap(),
            expected(old, new),
            "{at}"
        );
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_rename_follows_imported_names_and_keeps_aliases() {
    let workspace = Workspace::new(&[
        ("shapes.hew", SHAPES),
        (
            "alias.hew",
            "import app.shapes.{Point as Spot, LIMIT};
\
             pub fn far(p: Spot) -> bool { p.total() > LIMIT }\n",
        ),
        (
            "named.hew",
            "import app.shapes.{Point};
\
             pub fn flip(p: Point) -> Point { let Point { x, y } = p; Point { x: y, y: x } }\n",
        ),
    ]);
    let changed: HashMap<_, _> = workspace
        .rename("shapes.hew", "Point", "Pair")
        .await
        .unwrap()
        .into_iter()
        .collect();
    assert_eq!(changed["shapes.hew"], SHAPES.replace("Point", "Pair"));
    assert_eq!(
        changed["alias.hew"],
        workspace.text("alias.hew").replace("Point as", "Pair as")
    );
    assert_eq!(
        changed["named.hew"],
        workspace.text("named.hew").replace("Point", "Pair")
    );
    let changed: HashMap<_, _> = workspace
        .rename("shapes.hew", "x: i64", "left")
        .await
        .unwrap()
        .into_iter()
        .collect();
    assert_eq!(
        changed["shapes.hew"],
        SHAPES
            .replace("x: i64", "left: i64")
            .replace("self.x", "self.left")
    );
    assert!(
        changed["named.hew"]
            .ends_with("{ let Point { left: x, y } = p; Point { left: y, y: x } }\n"),
        "{}",
        changed["named.hew"]
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_trait_method_is_renamed_with_its_implementations() {
    let workspace = Workspace::new(&[
        (
            "priced.hew",
            "pub trait Priced { fn total(self) -> i64; }\n\
             pub trait Counted { fn total(self) -> i64; }\n\
             pub fn twice<T: Priced>(t: T) -> i64 { t.total() * 2 }\n",
        ),
        (
            "line.hew",
            "import app.priced.{Priced, Counted};\n\
             pub type Line { n: i64; }\n\
             impl Priced for Line { fn total(self) -> i64 { self.n } }\n\
             pub type Bag { n: i64; }\n\
             impl Counted for Bag { fn total(self) -> i64 { self.n } }\n\
             pub fn bag(b: Bag) -> i64 { b.total() }\n",
        ),
        (
            "main.hew",
            "import app.priced;\nimport app.line;\n\
             fn main() { let l = line.Line { n: 1 }; println(l.total() + priced.twice(l)); }\n",
        ),
    ]);
    let wanted = [
        (
            "line.hew",
            workspace.text("line.hew").replacen("total", "price", 1),
        ),
        (
            "main.hew",
            workspace.text("main.hew").replace("total", "price"),
        ),
        (
            "priced.hew",
            workspace
                .text("priced.hew")
                .replacen("total", "price", 1)
                .replace("t.total", "t.price"),
        ),
    ]
    .map(|(file, text)| (file.to_string(), text));
    for (file, at) in [
        ("priced.hew", "total"),
        ("line.hew", "total"),
        ("main.hew", "total"),
        ("priced.hew", "total() * 2"),
    ] {
        assert_eq!(
            workspace.rename(file, at, "price").await.unwrap(),
            wanted,
            "{file}: {at}"
        );
    }
}

/// A test file sees its module without an import, and can still write one.
#[tokio::test(flavor = "multi_thread")]
async fn a_rename_reaches_the_test_file_of_a_module() {
    let workspace = Workspace::new(&[
        ("shapes.hew", SHAPES),
        (
            "shapes_test.hew",
            "import app.shapes.{Point};\n\n#[test]\nfn adds() {\n    \
             let p = Point { x: 1, y: 2 };\n    assert(scaled(p.total(), 2) == 6);\n}\n",
        ),
    ]);
    for (at, old, new) in [
        ("Point", "Point", "Spot"),
        ("scaled", "scaled", "grown"),
        ("total", "total", "sum"),
    ] {
        let expected = ["shapes.hew", "shapes_test.hew"]
            .map(|file| (file.to_string(), workspace.text(file).replace(old, new)));
        assert_eq!(
            workspace.rename("shapes.hew", at, new).await.unwrap(),
            expected,
            "{at}"
        );
    }
}

/// The files of a directory module are checked together.
#[tokio::test(flavor = "multi_thread")]
async fn a_declaration_in_a_directory_peer_is_renamed() {
    let workspace = Workspace::new(&[
        (
            "shop/shop.hew",
            "pub fn open() -> Till { Till { cash: 1 } }\n",
        ),
        (
            "shop/till.hew",
            "pub type Till { cash: i64; }\n\
             impl Till { pub fn count(self) -> i64 { self.cash } }\n",
        ),
        (
            "main.hew",
            "import app.shop;\nfn main() { println(shop.open().count()); }\n",
        ),
    ]);
    for (at, old, new, files) in [
        ("Till", "Till", "Drawer", 2),
        ("cash", "cash", "coins", 2),
        ("count", "count", "total", 2),
    ] {
        let changed = workspace.rename("shop/till.hew", at, new).await.unwrap();
        assert_eq!(changed.len(), files, "{changed:?}");
        for (file, text) in changed {
            let folder = if file == "main.hew" { "" } else { "shop/" };
            assert_eq!(
                text,
                workspace.text(&format!("{folder}{file}")).replace(old, new)
            );
        }
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_name_declared_outside_the_workspace_is_not_renamed() {
    let source = "\
import std.fmt.{Display};
type P { v: i64; }
impl Display for P { fn fmt(self) -> string { \"p\" } }
fn main() { let words: Vec<i64> = []; println(words.len()); println(P { v: 1 }); }
";
    let workspace = Workspace::new(&[("main.hew", source)]);
    for at in ["Display", "fmt(self)", "len()"] {
        workspace.refusal("main.hew", at, "Renamed").await;
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn an_actor_handler_is_renamed_at_its_calls() {
    let source = "\
actor Counter {
    var count: i64 = 0;
    receive fn bump(by: i64) -> i64 { count = count + by; count }
}
fn main() {
    let c = spawn Counter;
    let n = match c.bump(by: 3) { .Ok(v) => v, .Err(_) => -1 };
    println(f\"{n} {c.bump(1).is_ok()}\");
}
";
    assert_eq!(
        renamed(source, "bump", "add").await,
        source.replace("bump", "add")
    );
    assert_eq!(
        renamed(source, "by", "step").await,
        source.replace("by", "step")
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_field_and_its_binding_are_renamed_in_patterns() {
    let source = "\
type Point { x: i64; y: i64; }
fn sum(p: Point) -> i64 {
    let Point { x, y } = p;
    x + y
}
fn first(p: Point) -> i64 {
    match p { Point { x: a, .. } => a }
}
fn main() { let p = Point { x: 1, y: 2 }; println(f\"{sum(p)} {first(p)} {p.x}\"); }
";
    let field = renamed(source, "x: i64", "left").await;
    assert_eq!(
        field,
        source
            .replace("{ x: i64", "{ left: i64")
            .replace("{ x, y }", "{ left: x, y }")
            .replace("{ x: a", "{ left: a")
            .replace("{ x: 1", "{ left: 1")
            .replace("p.x", "p.left")
    );
    let binding = renamed(source, "x + y", "left").await;
    assert_eq!(
        binding,
        source
            .replace("{ x, y }", "{ x: left, y }")
            .replace("x + y", "left + y")
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_parameter_is_renamed_at_its_labels() {
    let source = "\
type Box { side: i64; }
impl Box { fn grown(self, by: i64) -> i64 { self.side + by } }
fn area(width: i64, height: i64) -> i64 { width * height }
fn main() {
    let width = 2;
    let b = Box { side: 1 };
    println(f\"{area(width: width, height: 3)} {b.grown(by: 2)}\");
}
";
    assert_eq!(
        renamed(source, "width", "across").await,
        source
            .replace("(width: i64", "(across: i64")
            .replace("{ width *", "{ across *")
            .replace("width: width", "across: width")
    );
    assert_eq!(
        renamed(source, "by", "extra").await,
        source.replace("by", "extra")
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_rename_that_captures_a_name_is_refused() {
    let source = "\
const BASE: i64 = 100;
fn helper(n: i64) -> i64 { n }
fn add(width: i64) -> i64 { width + BASE }
fn call(f: i64) -> i64 { helper(f) }
fn shown(count: i64) { println(f\"{count}\"); }
fn wrapped(total: i64) -> string { f\"{total} {BASE}\" }
fn main() { shown(add(1)); println(f\"{call(2)} {wrapped(3)}\"); }
";
    let workspace = Workspace::new(&[("main.hew", source)]);
    for (at, new_name, line) in [("width", "BASE", 3), ("total", "BASE", 6)] {
        let message = workspace.refusal("main.hew", at, new_name).await;
        let expected = format!("would change what `{new_name}` on line {line} means");
        assert!(message.contains(&expected), "{at}: {message}");
    }
    // The call would go through the parameter, which is a type error.
    let message = workspace.refusal("main.hew", "f: i64", "helper").await;
    assert!(message.contains("would introduce a conflict"), "{message}");
    // The parameter would capture the renamed constant.
    workspace.refusal("main.hew", "BASE", "width").await;
    // Nothing in `shown` reads `BASE`.
    assert_eq!(
        renamed(source, "count", "BASE").await,
        source.replace("count", "BASE")
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_name_the_checker_cannot_explain_refuses_the_rename() {
    let source = "\
actor Feed {
    mailbox { capacity: 4; overflow: coalesce(id); fallback: drop_new; }
    receive fn put(id: i64) { println(f\"{id}\"); }
}
fn broken(size: i64) -> i64 { missing(size) }
fn main() { let f = spawn Feed; let _ = f.put(1); }
";
    let workspace = Workspace::new(&[("main.hew", source)]);
    workspace.refusal("main.hew", "id: i64", "key").await;
}

#[tokio::test(flavor = "multi_thread")]
async fn names_shared_by_unrelated_declarations_stay_apart() {
    let source = "\
enum Shape { Circle(i64); Empty; }
enum Badge { Circle(i64); Full; }
type P { v: i64; }
type Q { v: i64; }
impl P { fn size(self) -> i64 { self.v } }
impl Q { fn size(self) -> i64 { self.v + 1 } }
fn area(s: Shape) -> i64 { match s { Shape.Circle(r) => r, .Empty => 0 } }
fn main() {
    let b = Badge.Circle(1);
    if let .Circle(n) = b { println(f\"{n} {area(Shape.Circle(2))}\"); }
    let q = Q { v: 2 };
    println(f\"{P { v: 1 }.size()} {q.size()}\");
}
";
    assert_eq!(
        renamed(source, "Shape", "Form").await,
        source.replace("Shape", "Form")
    );
    assert_eq!(
        renamed(source, "size(self) -> i64 { self.v + 1", "extent").await,
        source
            .replace(
                "size(self) -> i64 { self.v + 1",
                "extent(self) -> i64 { self.v + 1"
            )
            .replace("q.size", "q.extent")
    );
    assert_eq!(
        renamed(source, "v: i64; }\ntype Q", "w").await,
        source
            .replace("v: i64; }\ntype Q", "w: i64; }\ntype Q")
            .replace("{ self.v }", "{ self.w }")
            .replace("P { v:", "P { w:")
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn an_own_method_is_renamed_with_the_trait_method_it_supplies() {
    let workspace = Workspace::new(&[
        (
            "source.hew",
            "pub trait Read { fn read(self) -> i64; }\n\
             pub fn both<T: Read>(t: T) -> i64 { t.read() }\n",
        ),
        (
            "item.hew",
            "pub type Item { v: i64; }\n\
             impl Item { pub fn read(self) -> i64 { self.v } }\n",
        ),
        (
            "main.hew",
            "import app.source;\nimport app.item;\n\
             impl source.Read for item.Item {}\n\
             fn main() { println(source.both(item.Item { v: 4 })); }\n",
        ),
    ]);
    for file in ["item.hew", "source.hew"] {
        let changed = workspace.rename(file, "read(self)", "get").await.unwrap();
        let names: Vec<_> = changed.iter().map(|(file, _)| file.as_str()).collect();
        assert_eq!(names, ["item.hew", "source.hew"], "{file}: {changed:?}");
        assert!(changed.iter().all(|(_, text)| !text.contains("read")));
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn independent_importers_report_the_first_conflict_in_path_order() {
    let caller = "import app.source;\nimport app.item;\n\
                  impl source.Read for item.Item {}\n\
                  pub fn total() -> i64 { source.require(item.Item { v: 4 }) }\n";
    let independent = "import app.item;\npub fn total() -> i64 { item.Item { v: 4 }.v }\n";
    let workspace = Workspace::new(&[
        (
            "source.hew",
            "pub trait Read { fn read(self) -> i64 { 0 } }\n\
             pub fn require<T: Read>(t: T) -> i64 { t.read() }\n",
        ),
        (
            "item.hew",
            "pub type Item { v: i64; }\n\
             impl Item { pub fn size(self) -> i64 { self.v } }\n",
        ),
        ("alpha.hew", independent),
        ("beta.hew", caller),
        ("gamma.hew", caller),
    ]);
    let message = workspace.refusal("item.hew", "size(self)", "read").await;
    assert!(message.contains("beta.hew"), "{message}");

    // A fresh request after a refusal must see the remaining conflict.
    std::fs::write(workspace.root.join("beta.hew"), independent).unwrap();
    let message = workspace.refusal("item.hew", "size(self)", "read").await;
    assert!(message.contains("gamma.hew"), "{message}");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_trait_is_found_through_a_peer_or_transitive_import() {
    let files = [
        (
            "item.hew",
            "pub type Item { v: i64; }\n\
             impl Item { pub fn read(self) -> i64 { self.v } }\n",
        ),
        (
            "factory/factory.hew",
            "import app.item;\npub fn make() -> item.Item { item.Item { v: 4 } }\n",
        ),
        (
            "source.hew",
            "pub trait Read { fn read(self) -> i64; }\n\
             pub fn use_it<T: Read>(t: T) -> i64 { t.read() }\n",
        ),
    ];
    for (file, caller) in [
        (
            "factory/peer.hew",
            "import app.source;\nimport app.item;\nimpl source.Read for item.Item {}\n\
             pub fn total() -> i64 { source.use_it(make()) }\n",
        ),
        (
            "main.hew",
            "import app.source;\nimport app.factory;\nimport app.item;\n\
             impl source.Read for item.Item {}\n\
             fn main() { println(source.use_it(factory.make())); }\n",
        ),
    ] {
        let mut project = files.to_vec();
        project.push((file, caller));
        let workspace = Workspace::new(&project);
        let changed = workspace.rename("item.hew", "read(self)", "fetch").await;
        let changed = changed.unwrap();
        let names: Vec<_> = changed.iter().map(|(file, _)| file.as_str()).collect();
        assert_eq!(names, ["item.hew", "source.hew"], "{changed:?}");
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn identical_offsets_in_directory_peers_keep_their_own_method_targets() {
    let item = "pub type Item { v: i64; }\n\
                impl Item { pub fn read(self) -> i64 { self.v } }\n";
    let workspace = Workspace::new(&[
        ("item.hew", item),
        ("other.hew", item),
        (
            "client/client.hew",
            "import app.item;\nimport app.other;\n\
             pub fn mk_a() -> other.Item { other.Item { v: 1 } }\n\
             pub fn mk_b() -> item.Item { item.Item { v: 2 } }\n\
             pub trait Read { fn read(self) -> i64; }\n",
        ),
        ("client/a.hew", "pub fn first() -> i64 { mk_a().read() }\n"),
        ("client/b.hew", "pub fn again() -> i64 { mk_b().read() }\n"),
    ]);
    let changed = workspace.rename("item.hew", "read(self)", "fetch").await;
    assert_eq!(
        changed.unwrap(),
        [
            (
                "b.hew".to_string(),
                "pub fn again() -> i64 { mk_b().fetch() }\n".to_string()
            ),
            ("item.hew".to_string(), item.replace("read", "fetch")),
        ]
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_new_trait_method_name_leaves_unrelated_peer_calls_alone() {
    let item = "pub type Item { v: i64; }\n\
                impl Item { pub fn fetch(self) -> i64 { self.v } }\n";
    let workspace = Workspace::new(&[
        ("item.hew", item),
        (
            "client/client.hew",
            "import app.item;\npub trait Read { fn read(self) -> i64; }\n\
             pub fn make() -> item.Item { item.Item { v: 4 } }\n",
        ),
        (
            "client/peer.hew",
            "pub fn get<T: Read>(t: T) -> i64 { t.read() }\n",
        ),
    ]);
    let changed = workspace
        .rename("item.hew", "fetch(self)", "read")
        .await
        .unwrap();
    assert_eq!(
        changed,
        [("item.hew".to_string(), item.replace("fetch", "read"))]
    );
}

#[tokio::test(flavor = "multi_thread")]
async fn a_use_through_another_files_import_is_renamed() {
    let lib = "\
pub type P { size: i64; }
impl P { pub fn grown(self) -> i64 { self.size } }
pub fn mk() -> P { P { size: 3 } }
";
    let workspace = Workspace::new(&[
        ("x/lib.hew", lib),
        (
            "g/g.hew",
            "import app.x.lib;\npub fn get() -> lib.P { lib.mk() }\n",
        ),
        (
            "g/peer.hew",
            "pub fn total() -> i64 { get().grown() + get().size }\n",
        ),
        (
            "main.hew",
            "import app.g;\nfn main() { println(g.total()); }\n",
        ),
    ]);
    for (at, new) in [("grown(self)", "larger"), ("size: i64", "extent")] {
        let old = at.split(['(', ':']).next().unwrap();
        assert_eq!(
            workspace.rename("x/lib.hew", at, new).await.unwrap(),
            ["x/lib.hew", "g/peer.hew"].map(|file| (
                file.rsplit('/').next().unwrap().to_string(),
                workspace.text(file).replace(old, new)
            ))
        );
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_use_through_a_library_trait_refuses_the_rename() {
    let item = "\
pub type Steps { left: i64; }
impl Steps {
    pub fn to_str(self) -> string { self.text() }
    fn text(self) -> string { f\"{self.left}\" }
}
";
    let main = "\
import app.item;
import std.string;
impl string.ToString for item.Steps {}
fn show<T: string.ToString>(value: T) -> i64 { 1 }
fn main() { println(show(item.Steps { left: 2 })); }
";
    let workspace = Workspace::new(&[("item.hew", item), ("main.hew", main)]);
    let message = workspace.refusal("item.hew", "to_str(self)", "words").await;
    assert!(message.contains("string.hew"), "{message}");
    let text = workspace
        .rename("item.hew", "text(self)", "written")
        .await
        .unwrap();
    assert_eq!(text.len(), 1);
    assert_eq!(text[0].1.matches("written").count(), 2, "{text:?}");
}

/// An empty impl uses the type's own methods, also over a default, and no
/// name in it shows that.
#[tokio::test(flavor = "multi_thread")]
async fn a_rename_keeps_the_methods_that_an_empty_impl_uses() {
    let card = "\
pub type Card { n: i64; }
impl Card {
    pub fn label(self) -> string { \"card\" }
    pub fn shout(self) -> string { \"own\" }
    pub fn plain(self) -> string { \"plain\" }
}
";
    let main = "\
import app.card;
trait Labelled {
    fn label(self) -> string;
    fn shout(self) -> string { \"default\" }
    fn whisper(self) -> string { \"default\" }
}
impl Labelled for card.Card {}
fn show<T: Labelled>(value: T) -> string { value.label() + value.shout() + value.whisper() }
fn main() { println(show(card.Card { n: 1 })); }
";
    let workspace = Workspace::new(&[("card.hew", card), ("main.hew", main)]);
    for name in ["label", "shout"] {
        let changed = workspace.rename("card.hew", name, "words").await.unwrap();
        let expected = [("card.hew", card), ("main.hew", main)]
            .map(|(file, text)| (file.to_string(), text.replace(name, "words")));
        assert_eq!(changed, expected);
    }
    let message = workspace.refusal("card.hew", "plain", "whisper").await;
    assert!(
        message.contains("main.hew") && message.contains("which method an impl uses"),
        "{message}"
    );
    let edited = workspace.rename("card.hew", "plain", "simple").await;
    assert_eq!(edited.unwrap().len(), 1);
}

#[tokio::test(flavor = "multi_thread")]
async fn a_parameter_does_not_take_over_a_label_in_another_file() {
    let workspace = Workspace::new(&[
        (
            "lib.hew",
            "pub fn first(kept: i64, _spare: i64) -> i64 { kept }\n",
        ),
        (
            "main.hew",
            "import app.lib;\nfn main() { println(lib.first(5, spare: 1)); }\n",
        ),
    ]);
    let message = workspace.refusal("lib.hew", "kept", "spare").await;
    assert!(message.contains("main.hew"), "{message}");
}

/// Words such as `state` are keywords in some places and names in others.
#[tokio::test(flavor = "multi_thread")]
async fn a_name_that_is_a_keyword_elsewhere_is_renamed_like_any_other() {
    let source = "\
machine Door {
    events { Open; Close; }
    state Shut;
    state Ajar;
    on Open: Shut => Ajar;
    on Close: Ajar => Shut;
    on Open: Ajar => Ajar;
    on Close: Shut => Shut;
}
type Tally { state: i64; }
fn event(on: i64) -> i64 { on }
actor Worker { receive fn entry(after: i64) -> i64 { after } }
fn main() {
    let t = Tally { state: 1 };
    let w = spawn Worker;
    println(f\"{t.state} {event(on: 2)} {w.entry(after: 1).is_ok()}\");
}
";
    for (at, to, count) in [
        ("state: i64", "total", 3),
        ("event(on: i64", "twice", 2),
        ("on: i64", "amount", 3),
        ("entry(after", "first", 2),
        ("after: i64", "later", 3),
    ] {
        let text = renamed(source, at, to).await;
        assert_eq!(text.matches(to).count(), count, "{at}: {text}");
        assert!(text.contains("    state Shut;"), "{at}: {text}");
    }

    for (library, main, at) in [
        (
            "pub type P { state: i64; }\n",
            "fn main() { let p = lib.P { state: 3 }; println(p.state); }\n",
            "state",
        ),
        (
            "pub const entry: i64 = 2;\n",
            "fn main() { println(lib.entry); }\n",
            "entry",
        ),
        (
            "pub fn f(state: i64) -> i64 { state }\n",
            "fn main() { println(lib.f(state: 3)); }\n",
            "state",
        ),
    ] {
        let main = format!("import app.lib;\n{main}");
        let workspace = Workspace::new(&[("lib.hew", library), ("main.hew", &main)]);
        let main = main.replace(at, "other");
        assert_eq!(
            workspace.rename("lib.hew", at, "other").await.unwrap(),
            [
                ("lib.hew".to_string(), library.replace(at, "other")),
                ("main.hew".to_string(), main),
            ]
        );
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_constructor_parameter_is_renamed_where_it_is_filled() {
    let source = "\
actor Worker {
    var n: i64 = 0;
    init(first: i64) { n = first; }
    receive fn get() -> i64 { n }
}
supervisor Pool(size: i64) {
    strategy: one_for_one;
    intensity: 3 within 10s;
    child w: Worker { first: size } restart: permanent;
}
fn main() {
    let w = spawn Worker { first: 2 };
    let p = spawn Pool { size: 3 };
    println(w.get().is_ok());
}
";
    let text = renamed(source, "first: i64", "start").await;
    assert!(!text.contains("first"), "{text}");
    let text = renamed(source, "size: i64", "count").await;
    assert!(!text.contains("size"), "{text}");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_wired_key_only_stands_for_a_constructor_parameter() {
    let source = "\
actor Base { receive fn go() -> i64 { 1 } }
actor Worker {
    let base: Base;
    init(peer: Base) { base = peer; }
    receive fn get() -> i64 { match base.go() { .Ok(v) => v, .Err(_) => 0 } }
}
supervisor Pool {
    strategy: one_for_one;
    child b: Base;
    child w: Worker wired_to: { peer: b };
}
fn peer() -> i64 { 3 }
fn twice(peer: i64) -> i64 { peer * 2 }
fn main() { let p = spawn Pool; println(p.w.get().is_ok()); println(twice(peer())); }
";
    let text = renamed(source, "peer() -> i64", "other").await;
    assert_eq!(text.matches("other()").count(), 2, "{text}");
    let text = renamed(source, "peer: i64", "other").await;
    assert!(text.contains("(other: i64) -> i64 { other * 2 }"), "{text}");
    let workspace = Workspace::new(&[("main.hew", source)]);
    let message = workspace.refusal("main.hew", "peer: Base)", "other").await;
    assert!(message.contains("line 10"), "{message}");
}

/// A wired key can set a plain field too, so the field keeps its name.
#[tokio::test(flavor = "multi_thread")]
async fn a_wired_field_is_not_renamed_alone() {
    let source = "\
actor Base { receive fn go() -> i64 { 1 } }
actor Worker {
    let base: Base;
    receive fn get() -> i64 { match base.go() { .Ok(v) => v, .Err(_) => 0 } }
}
supervisor Pool {
    child b: Base;
    child w: Worker wired_to: { base: b };
}
fn main() { let p = spawn Pool; println(p.w.get().is_ok()); }
";
    let workspace = Workspace::new(&[("main.hew", source)]);
    let message = workspace.refusal("main.hew", "base: Base;", "other").await;
    assert!(message.contains("line 8"), "{message}");
}

/// A program can depend on a name that none of its code writes.
#[tokio::test(flavor = "multi_thread")]
async fn a_name_that_something_else_looks_up_is_kept() {
    let source = "\
extern \"C\" {
    fn labs(v: i64) -> i64;
    #[extern_symbol(llabs)]
    fn absolute(v: i64) -> i64;
}
type P { x: i64; }
impl P { fn show(self) -> string { \"hi\" } }
fn main() {
    println(unsafe { labs(-3) + absolute(-4) });
    println(f\"{P { x: 1 }:?} {P { x: 1 }.show()}\");
}
";
    let workspace = Workspace::new(&[("main.hew", source)]);
    let error = workspace.rename("main.hew", "labs", "size").await;
    assert!(error.unwrap_err().contains("the linker looks up `labs`"));
    let error = workspace.rename("main.hew", "show", "fmt").await;
    assert!(error.unwrap_err().contains("`Display`"));
    let text = renamed(source, "absolute", "magnitude").await;
    assert_eq!(text.matches("magnitude").count(), 2, "{text}");
}

#[tokio::test(flavor = "multi_thread")]
async fn a_name_that_cannot_be_renamed_says_so() {
    let source = "trait Sized { fn size(self, scale: i64) -> i64; }\nfn main() {}\n";
    let workspace = Workspace::new(&[("main.hew", source)]);
    let error = workspace.rename("main.hew", "scale", "by").await;
    assert!(error.unwrap_err().contains("`scale` cannot be renamed"));
}

#[tokio::test(flavor = "multi_thread")]
async fn the_entry_function_keeps_its_name() {
    let workspace = Workspace::new(&[("main.hew", "fn main() { println(1); }\n")]);
    let message = workspace.refusal("main.hew", "main", "start").await;
    assert!(message.contains("starts at its `main`"), "{message}");
}

#[tokio::test(flavor = "multi_thread")]
async fn declarations_without_an_identity_do_not_block_a_rename() {
    let source = "\
enum Shape { Circle { radius: i64; } Dot; }
trait Grow { fn grow(self, by: i64) -> i64; }
type Disc { width: i64; }
fn main() {
    let disc = Disc { width: 2 };
    let shape = Shape.Circle { radius: 1 };
    let r = match shape { .Circle { radius: r } => r, .Dot => 0 };
    println(f\"{disc.width} {r}\");
}
";
    for name in ["radius", "by"] {
        assert_eq!(
            renamed(source, "width", name).await,
            source.replace("width", name)
        );
    }
}

#[tokio::test(flavor = "multi_thread")]
async fn a_type_with_unnamed_fields_is_renamed_in_patterns_and_a_position_is_not() {
    let source = "\
type Span(i64, i64);
fn main() {
    let whole = Span(1, 2);
    let Span(start, _) = whole;
    match whole { Span(0, _) => println(0), Span(_, end) => println(end) }
    println(start + whole.0);
}
";
    assert_eq!(
        renamed(source, "Span", "Range").await,
        source.replace("Span", "Range")
    );
    let workspace = Workspace::new(&[("main.hew", source)]);
    let message = workspace.refusal("main.hew", "0);\n}", "start").await;
    assert!(message.contains("this field has no name"), "{message}");
}
