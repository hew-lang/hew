use super::*;

#[cfg(unix)]
// Restores file/directory permissions on drop, used by permission-change tests.
struct RestoreOnDrop(PathBuf, u32);

#[cfg(unix)]
impl Drop for RestoreOnDrop {
    fn drop(&mut self) {
        use std::os::unix::fs::PermissionsExt;
        let _ = std::fs::set_permissions(&self.0, std::fs::Permissions::from_mode(self.1));
    }
}

// ── plan_workspace_rename: aliased-importer guard ──────────

#[test]
fn plan_workspace_rename_skips_aliased_top_level_importer() {
    // util.hew defines `foo`; main.hew imports it as `bar` (aliased).
    // Renaming `foo` → `bar` from util.hew must NOT be rejected because
    // main.hew's `bar` is the alias — it will be rewritten as part of the
    // rename, not be left as a colliding name.
    let util_source = "pub fn foo() -> i32 { 1 }";
    let main_source = "import util.{ foo as bar };\nfn m() -> i32 { bar() }";

    let util_uri = make_test_uri("/project/util.hew");
    let main_uri = make_test_uri("/project/main.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(main_uri.clone(), make_doc(main_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;
    // The alias `bar` in main.hew is rewritten by the rename, so it is not a conflict.
    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    match result {
        Ok(_) => {} // correct — no conflict
        Err(hew_analysis::RenameError::Conflicts { ref conflicts }) => {
            panic!("aliased importer should not produce a conflict, got: {conflicts:?}");
        }
        Err(other) => panic!("unexpected error: {other:?}"),
    }
}

// ── plan_workspace_rename: definition-file local shadow ────

#[test]
fn plan_workspace_rename_importer_side_detects_definition_file_local_shadow() {
    // The importer-originated path must detect local shadows in the
    // definition file, just as the definition-side rename does
    // (`collect_cross_file_conflict` does not walk local scopes).
    let util_source = "pub fn foo() -> i32 { 1 }\nfn helper() -> i32 { let bar = 0; foo() }";
    let main_source = "import util.{ foo };\nfn main() -> i32 { foo() }";

    let util_uri = make_test_uri("/project/util.hew");
    let main_uri = make_test_uri("/project/main.hew");

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(main_uri.clone(), make_doc(main_source));

    let main_doc = documents.get(&main_uri).unwrap();
    let offset = main_source.find("foo").unwrap();
    let err = plan_workspace_rename(&main_uri, &main_doc, offset, "bar", &documents)
        .expect_err("ShadowsLocal in definition file must be detected from importer side");
    match err {
        hew_analysis::RenameError::Conflicts { conflicts } => {
            assert!(
                conflicts
                    .iter()
                    .any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsLocal),
                "expected a ShadowsLocal conflict, got {conflicts:?}"
            );
        }
        other => panic!("expected Conflicts, got {other:?}"),
    }
}

#[test]
fn plan_workspace_rename_detects_definition_file_local_shadow() {
    // `foo()` is called in scope of `let bar`, so renaming `foo` → `bar`
    // must surface ShadowsLocal.
    let util_source = "pub fn foo() -> i32 { 1 }\nfn helper() -> i32 { let bar = 0; foo() }";

    let util_uri = make_test_uri("/project/util.hew");
    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;
    let err = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents)
        .expect_err("definition-file local shadow must be detected");
    match err {
        hew_analysis::RenameError::Conflicts { conflicts } => {
            assert!(
                conflicts
                    .iter()
                    .any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsLocal),
                "expected a ShadowsLocal conflict, got {conflicts:?}"
            );
        }
        other => panic!("expected Conflicts, got {other:?}"),
    }
}

#[test]
fn plan_workspace_rename_scans_unopened_disk_importer_for_conflicts() {
    // The conflict walk must read files that are not open from disk.
    // importer.hew (on disk only) defines a top-level `bar`, so renaming
    // `foo` → `bar` must surface ShadowsTopLevel.

    let test_dir = TestDir::new("disk-importer-conflict");
    let project_root = test_dir.path();

    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer_source = "import util.{ foo };\npub fn bar() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    match result {
        Err(hew_analysis::RenameError::Conflicts { conflicts }) => {
            assert!(
                conflicts
                    .iter()
                    .any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsTopLevel),
                "expected ShadowsTopLevel conflict from unopened importer.hew, got {conflicts:?}"
            );
        }
        Ok(_) => panic!(
            "expected rename to be rejected due to conflict in unopened importer.hew, \
                 but it succeeded — disk scan did not run"
        ),
        Err(other) => panic!("expected Conflicts, got {other:?}"),
    }
}

#[test]
fn plan_workspace_rename_unopened_definition_file_checked_from_disk() {
    // A definition file that was open and then closed must still be checked
    // for top-level conflicts: util.hew already defines `bar`.

    let test_dir = TestDir::new("unopened-def-file-conflict");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }\npub fn bar() -> i64 { 1 }";
    let importer_source = "import util.{ foo };\nfn main() { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer_uri = Url::from_checked_file_path(&importer_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(importer_uri.clone(), make_doc(importer_source));

    documents.remove(&util_uri);

    let importer_doc = documents.get(&importer_uri).unwrap();
    let offset = importer_source.find("{ foo }").unwrap() + 2;

    let result = plan_workspace_rename(&importer_uri, &importer_doc, offset, "bar", &documents);
    match result {
        Err(hew_analysis::RenameError::Conflicts { conflicts }) => {
            assert!(
                conflicts
                    .iter()
                    .any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsTopLevel),
                "expected ShadowsTopLevel conflict from unopened definition file util.hew, got {conflicts:?}"
            );
        }
        Ok(_) => panic!(
            "expected rename to be rejected due to conflict in unopened definition file, \
                 but it succeeded"
        ),
        Err(other) => panic!("expected Conflicts, got {other:?}"),
    }
}

#[test]
fn plan_workspace_rename_disk_scan_skips_aliased_importer() {
    // An unopened file importing `foo as baz` keeps `baz` visible, so its own
    // top-level `bar` does not block renaming `foo -> bar`.

    let test_dir = TestDir::new("disk-aliased-importer");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let aliased_path = project_root.join("aliased.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let aliased_source = "import util.{ foo as baz };\npub fn bar() -> i64 { baz() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&aliased_path, aliased_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    assert!(
        result.is_ok(),
        "rename foo->bar should succeed when only importer is aliased (foo as baz), got {result:?}"
    );
}

#[test]
fn plan_workspace_rename_from_importer_cursor_catches_unopened_sibling_conflict() {
    // From an importer cursor, the disk scan must look for files importing the
    // definition file (util.hew), not files importing importer.hew.
    // sibling.hew imports `foo` and defines `bar`, so `foo -> bar` conflicts.

    let test_dir = TestDir::new("disk-sibling-conflict-from-importer");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");
    let sibling_path = project_root.join("sibling.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer_source = "import util.{ foo };\nfn use_foo() -> i64 { foo() }";
    let sibling_source = "import util.{ foo };\npub fn bar() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();
    std::fs::write(&sibling_path, sibling_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer_uri = Url::from_checked_file_path(&importer_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(importer_uri.clone(), make_doc(importer_source));

    let importer_doc = documents.get(&importer_uri).unwrap();
    let offset = importer_source.find("{ foo }").unwrap() + 2;

    let result = plan_workspace_rename(&importer_uri, &importer_doc, offset, "bar", &documents);
    match result {
        Err(hew_analysis::RenameError::Conflicts { conflicts }) => {
            assert!(
                conflicts
                    .iter()
                    .any(|c| c.kind == hew_analysis::RenameConflictKind::ShadowsTopLevel),
                "expected ShadowsTopLevel conflict from unopened sibling.hew, got {conflicts:?}"
            );
        }
        Ok(_) => panic!(
            "expected rename to be rejected due to conflict in unopened sibling.hew, \
                 but it succeeded — disk scan searched wrong URI"
        ),
        Err(other) => panic!("expected Conflicts, got {other:?}"),
    }
}

#[test]
fn plan_workspace_rename_disk_scan_skips_worktrees_dir() {
    // The disk scan must not descend into `worktrees/` (matching the
    // workspace.rs skip policy).

    let test_dir = TestDir::new("disk-worktrees-skip");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let wt_dir = project_root.join("worktrees").join("wt");
    std::fs::create_dir_all(&wt_dir).unwrap();
    let wt_importer_path = wt_dir.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let wt_importer_source = "import util.{ foo };\npub fn bar() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&wt_importer_path, wt_importer_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    assert!(
        result.is_ok(),
        "rename foo->bar should succeed when the only importer is under worktrees/ \
             (which should be skipped), got {result:?}"
    );
}

// ── Symlink cycle ──────────────────────────────────────────────────────

// Windows requires elevated rights for symlinks, so this is unix-only.
#[cfg(unix)]
#[test]
fn plan_workspace_rename_disk_scan_skips_symlinked_directory() {
    // A symlink to an ancestor directory must not cause unbounded recursion:
    // the scan uses symlink_metadata and skips symlinks.

    let test_dir = TestDir::new("disk-symlink-cycle");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let util_source = "pub fn foo() -> i64 { 0 }";
    std::fs::write(&util_path, util_source).unwrap();

    let loop_path = project_root.join("loop");
    std::os::unix::fs::symlink(project_root, &loop_path).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    assert!(
        result.is_ok(),
        "rename foo->bar should succeed; symlink cycle must be skipped, got {result:?}"
    );
}

// ── Unreadable files and directories ───────────────────────────────────

#[test]
#[cfg(unix)]
fn plan_workspace_rename_disk_scan_surfaces_error_for_unreadable_file() {
    // An unreadable .hew file must surface RenameError::Io rather than being
    // skipped, which would make the conflict check incomplete. Root ignores
    // mode bits, so the test checks at runtime that the chmod took effect.
    use std::os::unix::fs::PermissionsExt;

    let test_dir = TestDir::new("disk-unreadable-file");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let secret_path = project_root.join("secret.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let secret_source = "import util.{ foo };\npub fn uses_foo() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&secret_path, secret_source).unwrap();

    std::fs::set_permissions(&secret_path, std::fs::Permissions::from_mode(0o000)).unwrap();

    if std::fs::read_to_string(&secret_path).is_ok() {
        return; // running as root — permission enforcement is bypassed; skip
    }

    let _restore = RestoreOnDrop(secret_path.clone(), 0o644);

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    // A non-empty path rules out "rename failed: : permission denied".
    match &result {
        Err(hew_analysis::RenameError::Io { path, .. }) => {
            assert!(
                !path.is_empty(),
                "RenameError::Io path must be non-empty; got empty string"
            );
            assert!(
                path.contains("secret.hew"),
                "RenameError::Io path should name the unreadable file; got {path:?}"
            );
        }
        other => panic!("expected RenameError::Io for unreadable file, got {other:?}"),
    }
}

#[test]
#[cfg(unix)]
fn plan_workspace_rename_disk_scan_surfaces_error_for_unreadable_directory() {
    // An unreadable subdirectory must surface RenameError::Io.
    use std::os::unix::fs::PermissionsExt;

    let test_dir = TestDir::new("disk-unreadable-dir");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let locked_dir = project_root.join("locked");
    std::fs::create_dir_all(&locked_dir).unwrap();
    let inner_path = locked_dir.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let inner_source = "import util.{ foo };\npub fn uses_foo() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&inner_path, inner_source).unwrap();

    std::fs::set_permissions(&locked_dir, std::fs::Permissions::from_mode(0o000)).unwrap();

    if std::fs::read_dir(&locked_dir).is_ok() {
        return; // running as root
    }

    let _restore = RestoreOnDrop(locked_dir.clone(), 0o755);

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let result = plan_workspace_rename(&util_uri, &util_doc, offset, "bar", &documents);
    match &result {
        Err(hew_analysis::RenameError::Io { path, .. }) => {
            assert!(
                !path.is_empty(),
                "RenameError::Io path must be non-empty; got empty string"
            );
            assert!(
                path.contains("locked"),
                "RenameError::Io path should name the locked directory; got {path:?}"
            );
        }
        other => panic!("expected RenameError::Io for unreadable directory, got {other:?}"),
    }
}

#[test]
fn importer_originated_rename_includes_unopened_definition_file_edits() {
    // Renaming from an importer must also edit the definition file when it
    // is not open.

    let test_dir = TestDir::new("unopened-def-file-edits");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer_source = "import util.{ foo };\nfn main() { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer_uri = Url::from_checked_file_path(&importer_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(importer_uri.clone(), make_doc(importer_source));

    documents.remove(&util_uri);

    let importer_doc = documents.get(&importer_uri).unwrap();
    let offset = importer_source.find("{ foo }").unwrap() + 2;

    let edit = build_workspace_edit(&importer_uri, &importer_doc, offset, "bar", &documents);
    let edit = edit
        .expect("workspace edit should not error")
        .expect("workspace edit should be generated");

    let changes = edit.changes.expect("changes must be present");

    assert!(
        changes.contains_key(&importer_uri),
        "workspace edit must include changes for importer URI: {importer_uri:?}"
    );
    assert!(
        changes.contains_key(&util_uri),
        "workspace edit must include changes for unopened definition URI: {util_uri:?}"
    );

    let util_edits = &changes[&util_uri];
    assert!(
        !util_edits.is_empty(),
        "unopened definition file must have at least one edit"
    );
    let util_has_bar_edit = util_edits.iter().any(|e| {
        e.new_text == "bar"
            && util_source[util_source.find("pub fn foo").unwrap()..].starts_with("pub fn foo")
    });
    assert!(
        util_has_bar_edit || util_edits.iter().any(|e| e.new_text == "bar"),
        "unopened definition file edits must include renaming foo to bar, got {util_edits:?}"
    );

    let importer_edits = &changes[&importer_uri];
    assert!(
        !importer_edits.is_empty(),
        "importer file must have at least one edit"
    );
    let renames_to_bar = importer_edits
        .iter()
        .filter(|e| e.new_text == "bar")
        .count();
    // One edit for the binding, one for the usage.
    assert!(
        renames_to_bar >= 2,
        "importer file should rename at least 2 occurrences of foo (binding + usage), got {renames_to_bar} edits to bar"
    );
}

#[test]
fn importer_originated_rename_includes_unopened_sibling_importer_edits() {
    // Renaming from an importer must also edit unopened sibling importers
    // that import the symbol without an alias.

    let test_dir = TestDir::new("unopened-sibling-importer-edits");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer1_path = project_root.join("importer1.hew");
    let importer2_path = project_root.join("importer2.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer1_source = "import util.{ foo };\nfn main() { foo() }";
    let importer2_source = "import util.{ foo };\nfn helper() { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer1_path, importer1_source).unwrap();
    std::fs::write(&importer2_path, importer2_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer1_uri = Url::from_checked_file_path(&importer1_path).unwrap();
    let importer2_uri = Url::from_checked_file_path(&importer2_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));
    documents.insert(importer1_uri.clone(), make_doc(importer1_source));

    let importer1_doc = documents.get(&importer1_uri).unwrap();
    let offset = importer1_source.find("{ foo }").unwrap() + 2;

    let edit = build_workspace_edit(&importer1_uri, &importer1_doc, offset, "bar", &documents);
    let edit = edit
        .expect("workspace edit should not error")
        .expect("workspace edit should be generated");

    let changes = edit.changes.expect("changes must be present");

    assert!(
        changes.contains_key(&importer1_uri),
        "workspace edit must include changes for current importer URI: {importer1_uri:?}"
    );
    assert!(
        changes.contains_key(&util_uri),
        "workspace edit must include changes for definition URI: {util_uri:?}"
    );
    assert!(
        changes.contains_key(&importer2_uri),
        "workspace edit must include changes for unopened sibling importer URI: {importer2_uri:?}"
    );

    let importer1_edits = &changes[&importer1_uri];
    assert!(
        !importer1_edits.is_empty(),
        "current importer file must have at least one edit"
    );
    let renames_to_bar_1 = importer1_edits
        .iter()
        .filter(|e| e.new_text == "bar")
        .count();
    assert!(
        renames_to_bar_1 >= 2,
        "current importer should rename at least 2 occurrences of foo (binding + usage), got {renames_to_bar_1}"
    );

    let importer2_edits = &changes[&importer2_uri];
    assert!(
        !importer2_edits.is_empty(),
        "unopened sibling importer file must have at least one edit"
    );
    let renames_to_bar_2 = importer2_edits
        .iter()
        .filter(|e| e.new_text == "bar")
        .count();
    assert!(
        renames_to_bar_2 >= 2,
        "unopened sibling importer should rename at least 2 occurrences of foo (binding + usage), got {renames_to_bar_2}"
    );

    let util_edits = &changes[&util_uri];
    assert!(
        !util_edits.is_empty(),
        "definition file must have at least one edit"
    );
    let util_has_bar_edit = util_edits.iter().any(|e| e.new_text == "bar");
    assert!(
        util_has_bar_edit,
        "definition file edits must include renaming foo to bar, got {util_edits:?}"
    );
}

#[test]
fn unopened_aliased_importer_rename_rewrites_import_name() {
    // In an unopened aliased importer (`import util::{ foo as baz }`) only the
    // imported name is rewritten; the alias and its uses stay unchanged.

    let test_dir = TestDir::new("unopened-aliased-importer-rename");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer_source = "import util.{ foo as baz };\nfn main() { baz() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();

    let util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer_uri = Url::from_checked_file_path(&importer_path).unwrap();

    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(util_uri.clone(), make_doc(util_source));

    let util_doc = documents.get(&util_uri).unwrap();
    let offset = util_source.find("fn foo").unwrap() + 3;

    let edit = build_workspace_edit(&util_uri, &util_doc, offset, "bar", &documents);
    let edit = edit
        .expect("workspace edit should not error")
        .expect("workspace edit should be generated");

    let changes = edit.changes.expect("changes must be present");

    assert!(
        changes.contains_key(&util_uri),
        "workspace edit must include changes for definition URI: {util_uri:?}"
    );
    assert!(
        changes.contains_key(&importer_uri),
        "workspace edit must include changes for unopened aliased importer URI: {importer_uri:?}"
    );

    let importer_edits = &changes[&importer_uri];
    assert!(
        !importer_edits.is_empty(),
        "unopened aliased importer file must have at least one edit"
    );

    // Only the import-name token is edited; `baz` and `baz()` are not.
    assert_eq!(
        importer_edits.len(),
        1,
        "unopened aliased importer should have exactly 1 edit (the import-name), got {}: {:?}",
        importer_edits.len(),
        importer_edits
    );

    let edit = &importer_edits[0];
    assert_eq!(
        edit.new_text, "bar",
        "edit should rename to bar, got {}",
        edit.new_text
    );
}

#[test]
fn rename_error_to_jsonrpc_uses_request_failed_code() {
    // LSP 3.17 §3.16.3: semantic refusals of well-formed rename requests
    // must use RequestFailed (-32803), not InvalidParams (-32602).
    use tower_lsp_server::jsonrpc::ErrorCode;

    let invalid_id_err = hew_analysis::RenameError::InvalidIdentifier {
        name: "123bad".to_string(),
        message: "not a valid identifier".to_string(),
    };
    let builtin_err = hew_analysis::RenameError::Builtin {
        name: "print".to_string(),
        message: "cannot rename to a built-in".to_string(),
    };
    let conflicts_err = hew_analysis::RenameError::Conflicts {
        conflicts: vec![hew_analysis::RenameConflict {
            kind: hew_analysis::RenameConflictKind::ShadowsLocal,
            message: "shadows local binding".to_string(),
            existing_span: hew_analysis::OffsetSpan { start: 0, end: 0 },
            offending_span: hew_analysis::OffsetSpan { start: 0, end: 0 },
        }],
    };

    for err in [&invalid_id_err, &builtin_err, &conflicts_err] {
        let jsonrpc_err = rename_error_to_jsonrpc(err);
        assert_eq!(
            jsonrpc_err.code,
            ErrorCode::ServerError(-32803),
            "expected RequestFailed (-32803) for {err:?}, got {:?}",
            jsonrpc_err.code,
        );
    }
}

#[test]
#[cfg(unix)]
fn build_workspace_edit_propagates_io_error_for_unreadable_closed_definition_file() {
    // A closed, unreadable definition file must propagate RenameError::Io
    // rather than produce a partial rename.
    use std::os::unix::fs::PermissionsExt;

    let test_dir = TestDir::new("build-workspace-edit-unreadable-definition");
    let project_root = test_dir.path();
    std::fs::create_dir_all(project_root.join("std")).unwrap();

    let util_path = project_root.join("util.hew");
    let importer_path = project_root.join("importer.hew");

    let util_source = "pub fn foo() -> i64 { 0 }";
    let importer_source = "import util.{ foo };\npub fn uses_foo() -> i64 { foo() }";

    std::fs::write(&util_path, util_source).unwrap();
    std::fs::write(&importer_path, importer_source).unwrap();

    std::fs::set_permissions(&util_path, std::fs::Permissions::from_mode(0o000)).unwrap();

    if std::fs::read(util_path.clone()).is_ok() {
        return; // running as root
    }

    let _restore = RestoreOnDrop(util_path.clone(), 0o644);

    let _util_uri = Url::from_checked_file_path(&util_path).unwrap();
    let importer_uri = Url::from_checked_file_path(&importer_path).unwrap();
    let documents: DashMap<Url, DocumentState> = DashMap::new();
    documents.insert(importer_uri.clone(), make_doc(importer_source));

    let importer_doc = documents.get(&importer_uri).unwrap();
    // Rename the import binding reference (offset inside `uses_foo`).
    let offset = importer_source.find("uses_foo").unwrap() + 5;

    let result = build_workspace_edit(&importer_uri, &importer_doc, offset, "bar", &documents);

    match result {
        Err(hew_analysis::RenameError::Io { path, .. }) => {
            assert!(
                path.contains("util.hew"),
                "RenameError::Io should name the unreadable definition file; got {path:?}"
            );
        }
        other => {
            panic!("expected RenameError::Io for unreadable closed definition file, got {other:?}")
        }
    }
}

#[test]
#[cfg(unix)]
fn for_each_hew_file_allows_symlinked_workspace_root() {
    // A symlinked workspace root is traversed; only intra-tree symlinks are skipped.
    let test_dir = TestDir::new("for-each-hew-file-symlink-root");
    let real_path = test_dir.path();
    std::fs::create_dir_all(real_path.join("std")).unwrap();

    let real_file = real_path.join("lib.hew");
    std::fs::write(&real_file, "pub fn bar() {}").unwrap();

    let symlink_parent = real_path.parent().unwrap();
    let symlink_path = symlink_parent.join("symlink-root");
    let _ = std::fs::remove_dir_all(&symlink_path); // Clean up any leftover from previous runs
    std::os::unix::fs::symlink(real_path, &symlink_path).unwrap();

    let mut visited_files = Vec::new();

    let result: std::result::Result<(), (std::path::PathBuf, std::io::Error)> =
        super::super::workspace::for_each_hew_file(&symlink_path, |path| {
            visited_files.push(path.to_path_buf());
            Ok(())
        });

    assert!(
        result.is_ok(),
        "for_each_hew_file should traverse a symlinked root, got {result:?}"
    );
    assert!(
        !visited_files.is_empty(),
        "for_each_hew_file should have visited at least one .hew file under the symlinked root"
    );
    assert!(
        visited_files.iter().any(|p| p.ends_with("lib.hew")),
        "for_each_hew_file should have visited lib.hew"
    );
}

#[test]
#[cfg(unix)]
fn for_each_hew_file_visits_real_dir_despite_symlink_sibling() {
    // With both a real directory and a symlink to it, the real directory must
    // still be visited even though the symlink is walked first.
    let test_dir = TestDir::new("for-each-hew-file-symlink-and-real");
    let root = test_dir.path();
    std::fs::create_dir_all(root.join("std")).unwrap();

    // Sorts after the symlink: the walker pops in ascending order.
    let real_subdir = root.join("z_real");
    std::fs::create_dir_all(&real_subdir).unwrap();
    let real_file = real_subdir.join("def.hew");
    std::fs::write(&real_file, "pub fn foo() {}").unwrap();

    let symlink_path = root.join("a_link");
    let _ = std::fs::remove_dir_all(&symlink_path); // Clean up any leftover
    std::os::unix::fs::symlink(&real_subdir, &symlink_path).unwrap();

    // The symlink is skipped on encounter; the real directory must still be visited.
    let mut visited_files = Vec::new();
    let result: std::result::Result<(), (std::path::PathBuf, std::io::Error)> =
        super::super::workspace::for_each_hew_file(root, |path| {
            visited_files.push(path.to_path_buf());
            Ok(())
        });

    assert!(
        result.is_ok(),
        "for_each_hew_file should succeed when workspace has symlink and real dir, got {result:?}"
    );
    assert!(
        visited_files.iter().any(|p| p.ends_with("def.hew")),
        "for_each_hew_file should have visited def.hew in the real directory despite the symlink sibling"
    );
}
