//! Builds modules from a sourcemap file on disk, as `agc` has `agsm` do.

use agc::module_artifact::ModuleArtifact;
use agsm::build::{BuildOptions, build};

#[test]
fn a_sourcemap_includes_headers_in_its_directory() {
    let root = std::env::temp_dir().join(format!("agsm-build-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&root);
    std::fs::create_dir_all(root.join("sub")).unwrap();
    std::fs::write(root.join("tiny.h"), "int tiny_add(int a, int b);\n").unwrap();
    std::fs::write(root.join("sub/deep.h"), "int tiny_deep(int a);\n").unwrap();
    let sourcemap = root.join("tiny.submodule.toml");
    std::fs::write(&sourcemap, "name = \"tiny\"\nincludes = [\"tiny.h\", \"sub/deep.h\"]\n").unwrap();
    let output = root.join("tiny.agm");
    let options = BuildOptions { sourcemap, output: Some(output.clone()), ..Default::default() };
    build(&options).unwrap_or_else(|error| panic!("{error}"));
    let module = ModuleArtifact::from_bytes(&std::fs::read(&output).unwrap()).unwrap();
    for name in ["tiny_add", "tiny_deep"] {
        assert!(module.exports.iter().any(|export| export.name == name), "no {name}");
    }
    let _ = std::fs::remove_dir_all(&root);
}