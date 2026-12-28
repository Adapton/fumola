use std::{env, fs, path::Path};

fn collect(root: &Path, dir: &Path, modules: &mut Vec<String>) {
    for entry in fs::read_dir(dir).unwrap() {
        let path = entry.unwrap().path();
        if path.is_dir() {
            collect(root, &path, modules);
        } else if path.extension().is_some_and(|x| x == "fumola") {
            let name = path.strip_prefix(root).unwrap().to_str().unwrap().replace('\\', "/");
            let src = fs::read_to_string(&path).unwrap();
            modules.push(format!("({name:?}, {src:?}),"));
        }
    }
}

fn main() {
    // Release packaging stages the language library inside the crate.
    let root = if Path::new("fumola/system/adapton.fumola").exists() { "." } else { "../.." };
    let dir = Path::new(root).join("fumola");
    println!("cargo:rerun-if-changed={}", dir.display());
    println!("cargo:rerun-if-changed=build.rs");
    let mut modules = Vec::new();
    collect(Path::new(root), &dir, &mut modules);
    modules.sort();
    let out = Path::new(&env::var_os("OUT_DIR").unwrap()).join("stdlib.rs");
    fs::write(out, format!("&[{}]", modules.join("\n"))).unwrap();
}
