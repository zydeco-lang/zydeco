use std::{env, fs, io, path::PathBuf};

fn main() -> io::Result<()> {
    const ROOT: &str = "../../lib/std";
    println!("cargo::rerun-if-changed={ROOT}");
    let root = PathBuf::from(env::var_os("CARGO_MANIFEST_DIR").unwrap()).join(ROOT);
    let mut pending = vec![root.clone()];
    let mut sources = Vec::new();
    while let Some(directory) = pending.pop() {
        for entry in fs::read_dir(directory)? {
            let entry = entry?;
            let kind = entry.file_type()?;
            let path = entry.path();
            if kind.is_dir() {
                pending.push(path);
            } else if kind.is_file()
                && matches!(
                    path.extension().and_then(|ext| ext.to_str()),
                    Some("zy" | "zyi" | "zydeco")
                )
            {
                sources.push(path);
            }
        }
    }
    sources.sort();
    let mut bundle = String::from("&[\n");
    for path in sources {
        let name = path.strip_prefix(&root).unwrap();
        bundle.push_str(&format!("    ({name:?}, include_str!({path:?})),\n"));
    }
    bundle.push(']');
    fs::write(PathBuf::from(env::var_os("OUT_DIR").unwrap()).join("stdlib.rs"), bundle)
}
