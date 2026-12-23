#[cfg(feature = "ffi")]
extern crate cbindgen;
#[cfg(feature = "ffi")]
use std::env;

fn main() {
    #[cfg(feature = "ffi")]
    {
        let crate_dir =
            env::var("CARGO_MANIFEST_DIR").expect("Failed to get `$CARGO_MANIFEST_DIR`");

        cbindgen::Builder::new()
            .with_crate(crate_dir)
            .generate()
            .expect("Unable to generate bindings")
            .write_to_file("calibre_fmt.h");
    }
}
