pub mod build_script;
pub mod embedded;
pub mod standalone;

#[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
pub mod packaging;
