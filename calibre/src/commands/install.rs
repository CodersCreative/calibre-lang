use crate::cli::BuildArgs;
use crate::commands::utils::calibre_bin_dir;
use derive_builder::Builder;
use std::error::Error;
use tracing::instrument;

#[derive(Builder, Debug)]
pub struct Install {
    args: BuildArgs,
}

impl Install {
    #[instrument]
    pub async fn execute(self) -> Result<(), Box<dyn Error>> {
        let bin_dir = calibre_bin_dir()?;
        self.args.to_build(Some(bin_dir.clone()))?.execute().await?;

        match onpath::add(&bin_dir, "calibre") {
            Ok(_) => println!("Added {} to PATH", bin_dir.display()),
            Err(e) => {
                eprintln!("Faile to add {} to PATH: {e}", bin_dir.display());
            }
        }

        Ok(())
    }
}
