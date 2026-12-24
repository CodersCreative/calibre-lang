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
        self.args.to_build(Some(calibre_bin_dir()?))?
            .execute()
            .await
    }
}
