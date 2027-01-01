use calibre_mir::MirBackend;
use clap::{Args as ClapArgs, Parser, Subcommand, ValueEnum};
use std::path::PathBuf;

#[derive(Parser, Debug)]
#[command(version, about, long_about = None)]
pub struct Args {
    #[arg(long, default_value_t = false)]
    pub flamegraph: bool,
    #[arg(long, default_value = "error")]
    pub log: String,
    #[arg(long)]
    pub log_file: Option<PathBuf>,
    #[arg(long, default_value_t = false)]
    pub backtrace: bool,
    #[command(subcommand)]
    pub command: Option<Commands>,
}

#[derive(Debug, Default, Clone, Parser, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
pub enum BuildOutputType {
    Binary,
    #[default]
    Object,
}

#[derive(Debug, Default, Clone, Parser, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
pub enum Verbosity {
    All,
    Ast,
    Mir,
    Lir,
    Byte,
    Asm,
    #[default]
    None,
}

impl Verbosity {
    pub fn is_level(&self, other: &Verbosity) -> bool {
        matches!(self, Verbosity::All) || self == other
    }
}

#[derive(Debug, Default, Clone, Parser, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
pub enum Backend {
    #[default]
    Interpreter,
    Jit,
    Aot,
}

impl From<Backend> for MirBackend {
    fn from(value: Backend) -> Self {
        match value {
            Backend::Interpreter => MirBackend::Interpreter,
            Backend::Jit => MirBackend::Jit,
            Backend::Aot => MirBackend::Aot,
        }
    }
}

#[derive(Debug, Default, Clone, Copy, Parser, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
pub enum Lto {
    Off,
    Thin,
    #[default]
    Max,
}

#[derive(ClapArgs, Debug, Clone)]
pub struct BuildArgs {
    pub paths: Vec<String>,
    #[arg(short, long)]
    pub example: Option<String>,
    #[arg(long)]
    pub verbosity: Option<Verbosity>,
    #[arg(long)]
    pub no_std: Option<bool>,
    #[arg(long, default_value_t = false)]
    pub no_type_check: bool,
    #[arg(long, default_value_t = false)]
    pub no_cache: bool,
    #[arg(long, default_value_t = false)]
    pub sequential: bool,
    #[arg(long, default_value_t = false)]
    pub time: bool,
    #[arg(long, default_value_t = false)]
    pub readable: bool,
    #[arg(long)]
    pub output_type: Option<BuildOutputType>,
    #[arg(long)]
    pub out: Option<String>,
    #[arg(long, default_value = "max")]
    pub lto: Lto,
}

#[derive(Subcommand, Debug)]
pub enum Commands {
    Get {
        #[arg(short, long)]
        git: Option<String>,
        #[arg(short, long)]
        path: Option<String>,
        #[arg(short, long = "ref")]
        reference: Option<String>,
        #[arg(long, default_value_t = false)]
        all: bool,
    },
    Check {
        paths: Vec<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(long)]
        verbosity: Option<Verbosity>,
        #[arg(long, default_value_t = false)]
        sequential: bool,
        #[arg(long, default_value_t = false)]
        time: bool,
        #[arg(long)]
        no_std: Option<bool>,
    },
    New {
        path: Option<String>,
        #[arg(long, default_value_t = false)]
        no_std: bool,
    },
    Run {
        paths: Vec<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(long)]
        verbosity: Option<Verbosity>,
        #[arg(long)]
        backend: Option<Backend>,
        #[arg(long, default_value_t = false)]
        no_cache: bool,
        #[arg(long, default_value_t = false)]
        sequential: bool,
        #[arg(long, default_value_t = false)]
        time: bool,
        #[arg(long)]
        no_std: Option<bool>,
        #[arg(long, default_value_t = false)]
        no_type_check: bool,
        #[arg(long, default_value_t = false)]
        readable: bool,
        #[arg(long, default_value_t = false)]
        watch: bool,
        #[arg(long, default_value_t = false)]
        race: bool,
        #[arg(long, default_value_t = false)]
        profile: bool,
        #[arg(long)]
        profile_output: Option<PathBuf>,
        #[arg(last = true)]
        program_args: Vec<String>,
    },
    Debug {
        path: Option<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(last = true)]
        program_args: Vec<String>,
        #[arg(long)]
        no_std: Option<bool>,
        #[arg(long, default_value_t = false)]
        no_type_check: bool,
        #[arg(long, default_value_t = false)]
        stop_on_entry: bool,
    },
    Clear,
    Test {
        path: Option<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(short, long, default_value_t = false)]
        recursive: bool,
        #[arg(short, long, default_value_t = false)]
        verbose: bool,
        #[arg(long)]
        tests: Vec<String>,
        #[arg(long)]
        suites: Vec<String>,
        #[arg(long, default_value_t = false)]
        race: bool,
        #[arg(long, default_value_t = false)]
        profile: bool,
        #[arg(long)]
        profile_output: Option<PathBuf>,
    },
    Bench {
        path: Option<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(short, long, default_value_t = false)]
        recursive: bool,
        #[arg(short, long, default_value_t = false)]
        verbose: bool,
        #[arg(long, default_value_t = 3)]
        warmup: usize,
        #[arg(long, default_value_t = 8)]
        min_runs: usize,
        #[arg(long, default_value_t = 200)]
        max_runs: usize,
        #[arg(long, default_value_t = 300)]
        time_limit_ms: u64,
        #[arg(long)]
        benchmarks: Vec<String>,
        #[arg(long)]
        suites: Vec<String>,
        #[arg(long, default_value_t = false)]
        no_type_check: bool,
        #[arg(long, default_value_t = false)]
        profile: bool,
        #[arg(long)]
        profile_output: Option<PathBuf>,
    },
    Package {
        paths: Vec<String>,
        #[arg(short, long)]
        example: Option<String>,
        #[arg(long)]
        verbosity: Option<Verbosity>,
        #[arg(long)]
        no_std: Option<bool>,
        #[arg(long)]
        out: Option<String>,
        #[arg(long, default_value_t = false)]
        sequential: bool,
        #[arg(long, default_value_t = false)]
        readable: bool,
    },
    Build {
        #[command(flatten)]
        args: BuildArgs,
    },
    Install {
        #[command(flatten)]
        args: BuildArgs,
    },
    #[command(external_subcommand)]
    External(Vec<String>),
}
