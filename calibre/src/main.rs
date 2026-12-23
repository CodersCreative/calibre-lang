use crate::commands::{
    bench::BenchmarksBuilder, build::BuildBuilder, check::CheckBuilder, clear::Clear,
    debug::DebugBuilder, get::GetBuilder, new::NewBuilder, package::PackageBuilder, repl::Repl,
    run::RunBuilder, test::TestingBuilder,
};
use clap::Parser;
use cli::{Args, Commands};
use std::error::Error;
use std::path::PathBuf;
use std::str::FromStr;
use tracing::info;
use tracing_flame::FlameLayer;
use tracing_subscriber::{EnvFilter, Registry, fmt, layer::SubscriberExt};

mod cli;
mod commands;
#[cfg(not(target_arch = "wasm32"))]
mod runtime;

#[cfg(not(target_arch = "wasm32"))]
#[global_allocator]
static GLOBAL: mimalloc::MiMalloc = mimalloc::MiMalloc;

fn main() -> Result<(), Box<dyn Error>> {
    let args = Args::parse();

    let (_guard, _flame_guard) = if let Some(path) = args.log_file {
        let file_appender = tracing_appender::rolling::never(
            path.parent()
                .map(|x: &std::path::Path| x.to_path_buf())
                .unwrap_or(PathBuf::from(".")),
            path.file_name()
                .map(|x: &std::ffi::OsStr| x.to_string_lossy().to_string())
                .unwrap_or(String::from("calibre.log")),
        );

        let (non_blocking, guard) = tracing_appender::non_blocking(file_appender);

        let fmt_layer = fmt::Layer::default()
            .with_ansi(false)
            .pretty()
            .with_writer(non_blocking);

        let filter_layer = EnvFilter::from_str(&args.log)?;

        (
            Some(guard),
            if args.flamegraph {
                let (flame_layer, flame_guard) = FlameLayer::with_file("./tracing.folded")?;
                let subscriber = Registry::default()
                    .with(fmt_layer)
                    .with(flame_layer)
                    .with(filter_layer);
                tracing::subscriber::set_global_default(subscriber)?;
                Some(flame_guard)
            } else {
                let subscriber = Registry::default().with(fmt_layer).with(filter_layer);
                tracing::subscriber::set_global_default(subscriber)?;
                None
            },
        )
    } else {
        (None, None)
    };

    info!("tracing initialized");

    smol::block_on(async move {
        match args.command {
            Some(Commands::Get {
                path,
                reference,
                git,
                all,
            }) => {
                GetBuilder::default()
                    .path(path)
                    .reference(reference)
                    .git(git)
                    .all(all)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Check {
                paths,
                example,
                verbosity,
                no_std,
                sequential,
                time,
            }) => {
                CheckBuilder::default()
                    .paths(paths)
                    .example(example)
                    .verbosity(verbosity)
                    .no_std(no_std)
                    .parallel(!sequential)
                    .time(time)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::New { path, no_std }) => {
                NewBuilder::default()
                    .path(path)
                    .no_std(no_std)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Run {
                paths,
                example,
                verbosity,
                no_std,
                program_args,
                no_cache,
                sequential,
                no_type_check,
                readable,
                watch,
                time,
                profile,
                profile_output,
                backend,
            }) => {
                RunBuilder::default()
                    .paths(paths)
                    .example(example)
                    .verbosity(verbosity)
                    .no_std(no_std)
                    .program_args(program_args)
                    .cache_enabled(!no_cache)
                    .parallel(!sequential)
                    .type_check(!no_type_check)
                    .readable(readable)
                    .watch(watch)
                    .time(time)
                    .backend(backend)
                    .profiling(profile)
                    .profiling_output(profile_output)
                    .backtrace(args.backtrace)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Debug {
                path,
                example,
                program_args,
                no_std,
                no_type_check,
                stop_on_entry,
            }) => {
                DebugBuilder::default()
                    .path(path)
                    .example(example)
                    .program_args(program_args)
                    .no_std(no_std)
                    .no_type_check(no_type_check)
                    .stop_on_entry(stop_on_entry)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Clear) => Clear::default().execute(),
            Some(Commands::Test {
                path,
                example,
                recursive,
                verbose,
                tests,
                suites,
                profile,
                profile_output,
            }) => {
                TestingBuilder::default()
                    .wanted(&tests)
                    .suites(&suites)
                    .path(path)
                    .example(example)
                    .recursive(recursive)
                    .verbose(verbose)
                    .profiling(profile)
                    .profiling_output(profile_output)
                    .backtrace(args.backtrace)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Bench {
                path,
                example,
                recursive,
                verbose,
                warmup,
                min_runs,
                max_runs,
                time_limit_ms,
                benchmarks,
                suites,
                no_type_check,
                profile,
                profile_output,
            }) => {
                BenchmarksBuilder::default()
                    .wanted(&benchmarks)
                    .suites(&suites)
                    .path(path)
                    .example(example)
                    .recursive(recursive)
                    .warmup(warmup)
                    .min_runs(min_runs)
                    .max_runs(max_runs)
                    .time_limit_ms(time_limit_ms)
                    .verbose(verbose)
                    .type_check(!no_type_check)
                    .profiling(profile)
                    .profiling_output(profile_output)
                    .backtrace(args.backtrace)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Package {
                paths,
                example,
                verbosity,
                no_std,
                out,
                sequential,
                readable,
            }) => {
                PackageBuilder::default()
                    .paths(paths)
                    .example(example)
                    .verbosity(verbosity)
                    .no_std(no_std)
                    .out(out)
                    .parallel(!sequential)
                    .readable(readable)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::Build {
                paths,
                example,
                verbosity,
                no_std,
                out,
                no_cache,
                sequential,
                no_type_check,
                readable,
                time,
                output_type,
            }) => {
                BuildBuilder::default()
                    .paths(paths)
                    .example(example)
                    .verbosity(verbosity)
                    .no_std(no_std)
                    .out(out)
                    .cache_enabled(!no_cache)
                    .parallel(!sequential)
                    .type_check(!no_type_check)
                    .readable(readable)
                    .time(time)
                    .output_type(output_type)
                    .build()?
                    .execute()
                    .await
            }
            Some(Commands::External(cmd)) => commands::utils::run_external_subcommand(&cmd),
            None => Repl::default().execute().await,
        }
    })
}
