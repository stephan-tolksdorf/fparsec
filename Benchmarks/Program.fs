/// Compares the FParsec build of this checkout with other builds, by default with the last released one.
///
///   dotnet run -c Release --project Benchmarks
///   dotnet run -c Release --project Benchmarks -- --filter *Json* *Script*
///   dotnet run -c Release --project Benchmarks -- --versions 1.1.1 2.0.0-beta2 local local-bigdata
///
/// The first version is the baseline. See Directory.Build.props for the values that --versions accepts.
///
/// While working on the code it is faster to measure only the build that this program was compiled with:
///
///   dotnet run -c Release --project Benchmarks -- --in-process --filter *Json*
///
/// All other options are passed on to BenchmarkDotNet.
module FParsec.Benchmarks.Program

open System
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Jobs
open BenchmarkDotNet.Running
open BenchmarkDotNet.Toolchains.InProcess.Emit
open Perfolizer.Horology

let private defaultVersions = [ "2.0.0-beta2"; "local" ]

/// Splits the args into the values of --versions and the args for BenchmarkDotNet.
let private parseArgs (args: string list) =
    match List.tryFindIndex ((=) "--versions") args with
    | None -> defaultVersions, args
    | Some i ->
        let before, after = List.splitAt i args
        let versions = after.Tail |> List.takeWhile (fun arg -> not (arg.StartsWith '-'))
        versions, before @ List.skip versions.Length after.Tail

let private baseJob =
    // Five warm-up iterations are enough for the tiered JIT compiler to reach the final code of the parsers.
    Job.Default
        .WithLaunchCount(1)
        .WithWarmupCount(5)
        .WithIterationCount(12)
        .WithIterationTime(TimeInterval.FromMilliseconds 100.)

let private versionJob isBaseline version =
    let job =
        baseJob
            .WithId(version)
            .WithBaseline(isBaseline)
            .WithArguments([| MsBuildArgument $"/p:FParsecVersion={version}" |])
    // The configuration selects the edition, see the Directory.Build.props in the root folder.
    if version = "local" then job.WithCustomBuildConfiguration "Release-LowTrust" else job

[<EntryPoint>]
let main args =
    let inProcess = Array.contains "--in-process" args
    let versions, benchmarkArgs = args |> List.ofArray |> List.filter ((<>) "--in-process") |> parseArgs
    let benchmarkArgs = if benchmarkArgs.IsEmpty then [ "--filter"; "*" ] else benchmarkArgs
    let jobs =
        if inProcess then [| baseJob.WithToolchain InProcessEmitToolchain.Instance |]
        else [| for i, version in List.indexed versions -> versionJob (i = 0) version |]
    let config =
        ManualConfig
            .Create(DefaultConfig.Instance)
            .AddJob(jobs)
            // The builds of the versions share the intermediate folders of the FParsec projects.
            .WithOptions(ConfigOptions.DisableParallelBuild)
            .HideColumns("Arguments", "BuildConfiguration")
    let summaries =
        BenchmarkSwitcher
            .FromAssembly(Reflection.Assembly.GetExecutingAssembly())
            .Run(Array.ofList benchmarkArgs, config)
    if Seq.isEmpty summaries || summaries |> Seq.exists _.HasCriticalValidationErrors then 1 else 0
