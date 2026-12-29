/// By default, compare 2.0.0-beta2 (.NET Standard 2.1) with this checkout's .NET 10 Low-Trust build.
/// The first version is the baseline. See Directory.Build.props for the available versions.
///
///   dotnet run -c Release --project Benchmarks
///   dotnet run -c Release --project Benchmarks -- --versions 1.1.1 2.0.0-beta2 local local-bigdata
///   dotnet run -c Release --project Benchmarks -- --quick --filter "*Json*" "*Script*"
///
/// --quick shortens each job. --in-process runs only the current build with the same short settings.
/// Other options go to BenchmarkDotNet. Use --filter "*" with --join to avoid a prompt.
/// --job and --runtimes add separate jobs using the default local build.
module FParsec.Benchmarks.Program

open System
open BenchmarkDotNet.Configs
open BenchmarkDotNet.Jobs
open BenchmarkDotNet.Reports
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

let private quickJob =
    Job.Default
        .WithLaunchCount(1)
        .WithWarmupCount(5)
        .WithIterationCount(12)
        .WithIterationTime(TimeInterval.FromMilliseconds 100.)

let private versionJob (baseJob: Job) isBaseline version =
    let job =
        baseJob
            .WithId(version)
            .WithBaseline(isBaseline)
            .WithArguments([| MsBuildArgument $"/p:FParsecVersion={version}" |])
    // The configuration selects the edition, see the Directory.Build.props in the root folder.
    if version = "local" then job.WithCustomBuildConfiguration "Release-LowTrust" else job

let private succeeded (summary: Summary) =
    not summary.HasCriticalValidationErrors
    && not summary.Reports.IsEmpty
    && (summary.Reports |> Seq.forall _.Success)

let private run inProcess quick versions benchmarkArgs =
    let args = if List.isEmpty benchmarkArgs then [| "--filter"; "*" |] else Array.ofList benchmarkArgs
    let baseJob = if inProcess || quick then quickJob else Job.Default
    let jobs =
        if inProcess then [| baseJob.WithToolchain InProcessEmitToolchain.Instance |]
        else [| for i, version in List.indexed versions -> versionJob baseJob (i = 0) version |]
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
            .Run(args, config)
        |> Seq.toArray
    if summaries.Length > 0 then
        if Array.forall succeeded summaries then 0 else 1
    else
        // Informational commands produce no benchmark summaries.
        match benchmarkArgs with
        | [ "--help" ] | [ "--version" ] | [ "--info" ]
        | [ "--list"; ("flat" | "tree") ]
        | "--list" :: ("flat" | "tree") :: ("--filter" | "-f") :: _ -> 0
        | ("--filter" | "-f") :: filters when List.contains "--list" filters -> 0
        | _ -> 1

[<EntryPoint>]
let main args =
    let isInProcess arg = arg = "--in-process" || arg = "--inProcess" || arg = "-i"
    let versions, remaining = parseArgs (Array.toList args)
    let inProcess = List.exists isInProcess remaining
    let quick = List.contains "--quick" remaining
    let benchmarkArgs = remaining |> List.filter (fun arg -> arg <> "--quick" && not (isInProcess arg))
    if versions.IsEmpty then
        eprintfn "--versions requires at least one version."
        1
    elif inProcess && Array.contains "--versions" args then
        eprintfn "--in-process runs the current build and cannot be combined with --versions."
        1
    else run inProcess quick versions benchmarkArgs
