namespace FParsec.Benchmarks

open BenchmarkDotNet.Attributes
open FParsec
open FParsec.Benchmarks.Grammars

/// Complete grammars. These numbers are what an application notices.
[<MemoryDiagnoser>]
type GrammarBenchmarks() =

    let parse (parser: Parser<'a, unit>) text =
        match run parser text with
        | Success(result, _, _) -> result
        | Failure(message, _, _) -> failwith message

    /// The JSON parser from the FParsec tutorial.
    [<Benchmark>]
    member _.Json() = parse Parser.json Inputs.json

    /// Statements, operator expressions, comments, indentation.
    [<Benchmark>]
    member _.Script() = parse Script.parser Inputs.script

    /// A GraphQL-like language that is built from single char parsers.
    [<Benchmark>]
    member _.Query() = parse Query.parser Inputs.query
