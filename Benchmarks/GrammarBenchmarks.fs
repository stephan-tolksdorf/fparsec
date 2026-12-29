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

    /// Generate and merge the errors for a missing JSON value without formatting them.
    [<Benchmark>]
    member _.InvalidJson() =
        let text = """{"items": [1, 2, ]}"""
        let reply = CharStream.ParseString(text, 0, text.Length, Parser.json, (), "")
        if reply.Status <> ReplyStatus.Error then
            failwith "Expected a JSON parse error."
        reply.Error

    /// Statements, operator expressions, comments, indentation.
    [<Benchmark>]
    member _.Script() = parse Script.parser Inputs.script

    /// A GraphQL-like language that is built from single char parsers.
    [<Benchmark>]
    member _.Query() = parse Query.parser Inputs.query
