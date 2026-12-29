namespace FParsec.Benchmarks

open BenchmarkDotNet.Attributes
open FParsec

/// Single parsers from CharParsers and Primitives, each applied a few thousand times to typical short inputs.
[<MemoryDiagnoser>]
type ParserBenchmarks() =

    let parse (parser: Parser<'a, unit>) text =
        match run (parser .>> eof) text with
        | Success(result, _, _) -> result
        | Failure(message, _, _) -> failwith message

    let space : Parser<unit, unit> = skipChar ' '
    let comma : Parser<unit, unit> = skipChar ','

    let keyword = skipMany (choice (Inputs.keywords |> Array.map skipString) .>> space)
    let keywordCI = skipMany (choice (Inputs.keywords |> Array.map skipStringCI) .>> space)

    let isStart c = isAsciiLetter c || c = '_'
    let isContinue c = isAsciiLetter c || isDigit c || c = '_'
    let asciiIdentifiers : Parser<unit, unit> = skipSepBy (many1Satisfy2 isStart isContinue) space
    let unicodeIdentifiers : Parser<unit, unit> =
        skipSepBy (identifier (IdentifierOptions(isAsciiIdStart = isStart, isAsciiIdContinue = isContinue))) space
    let regexIdentifiers : Parser<unit, unit> = skipSepBy (regex "[A-Za-z_][A-Za-z0-9_]*") space

    let quote : Parser<unit, unit> = skipChar '"'
    let stringsWithSatisfy = skipMany (between quote quote (manySatisfy (fun c -> c <> '"' && c <> '\\')))
    let stringsWithIsNoneOf = skipMany (between quote quote (manySatisfy (isNoneOf "\"\\")))
    let stringsWithManyChars = skipMany (between quote quote (manyChars (noneOf "\"\\")))

    let integers : Parser<int list, unit> = sepBy pint32 comma
    let floats : Parser<float list, unit> = sepBy pfloat comma
    let chars : Parser<char list, unit> = many anyChar

    [<Benchmark>]
    member _.Keyword() = parse keyword Inputs.keywordSequence

    [<Benchmark>]
    member _.KeywordCI() = parse keywordCI Inputs.keywordSequence

    [<Benchmark>]
    member _.AsciiIdentifier() = parse asciiIdentifiers Inputs.identifiers

    [<Benchmark>]
    member _.UnicodeIdentifierOnAscii() = parse unicodeIdentifiers Inputs.identifiers

    [<Benchmark>]
    member _.RegexIdentifier() = parse regexIdentifiers Inputs.identifiers

    [<Benchmark>]
    member _.QuotedString_Lambda() = parse stringsWithSatisfy Inputs.quotedStrings

    [<Benchmark>]
    member _.QuotedString_IsNoneOf() = parse stringsWithIsNoneOf Inputs.quotedStrings

    [<Benchmark>]
    member _.QuotedString_ManyChars() = parse stringsWithManyChars Inputs.quotedStrings

    [<Benchmark>]
    member _.Int32List() = parse integers Inputs.mostlyPositiveIntegers

    [<Benchmark>]
    member _.FloatList() = parse floats Inputs.floats

    [<Benchmark>]
    member _.CharList() = parse chars Inputs.identifiers

    /// The cost of running a parser at all.
    [<Benchmark>]
    member _.RunOnTinyInput() = run comma ","
