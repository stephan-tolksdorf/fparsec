namespace FParsec.Benchmarks

open System
open System.IO
open System.Text
open BenchmarkDotNet.Attributes
open FParsec

/// The char sequence methods of CharStream, without any combinators around them.
[<MemoryDiagnoser>]
type CharStreamBenchmarks() =

    let textLinesCRLF = Inputs.withCRLF Inputs.textLines
    let blockCommentsCRLF = Inputs.withCRLF Inputs.blockComments
    let utf8 = Encoding.UTF8.GetBytes(String.Join("", Array.replicate 8 Inputs.textLines))

    let streamOf (text: string) = new CharStream<unit>(text, 0, text.Length)

    let isNotX = fun c -> c <> '\u2028'

    /// Runs `step` until the end of the stream and returns the final line, which every step has to keep up to date.
    let untilEnd (text: string) (step: CharStream<unit> -> unit) =
        use stream = streamOf text
        while not stream.IsEndOfStream do
            step stream
        stream.Line

    let readBlockComments text =
        text
        |> untilEnd
        <| fun stream ->
            let mutable comment = null
            stream.SkipCharsOrNewlinesUntilString("*/", Int32.MaxValue, true, &comment) |> ignore
            stream.Skip 2

    [<Benchmark>]
    member _.SkipWhitespace() =
        Inputs.indentedLines
        |> untilEnd
        <| fun stream ->
            stream.SkipWhitespace() |> ignore
            stream.Skip()

    [<Benchmark>]
    member _.SkipRestOfLine() = Inputs.textLines |> untilEnd <| fun stream -> stream.SkipRestOfLine true

    [<Benchmark>]
    member _.ReadRestOfLine() = Inputs.textLines |> untilEnd <| fun stream -> stream.ReadRestOfLine true |> ignore

    [<Benchmark>]
    member _.SkipBlockComment() =
        Inputs.blockComments
        |> untilEnd
        <| fun stream ->
            let mutable found = false
            stream.SkipCharsOrNewlinesUntilString("*/", Int32.MaxValue, &found) |> ignore
            stream.Skip 2

    [<Benchmark>]
    member _.ReadBlockComment() = readBlockComments Inputs.blockComments

    [<Benchmark>]
    member _.ReadBlockCommentCRLF() = readBlockComments blockCommentsCRLF

    [<Benchmark>]
    member _.ReadChars100() =
        Inputs.textLines |> untilEnd <| fun stream -> stream.ReadCharsOrNewlines(100, true) |> ignore

    [<Benchmark>]
    member _.ReadCharsWhileCRLF() =
        textLinesCRLF |> untilEnd <| fun stream -> stream.ReadCharsOrNewlinesWhile(isNotX, true) |> ignore

    [<Benchmark>]
    member _.NormalizeNewlinesCRLF() = Text.NormalizeNewlines(textLinesCRLF)

    /// Low-Trust decodes the whole stream on construction. Big Data initially reads only the first block.
    [<Benchmark>]
    member _.ConstructUtf8Stream() =
        use bytes = new MemoryStream(utf8, false)
        use stream = new CharStream<unit>(bytes, Encoding.UTF8)
        stream.IndexOfLastCharPlus1

    /// Force decoding of every block without scanning for line endings.
    [<Benchmark>]
    member _.ReadUtf8StreamToEnd() =
        use bytes = new MemoryStream(utf8, false)
        use stream = new CharStream<unit>(bytes, Encoding.UTF8)
        stream.Skip(Int32.MaxValue)
        stream.Index
