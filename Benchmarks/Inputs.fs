/// Deterministic inputs, so that every run and every FParsec version parses exactly the same text.
module FParsec.Benchmarks.Inputs

open System
open System.Globalization
open System.Text

let private words =
    [| "a"; "id"; "key"; "node"; "user"; "value"; "status"; "address"; "location"; "container"
       "description"; "lastModified"; "configuration"; "authorization_code"; "maximumNumberOfRetries" |]

let private number (x: float) = x.ToString("R", CultureInfo.InvariantCulture)

let private word (rnd: Random) = words[rnd.Next words.Length]

let private sentence (rnd: Random) minWords maxWords =
    String.Join(" ", Array.init (rnd.Next(minWords, maxWords + 1)) (fun _ -> word rnd))

let withCRLF (text: string) = text.Replace("\n", "\r\n")

/// Pretty-printed JSON as returned by a typical web API.
let json =
    let rnd = Random(1)
    let sb = StringBuilder()
    let add (s: string) = sb.Append s |> ignore
    add "[\n"
    let count = 150
    for i in 1 .. count do
        let active = if rnd.Next 2 = 0 then "true" else "false"
        add "  {\n"
        add $"    \"id\": {i},\n"
        add $"    \"name\": \"{sentence rnd 1 4}\",\n"
        add $"    \"active\": {active},\n"
        add $"    \"parent\": null,\n"
        add $"    \"description\": \"{sentence rnd 4 20}\\n\\t\\\"{word rnd}\\\"\",\n"
        add $"    \"position\": [{number (rnd.NextDouble() * 180.0 - 90.0)}, {number (rnd.NextDouble() * 360.0 - 180.0)}],\n"
        add $"    \"score\": {number (Math.Round(rnd.NextDouble() * 1000.0, 2))},\n"
        add "    \"tags\": [\n"
        let tags = rnd.Next(1, 6)
        for t in 1 .. tags do
            let separator = if t < tags then "," else ""
            add $"      \"{word rnd}\"{separator}\n"
        add "    ]\n"
        add (if i < count then "  },\n" else "  }\n")
    add "]\n"
    sb.ToString()

/// Source code of the small C-like language in Grammars/Script.fs.
let script =
    let rnd = Random(2)
    let sb = StringBuilder()
    let line (indent: int) (s: string) = sb.Append(' ', 4 * indent).Append(s).Append('\n') |> ignore
    let rec expr depth =
        match rnd.Next(if depth = 0 then 3 else 7) with
        | 0 -> string (rnd.Next 1000)
        | 1 -> word rnd
        | 2 -> $"\"{sentence rnd 1 5}\""
        | 3 -> $"{word rnd}({expr (depth - 1)}, {expr (depth - 1)})"
        | 4 -> $"({expr (depth - 1)} + {number (Math.Round(rnd.NextDouble() * 10.0, 3))})"
        | 5 -> $"{expr (depth - 1)} * {expr (depth - 1)} - {word rnd}"
        | _ -> $"{expr (depth - 1)} <= {expr (depth - 1)} && !{word rnd}"
    let rec statement indent depth =
        match rnd.Next(if depth = 0 then 4 else 7) with
        | 0 -> line indent $"let {word rnd} = {expr 2};"
        | 1 -> line indent $"{word rnd} = {expr 1}; // {sentence rnd 3 10}"
        | 2 -> line indent $"{word rnd}({expr 1}, {expr 1});"
        | 3 ->
            line indent $"// {sentence rnd 5 15}"
            line indent $"return {expr 1};"
        | 4 ->
            line indent $"if ({expr 1}) {{"
            block (indent + 1) (depth - 1)
            line indent "} else {"
            block (indent + 1) (depth - 1)
            line indent "}"
        | _ ->
            line indent $"while ({expr 1}) {{"
            block (indent + 1) (depth - 1)
            line indent "}"
    and block indent depth =
        for _ in 1 .. rnd.Next(1, 5) do
            statement indent depth
    for i in 1 .. 40 do
        line 0 "/*"
        for _ in 1 .. rnd.Next(2, 6) do
            line 0 $" * {sentence rnd 5 14}"
        line 0 " */"
        line 0 $"fn {word rnd}_{i}({word rnd}, {word rnd}) {{"
        block 1 3
        line 0 "}"
        line 0 ""
    sb.ToString()

/// Documents in the query language of Grammars/Query.fs.
let query =
    let rnd = Random(3)
    let sb = StringBuilder()
    let line (indent: int) (s: string) = sb.Append(' ', 2 * indent).Append(s).Append('\n') |> ignore
    let rec value depth =
        match rnd.Next(if depth = 0 then 5 else 7) with
        | 0 -> string (rnd.Next 100000)
        | 1 -> $"\"{sentence rnd 1 6}\""
        | 2 -> $"${word rnd}"
        | 3 -> (if rnd.Next 2 = 0 then "true" else "null")
        | 4 -> "ENUM_VALUE"
        | 5 -> $"[{value (depth - 1)}, {value (depth - 1)}]"
        | _ -> $"{{ {word rnd}: {value (depth - 1)}, {word rnd}: {value (depth - 1)} }}"
    let rec fields indent depth =
        for _ in 1 .. rnd.Next(2, 7) do
            match rnd.Next 10 with
            | 0 -> line indent $"# {sentence rnd 3 12}"
            | 1 -> line indent $"...{word rnd}"
            | 2 | 3 when depth > 0 ->
                line indent $"{word rnd}: {word rnd}({word rnd}: {value 1}, {word rnd}: {value 2}) {{"
                fields (indent + 1) (depth - 1)
                line indent "}"
            | 4 | 5 when depth > 0 ->
                line indent $"{word rnd} {{"
                fields (indent + 1) (depth - 1)
                line indent "}"
            | _ -> line indent (word rnd)
        line indent "id"
    for _ in 1 .. 25 do
        line 0 $"query {word rnd}(${word rnd}: [ID!]!, ${word rnd}: String = \"{word rnd}\") {{"
        fields 1 4
        line 0 "}"
        line 0 ""
    sb.ToString()

/// Lines of source code: indentation followed by a single 'x'.
let indentedLines =
    let rnd = Random(4)
    let sb = StringBuilder()
    for _ in 1 .. 2000 do
        sb.Append(' ', 4 * rnd.Next 8).Append("x\n") |> ignore
    sb.ToString()

/// Lines with an average length of about 55 chars.
let textLines =
    let rnd = Random(5)
    let sb = StringBuilder()
    for _ in 1 .. 2000 do
        sb.Append(sentence rnd 0 12).Append('\n') |> ignore
    sb.ToString()

/// Block comments with several lines each.
let blockComments =
    let rnd = Random(6)
    let sb = StringBuilder()
    for _ in 1 .. 200 do
        sb.Append("/*\n") |> ignore
        for _ in 1 .. rnd.Next(2, 20) do
            sb.Append(" * ").Append(sentence rnd 3 12).Append('\n') |> ignore
        sb.Append(" */") |> ignore
    sb.ToString()

/// A keyword that is a prefix of another one has to come after it, because choice takes the first match.
let keywords =
    [| "function"; "foreach_"; "for"; "finally"; "return"; "let"; "class"; "const"
       "continue"; "case"; "while"; "with_"; "if"; "import"; "interface"; "else" |]

let keywordSequence =
    let rnd = Random(7)
    String.Join(" ", Array.init 2000 (fun _ -> keywords[rnd.Next keywords.Length])) + " "

let identifiers =
    let rnd = Random(8)
    String.Join(" ", Array.init 2000 (fun _ -> word rnd))

let quotedStrings =
    let rnd = Random(9)
    String.Join("", Array.init 1000 (fun _ -> $"\"{sentence rnd 0 12}\""))

let mostlyPositiveIntegers =
    let rnd = Random(10)
    String.Join(",", Array.init 2000 (fun _ -> string (rnd.Next(-1, 1 <<< rnd.Next 31))))

let floats =
    let rnd = Random(11)
    let value _ =
        match rnd.Next 4 with
        | 0 -> number (float (rnd.Next 1000))
        | 1 -> number (Math.Round(rnd.NextDouble() * 1000.0, 2))
        | 2 -> number (rnd.NextDouble() * 360.0 - 180.0)
        | _ -> number (rnd.NextDouble() * 1e-20)
    String.Join(",", Array.init 2000 value)
