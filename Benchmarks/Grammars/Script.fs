/// A small C-like language. The grammar is written the way the FParsec user's guide recommends:
/// comments, whitespace, names and strings are parsed with the specialised char sequence parsers.
module FParsec.Benchmarks.Grammars.Script

open System
open System.Collections.Generic
open FParsec

type Expr =
    | Number of float
    | Text of string
    | Name of string
    | Call of string * Expr list
    | Unary of string * Expr
    | Binary of string * Expr * Expr

type Statement =
    | Let of string * Expr
    | Assign of string * Expr
    | If of Expr * Statement list * Statement list
    | While of Expr * Statement list
    | Return of Expr
    | Eval of Expr

type Function = { Name: string; Parameters: string list; Body: Statement list }

let private lineComment : Parser<unit, unit> = skipString "//" >>. skipRestOfLine true
let private blockComment : Parser<unit, unit> = skipString "/*" >>. skipCharsTillString "*/" true Int32.MaxValue
let private ws = skipMany (spaces1 <|> lineComment <|> blockComment)

let private symbol s = skipString s >>. ws
let private isNameStart c = isAsciiLetter c || c = '_'
let private isNameContinue c = isAsciiLetter c || isDigit c || c = '_'
let private keyword s = attempt (skipString s >>. notFollowedBy (satisfy isNameContinue)) >>. ws

let private keywords = HashSet<string>([ "let"; "if"; "else"; "while"; "return"; "fn" ])

let private name : Parser<string, unit> =
    let anyName = many1Satisfy2L isNameStart isNameContinue "name"
    let error = expected "name"
    fun stream ->
        let state = stream.State
        let reply = anyName stream
        if reply.Status <> Ok || not (keywords.Contains reply.Result) then reply
        else
            stream.BacktrackTo state
            Reply(Error, error)

let private text =
    let normal = manySatisfy (isNoneOf "\"\\")
    let escape = skipChar '\\' >>. (anyOf "\"\\nrt" |>> function 'n' -> "\n" | 'r' -> "\r" | 't' -> "\t" | c -> string c)
    between (skipChar '"') (skipChar '"') (stringsSepBy normal escape)

let private expr, private operators =
    let opp = OperatorPrecedenceParser<Expr, unit, unit>()
    let expr = opp.ExpressionParser
    let arguments = between (symbol "(") (symbol ")") (sepBy expr (symbol ","))
    let nameOrCall =
        name .>> ws .>>. opt arguments
        |>> function
            | name, Some arguments -> Call(name, arguments)
            | name, None -> Name name
    opp.TermParser <-
        choice [
            pfloat .>> ws |>> Number
            text .>> ws |>> Text
            nameOrCall
            between (symbol "(") (symbol ")") expr
        ]
    for op, precedence in
        [ "||", 1; "&&", 2; "==", 3; "!=", 3; "<=", 4; ">=", 4; "<", 4; ">", 4; "+", 5; "-", 5; "*", 6; "/", 6; "%", 6 ] do
        opp.AddOperator(InfixOperator(op, ws, precedence, Associativity.Left, fun x y -> Binary(op, x, y)))
    for op in [ "-"; "!" ] do
        opp.AddOperator(PrefixOperator(op, ws, 7, true, fun x -> Unary(op, x)))
    expr, opp

let private statement, private statementRef = createParserForwardedToRef<Statement, unit> ()
let private block = between (symbol "{") (symbol "}") (many statement)

statementRef.Value <-
    choice [
        keyword "let" >>. (name .>> ws) .>> symbol "=" .>>. expr .>> symbol ";" |>> Let
        pipe3 (keyword "if" >>. expr) block (opt (keyword "else" >>. block) |>> Option.defaultValue []) (fun c t e -> If(c, t, e))
        keyword "while" >>. expr .>>. block |>> While
        keyword "return" >>. expr .>> symbol ";" |>> Return
        attempt (name .>> ws .>> (skipChar '=' >>. notFollowedBy (skipChar '='))) .>> ws .>>. expr .>> symbol ";" |>> Assign
        expr .>> symbol ";" |>> Eval
    ]

let private functionDefinition =
    pipe3
        (keyword "fn" >>. name .>> ws)
        (between (symbol "(") (symbol ")") (sepBy (name .>> ws) (symbol ",")))
        block
        (fun name parameters body -> { Name = name; Parameters = parameters; Body = body })

let parser : Parser<Function list, unit> = ws >>. many functionDefinition .>> eof
