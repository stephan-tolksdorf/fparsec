/// A GraphQL-like query language. Like many grammars it combines single char parsers (skipMany, manyChars, skipManyTill,
/// skipAnyOf, noneOf) instead of using the specialized char sequence parsers.
module FParsec.Benchmarks.Grammars.Query

open FParsec

type Value =
    | Null
    | Bool of bool
    | Int of int64
    | Text of string
    | Enum of string
    | Variable of string
    | List of Value list
    | Object of (string * Value) list

type Selection =
    | Field of alias: string option * name: string * arguments: (string * Value) list * selections: Selection list
    | Spread of string

type Type =
    | Named of string
    | ListOf of Type
    | NonNull of Type

type Operation =
    { Name: string option
      Variables: (string * Type * Value option) list
      Selections: Selection list }

/// Everything that may separate two tokens.
let private trivia : Parser<unit, unit> =
    let lineComment = skipChar '#' >>. skipManyTill anyChar (skipNewline <|> eof)
    skipMany (choice [ skipAnyOf " \t"; skipNewline; skipChar ','; lineComment ] <?> "whitespace or comment")

let private token p = p .>> trivia
let private symbol c = token (skipChar c)

let private isNameStart c = isAsciiLetter c || c = '_'
let private isNameContinue c = isAsciiLetter c || isDigit c || c = '_'
let private name : Parser<string, unit> = many1Satisfy2 isNameStart isNameContinue |> token <?> "name"
let private keyword s = attempt (skipString s .>> notFollowedBy (satisfy isNameContinue)) |> token

let private text =
    let quote = skipChar '"'
    let escape = skipChar '\\' >>. anyChar |>> function 'n' -> '\n' | 'r' -> '\r' | 't' -> '\t' | c -> c
    between quote quote (manyChars (noneOf "\"\\\n" <|> escape)) |> token

let private value, private valueRef = createParserForwardedToRef<Value, unit> ()

let private pair = name .>> symbol ':' .>>. value

valueRef.Value <-
    choice [
        skipChar '$' >>. name |>> Variable <?> "variable"
        token pint64 |>> Int <?> "integer"
        text |>> Text <?> "string"
        keyword "true" >>% Bool true
        keyword "false" >>% Bool false
        keyword "null" >>% Null
        name |>> Enum <?> "enum"
        between (symbol '[') (symbol ']') (many value) |>> List <?> "list"
        between (symbol '{') (symbol '}') (many pair) |>> Object <?> "object"
    ]

let private typ, private typRef = createParserForwardedToRef<Type, unit> ()

typRef.Value <-
    (name |>> Named <|> (between (symbol '[') (symbol ']') typ |>> ListOf)) .>>. opt (symbol '!')
    |>> function t, Some _ -> NonNull t | t, None -> t

let private arguments = between (symbol '(') (symbol ')') (many1 pair) <?> "arguments"

let private selection, private selectionRef = createParserForwardedToRef<Selection, unit> ()
let private selections = between (symbol '{') (symbol '}') (many1 selection) <?> "selection set"

let private orEmpty p = opt p |>> Option.defaultValue []

selectionRef.Value <-
    choice [
        token (skipString "...") >>. name |>> Spread <?> "fragment"
        pipe4 (opt (attempt (name .>> symbol ':'))) name (orEmpty arguments) (orEmpty selections)
            (fun alias name arguments selections -> Field(alias, name, arguments, selections)) <?> "field"
    ]

let private operation =
    let variable =
        pipe3 (skipChar '$' >>. name .>> symbol ':') typ (opt (symbol '=' >>. value)) (fun name typ value -> name, typ, value)
    pipe3 (keyword "query" >>. opt name) (orEmpty (between (symbol '(') (symbol ')') (many1 variable))) selections
        (fun name variables selections -> { Name = name; Variables = variables; Selections = selections })

let parser : Parser<Operation list, unit> = trivia >>. many operation .>> eof
