# FParsec

FParsec is a [parser combinator](https://en.wikipedia.org/wiki/Parser_combinator) library for [F#](http://fsharp.org/).

With FParsec you can implement [recursive‐descent](https://en.wikipedia.org/wiki/Recursive_descent_parser) text parsers for [formal grammars](https://en.wikipedia.org/wiki/Formal_grammar).

FParsec’s features include:
- support for context‐sensitive, infinite look‐ahead grammars,
- automatically generated, highly readable error messages,
- Unicode support,
- an embeddable, runtime‐configurable [operator‐precedence parser](https://en.wikipedia.org/wiki/Operator-precedence_parser) component,
- a simple, efficient and easily extensible API,
- an implementation thoroughly optimized for performance,
- comprehensive documentation,
- a permissive open source license.

## Editions

We recommend the Low-Trust edition, available as the [FParsec NuGet package](https://www.nuget.org/packages/FParsec). It reads the entire input into memory before parsing.

The Big Data Edition is currently unsupported on modern .NET. We plan to rework its stream buffering and decoding code to support [arbitrary backtracking on large input streams](https://github.com/stephan-tolksdorf/fparsec/issues/95). In the meantime, the source is available for development and testing.

## Documentation

- [FParsec vs alternatives](http://www.quanttec.com/fparsec/about/fparsec-vs-alternatives.html)
- [NuGet packages and building FParsec from source](http://www.quanttec.com/fparsec/download-and-installation.html)
- [Tutorial](http://www.quanttec.com/fparsec/tutorial.html)
- [User's guide](http://www.quanttec.com/fparsec/users-guide/)
- [Parser quick reference](http://www.quanttec.com/fparsec/reference/parser-overview.html)
- [Reference](http://www.quanttec.com/fparsec/reference/)

## License

- *Code*: 2-clause BSD license ("Simplified BSD License")
- *Data*: FParsec includes some data derived from the Unicode Character Database which is distributed under the [Unicode, Inc. License Agreement](http://www.unicode.org/copyright.html#Exhibit1).
- *Documentation*: Creative Commons Attribution‐NonCommercial 3.0 Unported License

See the [www.quanttec.com/fparsec/license.html](http://www.quanttec.com/fparsec/license.html) for more details.

