# Hazel Menhir Parser
> This directory contains a Menhir parser for textual Hazel `Exp` syntax and a utility to convert the Menhir AST to post-elaboration `Exp`. This is used for Hazel elaborator unit tests
* The Menhir parser is located in the `Parser.mly` file
* The ocamllex lexer can be found in `Lexer.mll`
* `Interface.re` contains functions to interface with the parser and parse text into an `AST` structure
* The parser's AST is defined in `AST.re`
* `Conversion.re` contains utility functions to convert the `AST` structure into the Hazel post-elaboration `Exp` structure
* Examples of the textual syntax can be found in the `Exp` module of the `TermBase.re` file
* The parser reads a text as the editor does, or gives up, and the editor's own parser takes over (`FastParse`). `Test_ParserAgreement` holds it to that on random texts
* The grammar has no conflicts, and the build fails on one (`--strict` in `dune`), with the number of states that have one. `menhir --no-code-generation --explain --base /tmp/Parser src/menhirParser/Parser.mly` explains each in `/tmp/Parser.conflicts`
