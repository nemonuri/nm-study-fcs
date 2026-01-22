// Reference: https://fsharp.github.io/fsharp-compiler-docs/fcs/tokenizer.html

#r "nuget: FSharp.Compiler.Service, 43.10.102"

open FSharp.Compiler.Tokenization

let tokenizerPath = System.IO.Path.Combine(__SOURCE_DIRECTORY__, "test.fsx")

let sourceTok = FSharpSourceTokenizer([], Some tokenizerPath, Some "10", None)

let tokenizer = sourceTok.CreateLineTokenizer "let answer = 42"

/// Tokenize a single line of F# code
let rec tokenizeLine (tokenizer: FSharpLineTokenizer) state =
    match tokenizer.ScanToken state with
    | Some tok, state ->
        // Print token name
        printf "%s " tok.TokenName
        // Tokenize the rest, in the new state
        tokenizeLine tokenizer state
    | None, state -> state

tokenizeLine tokenizer FSharpTokenizerLexState.Initial

