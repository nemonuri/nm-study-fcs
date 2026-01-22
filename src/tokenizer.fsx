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

let lines = """
  // Hello world
  let hello() =
     printfn "Hello world!" """.Split('\r','\n')

/// Print token names for multiple lines of code
[<TailCall>]
let rec tokenizeLines state count lines = 
  match lines with
  | line::lines ->
      // Create tokenizer & tokenize single line
      printfn "\nLine %d" count
      let tokenizer = sourceTok.CreateLineTokenizer line
      let state = tokenizeLine tokenizer state
      // Tokenize the rest using new state
      tokenizeLines state (count+1) lines
  | [] -> ()

lines
|> List.ofSeq
|> tokenizeLines FSharpTokenizerLexState.Initial 1