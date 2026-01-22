#r "nuget: FSharp.Compiler.Service, 43.10.102"

open FSharp.Compiler.Tokenization
open System.IO

let tokenizerPath = Path.Combine(__SOURCE_DIRECTORY__, "test.fsx")

let sourceTok = FSharpSourceTokenizer([], Some tokenizerPath, Some "10", None)

let fsxLines = 
    Path.Combine(__SOURCE_DIRECTORY__, "tokenizer.fsx")
    |> File.ReadLines

let printTokenLine sourceLine =
    printfn "[Text] %s" sourceLine
    let tokenizer = sourceTok.CreateLineTokenizer sourceLine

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
    |> _.ToString() 
    |> _.Replace("\r", "").Replace('\n', ' ')
    |> printfn "%s [State] %s" System.Environment.NewLine

for line in fsxLines do
    printTokenLine line |> ignore
