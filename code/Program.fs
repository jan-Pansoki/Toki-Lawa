open Parser
open Eval
open System.IO

let usage() =
    printfn "Usage: dotnet run <file> [debug]"

[<EntryPoint>]
let main argv =
    // Check proper usage
    if argv.Length <> 1 && argv.Length <> 2 then
        usage()
        exit 1
    printfn("starting")

    // Read input
    let file = argv[0]
    if not (System.IO.File.Exists file) then
        printfn $"ERROR: Cannot find file '{file}'."
        usage()

    let input = File.ReadAllText file

    printfn("got input %A") input
    // Check debugging
    let do_debug = if argv.Length = 2 && argv[1] = "true" then true else false

    // Try parse
    let ast = parse input do_debug

    // Try eval
    match ast with
    | Some(ast) ->
        eval ast Map.empty |> ignore
        0
    | None ->
        printfn "Invalid program."
        1

