open Parser
open Eval
open AST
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

    // Check debugging
    let do_debug = if (argv[argv.Length - 1] = "true") then true else false

    if do_debug then printfn("got input %A") input

    // Try parse
    let ast = parse input do_debug

    match ast with
    | Some(ast) ->
        // parse sucess! now try eval
        match ast with
        | stmts ->
            let (result: TLExpr) = (evalProgram stmts [] do_debug)
            match result with
            //| Block (exprList) ->
            //    printfn "exprList: %A" exprList
            //    printfn "environment: %A" env
            | Lit (Nanpa n) ->
                printfn "mi pini kepeken nanpa %d." n
            | _ ->
                printfn "?"
            0
        
    | None ->
        printfn "sitelen ike."
        1

