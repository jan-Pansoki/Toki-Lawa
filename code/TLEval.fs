module Eval

open AST
open System

type Env = Map<string,TLExpr>

let rec toString (e: TLExpr) : string =
    match e with
    // literals
    | Ijo t -> match t with
               | Nanpa n -> string n
               | Sitelen s -> s
               | Linja l -> "linja[]"
    // binaries
    | Wan (l, r) -> "wan(" + toString(l) + ", " + toString(r) + ")"
    | Weka (l, r) -> "weka(" + toString(l) + ", " + toString(r) + ")"
    | Mute (l, r) -> "mute(" + toString(l) + ", " + toString(r) + ")"
    | Kipisi (l, r) -> "kipisi(" + toString(l) + ", " + toString(r) + ")"
    | Anpa (l, r) -> "anpa(" + toString(l) + ", " + toString(r) + ")"
    | Suli (l, r) -> "suli(" + toString(l) + ", " + toString(r) + ")"
    | Sama (l, r) -> "sama(" + toString(l) + ", " + toString(r) + ")"

let rec eval (e: TLExpr) (env: Env) : TLExpr * Env =
    match e with
    | Ijo t -> match t with
               | Nanpa n -> e, env
               | Sitelen s -> failwith "TODO: sitelen operations not yet implemented"
               | Linja l -> failwith "TODO: linja operations not yet implemented"
    | Wan (l, r) ->
        let leval, lenv = eval l env
        let reval, renv = eval r lenv
        match leval, reval with
        | Ijo l, Ijo r -> match l, r with
                          | Nanpa lnum, Nanpa rnum -> Ijo (Nanpa (lnum + rnum)), renv
                          | _ ->
                            printfn "TODO: non-number add for string concat"
                            printfn "PAKALA: ijo pi wan li ken wan ala anu li sama ala!"
                            exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | _ -> failwith "TODO"

