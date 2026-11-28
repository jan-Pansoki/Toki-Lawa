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

let rec eval (exprs: TLExpr list) (env: Env) : TLExpr * Env =
    match exprs with
    | [] -> Ijo (Nanpa 0), env
    | Ijo t :: exprs ->
            match t with
            | Nanpa n -> Ijo t, env
            | Sitelen s -> failwith "TODO: sitelen operations not yet implemented"
            | Linja l -> failwith "TODO: linja operations not yet implemented"
// binary expressions
    | Wan (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Ijo (Nanpa (lnum + rnum)), renv
            | _ ->
                printfn "TODO: non-number add for string concat"
                printfn "PAKALA: ijo pi wan ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Weka (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> 
                Ijo (Nanpa (lnum - rnum)), renv
            | _ ->
                printfn "PAKALA: ijo pi weka ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Mute (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Ijo (Nanpa (lnum * rnum)), renv
            | _ ->
                printfn "PAKALA: ijo pi mute ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Kipisi (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Ijo (Nanpa (lnum / rnum)), renv
            | _ ->
                printfn "PAKALA: ijo pi kipisi ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Anpa (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: anpa"
            | _ ->
                printfn "PAKALA: ijo pi anpa ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Suli (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: suli"
            | _ ->
                printfn "PAKALA: ijo pi suli ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Sama (l, r) :: exprs ->
        let leval, lenv = eval [l] env
        let reval, renv = eval [r] lenv
        match leval, reval with
        | Ijo l, Ijo r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: sama"
            | _ ->
                printfn "PAKALA: ijo pi sama ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    
    | _ -> failwith "TODO"

