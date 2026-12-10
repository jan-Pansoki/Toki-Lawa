module Eval

open AST
open System

// Scope
type Scope =
| Base
| Env of map: Map<string,TLExpr> * parent: Scope

let rec evalExpr (expr: TLExpr) (scope: Scope) : TLExpr * Scope =
    match expr with
    | Lit t ->
        Lit t, scope
// binary expressions
    | Wan (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum + rnum)), rscope
            | _ ->
                printfn "TODO: non-number add for string concat"
                failwith "PAKALA: ijo pi wan ni li nanpa ala!"
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Weka (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> 
                Lit (Nanpa (lnum - rnum)), rscope
            | _ ->
                printfn "PAKALA: ijo pi weka ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Mute (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum * rnum)), rscope
            | _ ->
                printfn "PAKALA: ijo pi mute ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Kipisi (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum / rnum)), rscope
            | _ ->
                printfn "PAKALA: ijo pi kipisi ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Anpa (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: anpa"
            | _ ->
                printfn "PAKALA: ijo pi anpa ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Suli (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: suli"
            | _ ->
                printfn "PAKALA: ijo pi suli ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Sama (l, r) ->
        let levalExpr, lscope = evalExpr l scope
        let revalExpr, rscope = evalExpr r lscope
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> failwith "TODO: sama"
            | _ ->
                printfn "PAKALA: ijo pi sama ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Var (varType, name) ->
        let rec varLookup(currScope: Scope) =
            match currScope with
            | Env(map = m; parent = p) ->
                if m |> Map.containsKey name then m[name], scope
                else varLookup(p)
            | Base ->
                failwith $"PAKALA: ijo pi nimi '{name}' li lon ala."
        varLookup(scope)
    | _ -> failwith "TODO"

let rec evalStmt (stmt: TLStmt) (scope: Scope) : TLExpr * Scope =
    match stmt with
    // variable assignment
    | Li (loc, assign) ->
        match loc with
        // make sure we have a Var, then go ahead with evalExpruation
        | Var (varType, name) ->
            // first, extract value
            let value, newScope = evalExpr assign scope
            // value should be a literal
            match value with
            | Lit lit ->
                let scopeMap, parent = match newScope with
                                       | Env (map, parent) -> map, parent
                                       | Base -> failwith "PAKALA"
                // if same name and type exists in scope then update
                let newMap =
                    if (scopeMap |> Map.containsKey name) then
                        scopeMap |> Map.change name (fun x -> Some(value))
                    // otherwise, create an entry
                    else
                        scopeMap |> Map.add name value
                // now return
                value, Env (newMap, parent)
            // a non-literal result is not good...
            | _ ->
                failwith $"PAKALA: ijo wile pi ijo '{name}' li ijo Literal ala."
        // A Li loc should always be a Var...
        | _ -> failwith "PAKALA: ijo 'Li' ni li jo e ijo 'Expr' nasa..."
    | CallStmt (call) ->
        failwith "TODO"
    | Pini (maybeValue) ->
        failwith "TODO"
    | La (cond: TLExpr, la: TLStmt, anu: option<TLStmt>) ->
        let condVal, _ = evalExpr cond scope
        match condVal with
        | Lit(Ken value) ->
            if value then
                match la with
                | BlockStmt (Block (stmts)) ->
                    let evaled, scope = evalBlock stmts scope
                    evaled |> List.last, scope
            else
                match anu with
                | Some(BlockStmt (Block (stmts))) ->
                    let evaled, scope = evalBlock stmts scope
                    evaled |> List.last, scope
                | None -> Lit(Nanpa 0), scope
        | _ ->
            failwith "PAKALA: nimi 'La' li wile taso e ijo Ken li jo ala e ona!"
    | Sike (block) ->
        failwith "TODO"
    | PiniSike ->
        failwith "TODO"

and evalBlock (stmts: TLStmt list) (scope: Scope) : TLExpr list * Scope =
    //exprs |> List.map (fun e -> evalExpr e scope |> fun (e, s) -> e), scope
    match stmts with
    | [] -> [Lit (Nanpa 0)], scope
    | stmt::stmts ->
        let result, newscope = evalStmt stmt scope
        let results, _ = evalBlock stmts newscope
        result::results, scope

let rec toString (e: TLExpr) : string =
    match e with
    // literals
    | Lit t -> match t with
               | Nanpa n -> string n
               | Sitelen s -> string s
               | Linja l -> "linja[]"
               | _ -> failwith "TODO"
    // binaries
    | Wan (l, r) -> "wan(" + toString(l) + ", " + toString(r) + ")"
    | Weka (l, r) -> "weka(" + toString(l) + ", " + toString(r) + ")"
    | Mute (l, r) -> "mute(" + toString(l) + ", " + toString(r) + ")"
    | Kipisi (l, r) -> "kipisi(" + toString(l) + ", " + toString(r) + ")"
    | Anpa (l, r) -> "anpa(" + toString(l) + ", " + toString(r) + ")"
    | Suli (l, r) -> "suli(" + toString(l) + ", " + toString(r) + ")"
    | Sama (l, r) -> "sama(" + toString(l) + ", " + toString(r) + ")"
    | _ -> failwith "TODO"
