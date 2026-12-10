module Eval

open AST
open System

// Scope
type Scope =
| Base
| Env of map: Map<string,TLExpr> * parent: Scope

// a map of extant palis and blocks
let mutable paliBlocks: Map<string,TLStmt> = Map.empty

// lookup a var's current value in the scope
let rec lookup (currScope: Scope) name : TLExpr =
    match currScope with
    | Env(map = m; parent = p) ->
        match m.TryFind name with
        | Some expr -> expr
        | None -> lookup p name
    | Base ->
        failwith $"PAKALA: ijo pi nimi '{name}' li lon ala."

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
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum < rnum)), rscope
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
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum > rnum)), rscope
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
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum = rnum)), rscope
            | _ ->
                printfn "PAKALA: ijo pi sama ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Var (varType, name) ->
        lookup scope name, scope
    | CallExpr (Call (name, args)) ->
        // eval each arg
        let folder (evals: TLExpr list, scope: Scope) (curr: TLExpr) : TLExpr list * Scope =
            match evalExpr curr scope with
            | eval, scope -> ((evals @ [eval]), scope)

        let evals, scope = (([], scope), args) ||> List.fold folder
        // now lookup the function being called and extract the arguments
        let args: string list =
            match lookup scope name with
            | CallExpr(Call(_, args)) ->
                args |> List.map (fun a ->
                    match a with
                    | Var (_, name) -> name
                    | _ -> failwith "args must be vars")
            | _ -> failwith "this should not occur"
        // also lookup the corresponding PaliDecl

        // now make pairs of keys and values and create a map
        let pairs = List.zip args evals
        let mutable map = Map.empty
        for pair in pairs do map <- map.Add(pair)
        // now create a new scope with the map
        let callScope = Env(map, scope)
        let paliStmt =
            match paliBlocks.TryFind name with
            | Some stmt -> stmt
            | None -> failwith "PAKALA: pali '{name}' li lon ala!"
        evalStmt paliStmt callScope

and evalStmt (stmt: TLStmt) (scope: Scope) : TLExpr * Scope =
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
    | BlockStmt (Block (stmts)) ->
        let evals, scope = evalBlock stmts scope
        List.last evals, scope
    | BuiltinCall (tok, args) ->
        failwith "TODO"
    | PaliDecl (t, n, a, b) ->
        // add to both the maps
        paliBlocks <- paliBlocks.Add (n, BlockStmt(b))
        let surrogateCall = CallExpr(Call(n, a))
        let scope =
            match scope with
            | Env(map, p) -> Env(map.Add(n, surrogateCall), p)
            | Base -> failwith "ae" // this will never happen
        Lit (Nanpa (0)), scope

and evalBlock (stmts: TLStmt list) (scope: Scope) : TLExpr list * Scope =
    //exprs |> List.map (fun e -> evalExpr e scope |> fun (e, s) -> e), scope
    match stmts with
    | [] -> [Lit (Nanpa 0)], scope
    | stmt::stmts ->
        let result, newscope = evalStmt stmt scope
        let results, _ = evalBlock stmts newscope
        result::results, scope

let rec evalProgram (stmts: TLStmt list) (scope: Scope) : TLExpr list * Scope =
    match evalStmt stmts.Head scope with
    | expr, scope -> 
        match evalProgram stmts.Tail scope with
        | exprs, scope -> expr :: exprs, scope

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
