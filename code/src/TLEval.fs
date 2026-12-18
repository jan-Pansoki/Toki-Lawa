module Eval

open AST
open System

// Scope
type Scope =
| Base
| Env of map: Map<string,TLExpr> * parent: Scope

let mutable scope = Env(Map.empty, Base)

// a map of extant palis and blocks
let mutable paliBlocks: Map<string,TLStmt> = Map.empty

// lookup a var's current value in the scope
let rec lookup name : option<TLExpr> * Scope =
    let rec lookupHelper currScope =
        match currScope with
        | Env(map = m; parent = p) ->
            match m.TryFind name with
            | Some expr -> Some expr, currScope
            | None -> lookupHelper p
        | Base ->
            None, currScope
    lookupHelper scope

let rec evalExpr (expr: TLExpr) : TLExpr =
    match expr with
    | Lit t ->
        Lit t
// binary expressions
    | Wan (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum + rnum))
            | _ ->
                printfn "TODO: non-number add for string concat"
                failwith "PAKALA: ijo pi wan ni li nanpa ala!"
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Weka (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> 
                Lit (Nanpa (lnum - rnum))
            | _ ->
                printfn "PAKALA: ijo pi weka ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Mute (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum * rnum))
            | _ ->
                printfn "PAKALA: ijo pi mute ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Kipisi (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum -> Lit (Nanpa (lnum / rnum))
            | _ ->
                printfn "PAKALA: ijo pi kipisi ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Anpa (l, r) ->
        let levalExpr = evalExpr l 
        let revalExpr = evalExpr r 
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum < rnum))
            | _ ->
                printfn "PAKALA: ijo pi anpa ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Suli (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum > rnum))
            | _ ->
                printfn "PAKALA: ijo pi suli ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Sama (l, r) ->
        let levalExpr = evalExpr l
        let revalExpr = evalExpr r
        //printfn "comparing %A and %A" levalExpr revalExpr
        match levalExpr, revalExpr with
        | Lit l, Lit r ->
            match l, r with
            | Nanpa lnum, Nanpa rnum ->
                Lit (Ken (lnum = rnum))
            | _ ->
                printfn "PAKALA: ijo pi sama ni li nanpa ala!"
                exit 1
        | _ ->
            printfn "PAKALA: seme?"
            exit 1
    | Var (varType, name) ->
        match lookup name with
        | Some(expr), _ -> expr
        | None, _ -> failwith $"PAKALA: ijo pi nimi '{name}' li lon ala."
    | CallExpr (call) ->
        //printfn "call expr with %A" call
        //printfn "> scope before call: {%A}" scope
        let expr = evalCall call
        //printfn "> scope after call: {%A}" scope
        evalExpr expr

and evalBuiltin (name: string) (args: TLExpr list) : option<TLExpr> =
    match name with
    | "pakala" ->
        match args.Head with
        | Lit(LinjaSitelen(msg)) -> failwith msg
        | _ -> failwith "PAKALA: pali pakala li wile e linja sitelen lon!"
    | _ ->
        None

// TODO include builtins
and evalCall (call: CallType) : TLExpr =
    let name, args = match call with Call (name, args) -> name, args
    // eval each arg
    let evals = args |> List.map evalExpr

    // now try to match on a builtin
    let builtinEval = evalBuiltin name evals
    if (builtinEval |> Option.isSome) then (builtinEval |> Option.get) else

    // now lookup the function being called and extract the arguments
    let argNames: string list =
        match lookup name with
        | Some (CallExpr(Call(_, args))), _ -> // found function
            // get the arg names
            args |> List.map (fun a ->
                match a with
                | Var (_, name) -> name
                | _ -> failwith "args must be vars")
        | _ ->  // didn't find function...
            printfn ">>>scope at fail: %A" scope
            failwith $"PAKALA: open pi pali '{name}' li lon ala!"

    // now make pairs of keys and values and create a map
    let pairs = List.zip argNames evals
    let mutable map = Map(pairs)
    //for pair in pairs do map <- map.Add(pair)
    // now create a new scope with the map
    // (callscope parent should be main?)
    let callScope = Env(map, scope)
    // push callScope onto scope stack
    printfn "call of '%s' on args '%A'" name evals
    printfn "  >> pushing new scope for call"
    scope <- callScope
    let paliStmt =
        match paliBlocks.TryFind name with
        | Some stmt -> stmt
        | None -> failwith "PAKALA: pali '{name}' li lon ala!"
    let result, _ = evalStmt paliStmt
    result

// returns stmt evaluation as well as if there was a return
and evalStmt (stmt: TLStmt) : TLExpr * bool =
    match stmt with
    // variable assignment
    | Li (loc, assign) ->
        match loc with
        // make sure we have a Var, then go ahead with evalExpruation
        | Var (varType, name) ->
            printfn "trying to assign %A" name
            // first, extract value
            printfn "beginning eval"
            let value = evalExpr assign
            printfn "exiting eval"
            //printfn "got value %A" value
            // value should be a literal
            match value with
            | Lit lit ->
                printfn ">> scope before assign: %A" scope
                scope <-
                    match scope with
                    | Env(map, p) ->
                        let map = map.Add(name, value)
                        Env (map, p)
                    | Base -> failwith "ae" // this will never happen
                printfn "  assigning %A = %A" name value
                printfn ">> scope after assign: %A" scope
                value, false
            // a non-literal result is not good...
            | result ->
                failwith $"PAKALA: ijo wile pi ijo '{name}' li ijo Literal ala. ona li '{result}'."
        // A Li loc should always be a Var...
        | notVar -> failwith $"PAKALA: ijo 'Li' ni li jo e ijo 'Expr' nasa... ona li '{notVar}'"
    | CallStmt (call) ->
        let result = evalCall call
        result, false
    | Pini (maybeValue) ->
        let piniVal = match maybeValue with
                      | Some expr -> (evalExpr expr), true
                      | None -> (Lit (Nanpa 0)), true
        // pini should also pop the scope
        printfn "  << popping to parent scope with %A" maybeValue
        scope <- match scope with Env(_, parent) -> parent
        piniVal
    | La (cond: TLExpr, la: TLStmt, anu: option<TLStmt>) ->
        let condVal = evalExpr cond
        match condVal with
        | Lit(Ken value) ->
            if value then
                match la with
                | BlockStmt (block) ->
                    let result = evalBlock block
                    result, false
            else
                match anu with
                | Some(stmt) ->
                    evalStmt stmt
                | None -> Lit(Nanpa 0), false
        | _ ->
            failwith "PAKALA: nimi 'La' li wile taso e ijo Ken li jo ala e ona!"
    | Sike (block) ->
        failwith "TODO"
    | PiniSike ->
        failwith "TODO"
    | BlockStmt (block) ->
        let result = evalBlock block
        result, false
    | BuiltinCall (tok, args) ->
        failwith "TODO"
    | PaliDecl (t, n, a, b) ->
        // add to both the maps
        paliBlocks <- paliBlocks.Add (n, BlockStmt(b))
        let surrogateCall = CallExpr(Call(n, a))
        scope <-
            match scope with
            | Env(map, p) -> Env(map.Add(n, surrogateCall), p)
            | Base -> failwith "ae" // this will never happen
        Lit (Nanpa (0)), false

and evalBlock (block: BlockType) : TLExpr =
    let stmts = match block with Block(stmts) -> stmts
    //exprs |> List.map (fun e -> evalExpr e scope |> fun (e, s) -> e), scope
    match stmts with
    | [] -> Lit (Nanpa 0)
    | stmt::stmts when stmts.IsEmpty ->
        let result, _ = evalStmt stmt
        result
    | stmt::stmts ->
        //printfn "evaluating: %A" stmt
        let result, isPini = evalStmt stmt
        if isPini then
            //printfn "result: %A\nisPini: %A" result isPini
            result
        else evalBlock (Block(stmts))

let evalProgram (stmts: TLStmt list) : TLExpr =
    // first go through and setup the global scope
    let rec evalGlobalStmts stmts =
        match stmts with
        | [] -> ()
        | stmt :: stmts ->
            evalStmt stmt |> ignore

    evalGlobalStmts stmts
    printfn ">>>scope after global eval: %A" scope

    // the final stmt should be the main function
    match List.last stmts with
    | PaliDecl(rType, name, args, block) ->
        if name <> "Main" then
            failwith "PAKALA: pali pini li jo e nimi 'Main' ala. sitelen pi toki lawa ale li wile e pali Main!"
        // TODO establish the scope of main with args
        // now do execution
        evalBlock block
    | _ -> failwith "PAKALA: sitelen pi toki lawa li wile jo e pali Main lon pini!"
    
   // match evalStmt stmts.Head scope with
   // | expr, scope -> 
   //     match evalProgram stmts.Tail scope with
   //     | exprs, scope -> expr :: exprs, scope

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
