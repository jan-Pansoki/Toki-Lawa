module Parser

open Combinator
open Tokenizer
open AST
open System.Collections.Generic

(*
 *  program   ::= funcDecl*
 *  funcDecl  ::= pali [type] ID (kepeken formal)* li ni:
 *  formal    ::= type ID
 *
 *  type      ::= nanpa | ken | sitelen | linja type | ijo
 *
 *  block     ::= varDecl* stmt* : (defined by whitespace)
 *  varDecl   ::= type ID li (expr)
 *
 *  stmt      ::= location li expr
 *             |  o call
 *             |  o pini [kepeken expr]
 *             |  expr la, stmt [anu stmt]
 *             |  o sike e ni: stmt
 *             |  o pini e sike
 *             |  block
 *
 *  expr      ::= location
 *             |  pini pi call
 *             |  expr binop expr
 *             |  expr unop
 *             |  literal
 *
 *  call      ::= pali ID (e expr)*
 *
 *  location  ::= type ID
 *             |  linja type ID lon expr
 *
 *  binop     ::= wan | weka | mute | kipisi | anpa | suli | sama
 *  unop      ::= ala
 *
 *  literal   ::= nanpa [0-9]+ | sitelen "[aei]" | lon | powe
 *
 *  ID ::= [A-Z][a-zA-Z0-9]*
 *)

(*
 * REFACTORED GRAMMAR
 *  program   ::= funcDecl*
 *  funcDecl  ::= pali [type] ID (kepeken formal)* li ni: <block>
 *  formal    ::= <type> ID
 *
 *  type      ::= nanpa | ken | sitelen | linja <type> | ijo
 *
 *  block     ::= <stmt>*
 *
 *  stmt      ::= <locOrLit> li <expr>
 *             |  o <oTail>
 *             |  <expr> la, <stmt> [anu <stmt>]
 *             |  <block>
 *
 *  oTail     ::= <call>
 *             |  pini <oPiniTail>
 *             |  sike e ni: <stmt>
 *
 *  oPiniTail ::= kepeken <expr> : pass up value of expr
 *             |  e sike : pass up break keyword
 *             |  ϵ : pass up void type
 *
 *  expr      ::= <locOrLit>
 *             |  pini pi ni: o <call>
 *             |  expr binop expr
 *             |  expr unop
 *
 *  locOrLit  ::= type <val>
 *  val       ::= ID <maybeArr>
 *             |  <literal>
 *  maybeArr  ::= lon <expr>
 *             |  ϵ
 *
 *  call      ::= pali ID (e <expr>)*
 *
 *  binop     ::= wan | weka | mute | kipisi | anpa | suli | sama
 *  unop      ::= ala
 *
 *  literal   ::= [0-9]+ | "[aei]" | lon | powe
 *
 *  ID ::= [A-Z][a-zA-Z0-9]*
 *)

// Context for types
let tlContext = Dictionary<string,string->TLType>()

// Padding, excluding newlines
let pad (p) = pbetween pwsNoNL0 p pwsNoNL0
//let pad (p) = pbetween pws0 p pws0

// calls

// *** EXPRESSIONS ***

let pType (tok: Token) : option<TLType> =
    match tok with
    | NanpaTok   -> Some (Nanpa 0)
    | KenTok     -> Some (Ken false)
    | LinjaSitelenTok -> Some (LinjaSitelen "")
    | SitelenTok -> Some (Sitelen '\000')
    | LinjaTok   -> Some (Linja [||])
    | IDTok(ID)  ->
        match tlContext.TryGetValue(ID) with
        | true, v -> Some (v "")
        | false, _ -> None
    | _ -> None

let pTypeLit (tok: Token) : option<string->TLType> =
    match tok with
    | NanpaTok   -> Some tlContext["nanpa"]
    | KenTok     -> Some tlContext["ken"]
    | LinjaSitelenTok -> Some (fun s -> LinjaSitelen s)
    | SitelenTok -> Some tlContext["sitelen"]
    | LinjaTok   -> Some tlContext["linja"]
    | IDTok(ID)  ->
        match tlContext.TryGetValue(ID) with
        | true, v -> Some v
        | false, _ -> None
    | _ -> None

let setType (t: TLType) (value: string) : TLType =
    match t with
    | Nanpa _  -> (tlContext["nanpa"] value)
    | Ken _    -> (tlContext["ken"] value)
    | LinjaSitelen _ -> (LinjaSitelen value)
    | Sitelen _ -> (tlContext["sitelen"] value)
    | Linja _   -> (tlContext["linja"] value)
//    | t ->
//        match tlContext.TryGetValue(ID) with
//        | true, v -> v value
//        | false, _ -> failwith $"PAKALA: kulupu ijo '{ID}' li lon ala!"

// *** literals and locations ***

type ExprToks = option<TLExpr> * Token list
type ExprParser = Token list -> ExprToks

let rec pLocOrLit(toks: Token list): ExprToks =
    match pType(toks.Head) with
    | Some tlType ->
        match toks.Tail with
        // literal
        | LitTok str :: toks ->
            //printfn "Success on %A" LitTok
            Some (Lit (setType tlType str)), toks
        | IDTok (ID) :: toks ->
            match toks with
            // array
            | LonTok :: toks ->
                // ID followed by Lon is a Linja access
                match pExpr toks with
                | Some expr, toks ->
                    failwith "TODO: array locations"
                | None, _ ->
                    // expected an expression
                    failwith "PAKALA: nimi Lon li wile e ma pi insa linja!"
            // var
            | _ ->
                //printfn "Success on %A" (Var(tlType, ID))
                Some (Var (tlType, ID)), toks
        | _ ->
            // type but no loc or lit...
            let err = "PAKALA: nimi Type li wile e ijo. taso, ijo li lon ala!\n"
                        + $"   ma pakala la, kulupu nimi li ni:\n   {toks}"
            failwith err
    | None -> None, toks

// call expr
and pCallExpr(toks: Token list): ExprToks =
    match toks with
    | PiniTok :: PiTok :: NiTok :: OTok :: toks ->
        // now parse the call
        match pCall toks with
        | Some call, toks ->
            Some(CallExpr(call)), toks
        | None, _ ->
            failwith "PAKALA: linja nimi 'pini pi ni' li wile e o pi pali seme!"
    | _ -> None, toks

// binops
and pBinopAddOp(toks: Token list): option<TLExpr * TLExpr->TLExpr> * Token list =
    match toks with
    | WanTok :: toks  -> Some Wan, toks
    | WekaTok :: toks -> Some Weka, toks
    | _ -> None, toks
 
and pBinopMulOp(toks: Token list): option<TLExpr * TLExpr->TLExpr> * Token list =
    match toks with
    | MuteTok :: toks   -> Some Mute, toks
    | KipisiTok :: toks -> Some Kipisi, toks
    | _ -> None, toks
 
and pBinopComOp(toks: Token list): option<TLExpr * TLExpr->TLExpr> * Token list =
    match toks with
    | AnpaTok :: toks -> Some Anpa, toks
    | SuliTok :: toks -> Some Suli, toks
    | SamaTok :: toks -> Some Sama, toks
    | _ -> None, toks

(*
 * Takes a list of TLExprs and associated builders,
 * then plugs them in to create a single left-associative TLExpr for binary ops
 *)
and binaryHelper(head: TLExpr, exprs: (TLExpr * (TLExpr * TLExpr->TLExpr)) list) : TLExpr =
    // possibly there is an empty tail from the getgo, so just send head up
    if exprs |> List.isEmpty then head else
    // otherwise, it is time to recurse
    // buildExpr takes the provided list BACKWARDS and constructs leftwards
    let rec buildExpr(exprs: (TLExpr * (TLExpr * TLExpr->TLExpr)) list) : TLExpr =
        match exprs with
        // base case: all the way at the front, return head
        | [] ->
            head
        // recusion: build up and to the left
        | (expr, builder)::exprs ->
            builder (buildExpr(exprs), expr)
    // now it is time to call
    buildExpr(exprs |> List.rev)

// TODO add all primaries
and pExprPrimary(toks: Token list): ExprToks =
    //printfn "parsing exprPrimary on %A" toks
    match pLocOrLit toks with
    | Some expr, toks -> Some expr, toks
    | None, _ ->
        pCallExpr toks

// TODO explain
and pBinopHelper(subexprHelper: Token list -> option<TLExpr> * Token list,
                 opHelper: Token list -> option<TLExpr * TLExpr->TLExpr> * Token list,
                 toks: Token list) : ExprToks =
    match subexprHelper toks with
    | Some eL, toks ->
        let rec helper(toks: Token list) : (TLExpr * (TLExpr * TLExpr -> TLExpr)) list * Token list =
            match opHelper toks with
            | None, toks -> [], toks
            // if there isn't another op then that's the end of this expr
            | Some exprBuilder, toks ->
                match subexprHelper toks with
                | None, _ -> failwith "PAKALA: nimi pali ni li wile e ijo tu!"
                | Some eR, toks ->
                    match helper(toks) with
                    | [], toks -> [eR, exprBuilder], toks
                    | es, toks -> (eR, exprBuilder)::es, toks
        let esR, toks = helper toks
        Some (binaryHelper(eL, esR)), toks
    | None, _ -> None, toks

and pBinopCom(toks: Token list): ExprToks =
    pBinopHelper (pExprPrimary, pBinopComOp, toks)

and pBinopMul(toks: Token list): ExprToks =
    pBinopHelper (pBinopCom, pBinopMulOp, toks)

and pBinopAdd(toks: Token list): ExprToks =
    pBinopHelper (pBinopMul, pBinopAddOp, toks)

and pBinop(toks: Token list): ExprToks = pBinopAdd toks

and pExpr(toks: Token list): ExprToks = pBinop toks

and pCall (toks: Token list): option<CallType> * Token list =

    let rec getArgs (toks: Token list) : TLExpr list * Token list =
        match toks with
        | ETok :: toks ->
            match pExpr toks with
            | Some expr, toks ->
                match getArgs toks with
                | [], toks -> [expr], toks
                | exprs, toks -> expr :: exprs, toks
            | None, _ ->
                // e followed by no in this context is bad grammar
                failwith "PAKALA: nimi E ni li wile e ijo li jo ala e ona!"
        // otherwise we're just at the end of the args
        | _ -> [], toks

    let rec getBuiltinArgs (toks: Token list) : TLExpr list * Token list =
        match toks with
        // the only difference is the kepekentok here
        | KepekenTok :: toks ->
            match pExpr toks with
            | Some expr, toks ->
                match getArgs toks with
                | [], toks -> [expr], toks
                | exprs, toks -> expr :: exprs, toks
            | None, _ ->
                failwith "PAKALA: nimi Kepeken ni li wile e ijo li jo ala e ona!"
        | _ -> [], toks

    match toks with
    | PaliTok :: IDTok(ID) :: toks ->
        //printfn ("parsing call on %A") toks
        let args, toks = getArgs toks
        Some (Call (ID, args)), toks
    // also builtin calls
    | TokiTok :: toks ->
        let args, toks = getBuiltinArgs toks
        Some (Call ("toki", args)), toks
    | PakalaTok :: toks ->
        let args, toks = getBuiltinArgs toks
        Some (Call ("pakala", args)), toks
    | _ -> None, toks

// *** STATEMENTS ***
type StmtToks = option<TLStmt> * Token list
type StmtParser = Token list -> StmtToks

// assignment
let rec pLi(toks: Token list): StmtToks =
    let inToks = toks
    //printfn "parsing pLi on %A" toks
    match pLocOrLit toks with
    | None, _ -> None, toks
    | Some (Lit _), toks ->
        failwith "PAKALA: pali Assign li ken sitelen ala tawa ijo awen!"
    | Some (var), toks ->
        // have var
        //printfn "var: %A\ntoks: %A" var toks
        // now looking for li
        match toks with
        | LiTok :: toks ->
            match pExpr toks with
            | Some expr, toks ->
                Some (Li (var, expr)), toks
            | None, _ ->
                //printfn "failing: %A" toks
                failwith "PAKALA: pali Assign ni li jo e ma li jo ala e ijo pi ma!"
        // no li, not li
        | _ -> None, inToks

// o statements
and poPiniTail(toks: Token list): StmtToks =
    //printfn "attempting oPiniTail on %A" toks
    match toks with
    | KepekenTok :: toks ->
        match pExpr toks with
        | Some exprOption, toks -> Some (Pini(Some exprOption)), toks
        | None, _ -> failwith "TODO write better failure here"
    | ETok :: SikeTok :: toks -> Some PiniSike, toks
    | _ -> None, toks

and poTail(toks: Token list): StmtToks =
    //printfn "attempting oTail on %A" toks
    // first check to see if it was a call
    match pCall toks with
    | Some call, toks -> Some(CallStmt(call)), toks
    | None, _ ->
        // if it wasn't a call check to see if it was a pini
        match toks with
        | PiniTok :: toks -> poPiniTail toks
        // if it wasn't a pini then maybe it was a sike
        | SikeTok :: ETok :: NiTok :: toks ->
            match pBlock toks with
            | Some block, toks -> Some(Sike(block)), toks
            | None, _ -> failwith "PAKALA: nimi sike ni li wile e kulupu nimi Block!"
        // if it wasn't any of that it wasn't an oTail
        | _ -> None, toks

and poStmt(toks: Token list): StmtToks =
    match toks with
    // there's an o!
    | OTok :: toks ->
        match poTail toks with
        | Some stmt, toks -> Some stmt, toks
        | None, _ ->
            //printfn "failing: %A" toks
            failwith "PAKALA: nimi 'O' li wile e nimi pali anu nimi pini anu nimi sike!"
    // no o, not an oStmt
    | _ -> None, toks

// conditional
and pLa(origToks: Token list): StmtToks =

    // helper for else
    let anuHelper(toks: Token list): StmtToks =
        match toks with
        // find an anu at the head
        | AnuTok :: toks ->
            // immediately following anu is a stmt
            match pStmt toks with
            | Some stmt, toks ->
                // if a statement was successfully parsed be happy
                Some stmt, toks
            | None, _ ->
                // otherwise malformed else
                failwith "PAKALA: nimi Anu li wile e kulupu Stmt li jo ala e ona!"
        // don't do that
        | _ -> None, toks

    //printfn "attempting pLa on %A" origToks
    // first make sure there's an expr
    match pExpr origToks with
    | Some cond, toks ->
        match toks with
        // there is a La
        | LaTok :: toks ->
            // if there is a La it must be followed by a block
            match pStmt toks with
            | Some laStmt, toks ->
                let anuBlock, toks = anuHelper toks
                Some(La (cond, laStmt, anuBlock)), toks
(*
 * An if-else needs to be greedy. We therefore need to find the final AnuTok
 * and 
 *)

            // no block?!
            | None, _ ->
                //printfn "failing in pLa: %A" toks
                failwith "PAKALA: nimi La li wile e kulupu nimi Block!"
        // there is an expr but no La, so not a LaStmt
        | _ ->
            //printfn "failed to get pLa\ncond: %A\ntoks: %A" cond toks
            None, origToks
    // if there's no expr it's not a La
    | None, _ -> None, origToks

(*    pseq
        (pseq
            (pleft
                pExpr
                (pad(pstr "la,")))
            pBlock
            (fun (cond: TLExpr, block: BlockType) ->
                fun (anu: option<BlockType>) -> La (cond, block, anu)))
        (((pright (pad(pstr "anu")) pBlock) |>> Some) <|> presult option<BlockType>.None)
        (fun (builder, anu) -> builder anu)
        *)

and pStmt(toks: Token list): StmtToks =
    // make sure it is not empty
    if toks.IsEmpty then None, toks else
    // maybe it is a Li stmt
    match pLi toks with
    | Some liStmt, toks -> Some liStmt, toks
    | None, _ ->
        // maybe it is an oStmt
        match poStmt toks with
        | Some oStmt, toks -> Some oStmt, toks
        | None, _ ->
            // maybe it is a laStmt
            match pLa toks with
            | Some laStmt, toks -> Some laStmt, toks
            | None, _ ->
                // maybe it is a block
                match pBlock toks with
                | Some block, toks -> Some (BlockStmt(block)), toks
                | None, _ ->
                    // last in order is a paliDecl
                    match pPaliDecl toks with
                    | Some decl, toks -> Some decl, toks
                    | None, _ ->
                        // if it's not that then something's wrong
                        //printfn "failing, %A" toks
                        failwith "PAKALA: kulupu nimi Stmt ni li seme?"

    (*pseq
        pIndent
        (pLi <|> poStmt)
        (fun (currIndent, stmt) ->
            failwith "TODO"
        )
    <!> "stmt"
    *)

and pBlock(toks: Token list): option<BlockType> * Token list=
    match toks with
    | BlockTok(blockToks) :: toks ->
        let rec pManyStmt toks =
            match pStmt toks with
            | None, _ -> []
            | Some stmt, toks -> stmt :: pManyStmt toks
        
        Some(Block(pManyStmt(blockToks))), toks
    | _ -> None, toks

and pPaliDecl(toks: Token list): StmtToks =

    // returns a list of args
    let rec argHelper(toks: Token list): TLExpr list * Token list =
        match toks with
        | KepekenTok :: maybeType :: toks ->
            match pType maybeType with
            | Some argType ->
                match toks with
                | IDTok(ID) :: toks ->
                    match argHelper toks with
                    | args, toks -> Var(argType, ID) :: args, toks
                | _ ->
                    // type with no ID
                    failwith "PAKALA: nimi kulupu li wile e nimi ijo!"
            // kepeken with no type
            | None ->
                failwith "PAKALA: nimi kepeken li wile e nimi kulupu!"
        // no kepeken
        | _ ->
            [], toks

    match toks with
    // first, the pali keyword
    | PaliTok :: toks ->
        // there might be a type (none is ok too)
        let funcType = pType toks.Head
        let rest = match funcType with
                   | Some _ -> toks.Tail
                   | None -> toks
        // now get the rest of the core PaliDecl
        match rest with
        | IDTok(ID) :: toks ->
            // now get args
            let args, toks = argHelper toks
            // now get block
            match toks with
                | LiTok :: NiTok :: toks ->
                    match pBlock toks with
                    | Some block, toks ->
                        // there is a block!
                        Some(PaliDecl(funcType, ID, args, block)), toks
                    | None, _ ->
                        failwith "PAKALA: open pali li wile e kulupu sitelen Block li jo ala e ona!"
                | _ ->
                    // a pali type ID args? but no block
                    // functionally the same as the None pBlock case
                    failwith "PAKALA: open pali li wile e kulupu sitelen Block li jo ala e ona!"
        | _ ->
            // just a pali type, no id
            failwith "PAKALA: open pali li wile e nimi ID!"
    | _ -> None, toks

let rec grammar (toks: Token list): Program =
    match pStmt toks with
    | Some stmt, toks ->
        match grammar toks with
        | stmts -> stmt :: stmts
    | None, toks ->
        if toks.Length <> 0 then
            failwith "PAKALA: ilo toki li ken ala moku e nimi ale."
        else
            []

let parse (input: string) (doDebug: bool) =
    // tokenize
    let tokens = tokenize input doDebug
    // add primitive types to context
    tlContext.Add ("nanpa", (fun (s: string) -> Nanpa (int s))) |> ignore
    tlContext.Add ("sitelen", (fun (s: string) -> Sitelen s[0])) |> ignore
    tlContext.Add ("linja sitelen", (fun (s: string) -> LinjaSitelen s)) |> ignore
    tlContext.Add ("linja", (fun (s: string) -> failwith "TODO")) |> ignore

    tlContext.Add ("ken", (fun (s: string) -> Ken (
        match s with
        | "lon" -> true
        | "powe" -> false
        | _ -> failwith "PAKALA: ijo ken li wile taso e nimi 'lon' anu 'powe'!")))
    //printfn "%A" tlContext.Keys
    // parsing tokens

    match grammar (tokens |> Option.get) with
    | stmts ->
        if doDebug then
            printfn "mi pana e ni:\n%A" stmts
        Some(stmts)

