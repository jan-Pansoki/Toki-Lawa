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

let pType (tok: Token) : option<string->TLType> =
    match tok with
    | NanpaTok   -> Some tlContext["nanpa"]
    | KenTok     -> Some tlContext["ken"]
    | SitelenTok -> Some tlContext["sitelen"]
    | LinjaTok   -> Some tlContext["linja"]
    | IDTok(ID)  ->
        match tlContext.TryGetValue(ID) with
        | true, v -> Some v
        | false, _ -> failwith $"PAKALA: ijo '{ID}' li lon ala!"
    | _ -> None

// *** literals and locations ***

type ExprToks = option<TLExpr> * Token list
type ExprParser = Token list -> ExprToks

let rec pLocOrLit(toks: Token list): ExprToks =
    match pType(toks.Head) with
    | Some builder ->
        let toks = toks.Tail
        match toks with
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
            // literal
            | LitTok str :: toks -> Some (Lit (builder str)), toks
            // var, consumed 2 tokens
            | _ :: toks -> Some (Var (builder, ID)), toks
            // not a loc or lit
            | _ -> None, toks
        | _ ->
            // if type but no ID or Lit, confused
            failwith "PAKALA: nimi ni li jo e nimi ID anu ijo Literal ala!"
    | None -> None, toks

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
    | LiTok :: toks ->
        match toks with
        | AnpaTok :: toks -> Some Anpa, toks
        | SuliTok :: toks -> Some Suli, toks
        | SamaTok :: toks -> Some Sama, toks
        | _ -> None, toks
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

and pexprPrimary(toks: Token list): ExprToks =
    pLocOrLit toks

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
    pBinopHelper (pexprPrimary, pBinopComOp, toks)

and pBinopMul(toks: Token list): ExprToks =
    pBinopHelper (pBinopCom, pBinopMulOp, toks)

and pBinopAdd(toks: Token list): ExprToks =
    pBinopHelper (pBinopMul, pBinopAddOp, toks)

and pBinop(toks: Token list): ExprToks = pBinopAdd toks

and pExpr(toks: Token list): ExprToks = pBinop toks

let pCall (toks: Token list): option<CallType> * Token list =
    match toks with
    | PaliTok :: IDTok(ID) :: toks ->
        let rec getArgs (toks: Token list) : TLExpr list * Token list =
            match toks with
            | ETok :: toks ->
                match pExpr toks with
                | Some expr, toks ->
                    match getArgs toks with
                    | [], toks -> [expr], toks
                    | exprs, toks -> expr :: exprs, toks
                | None, _ -> [], toks
            // pali followed by no in this context is bad grammar
            | _ -> failwith "TODO better fail message @ pCall"
        let args, toks = getArgs toks
        Some (Call (ID, args)), toks
    | _ -> None, toks

// *** STATEMENTS ***
type StmtToks = option<TLStmt> * Token list
type StmtParser = Token list -> StmtToks

let pBlock(toks: Token list): option<BlockType> * Token list = failwith "TODO"

// assignment
let pLi(toks: Token list): StmtToks =
    match pLocOrLit toks with
    | None, _ -> None, toks
    | Some (Lit _), toks ->
        failwith "PAKALA: pali Assign li ken sitelen ala tawa ijo awen!"
    | Some (var), toks ->
        match pExpr toks with
        | None, _ ->
            failwith "PAKALA: pali Assign ni li jo e ma li jo ala e ijo pi ma!"
        | Some expr, toks ->
            Some (Li (var, expr)), toks

// o statements
let poPiniTail(toks: Token list): StmtToks =
    match toks with
    | KepekenTok :: toks ->
        match pExpr toks with
        | Some exprOption, toks -> Some (Pini(Some exprOption)), toks
        | None, _ -> failwith "TODO write better failure here"
    | ETok :: SikeTok :: toks -> Some PiniSike, toks
    | _ -> None, toks

let poTail(toks: Token list): StmtToks =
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

let poStmt(toks: Token list): StmtToks =
    match toks with
    // there's an o!
    | OTok :: toks ->
        match poTail toks with
        | Some stmt, toks -> Some stmt, toks
        | None, _ ->
            failwith "PAKALA: nimi 'O' li wile e nimi pali anu nimi pini anu nimi sike!"
    // no o, not an oStmt
    | _ -> None, toks

// conditional
let pLa(origToks: Token list): StmtToks =
    // first make sure there's an expr
    match pExpr origToks with
    | Some expr, toks ->
        match toks with
        // there is a La
        | LaTok :: toks ->
            // if there is a La it must be followed by a block
            match pBlock toks with
            | Some block, toks ->
                failwith "TODO"
                // TODO else...
(*
 * An if-else needs to be greedy. We therefore need to find the final AnuTok
 * and 
 *)

            // no block?!
            | None, _ ->
                failwith "PAKALA: nimi La li wile e kulupu nimi Block!"
        // there is an expr but no La, so not a LaStmt
        | _ -> None, origToks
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

let pStmt(toks: Token list): StmtToks =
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
                // if it's not that then something's wrong
                failwith "PAKALA: kulupu nimi Stmt ni li seme?"

    (*pseq
        pIndent
        (pLi <|> poStmt)
        (fun (currIndent, stmt) ->
            failwith "TODO"
        )
    <!> "stmt"
    *)

(*
pBlockImpl :=
    pmany0
        (pleft pStmt pnl)
    |>> Block
    <!> "block"

let grammar = pleft (pleft pBlock pws0) peof <!> "grammar"
*)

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

    failwith "TODO"
    (*
    let i = (if doDebug then debug else prepare) input
    match grammar i with
    | Success(ast,_) -> 
        if doDebug then printfn "%A" ast
        Some ast
    | Failure(_,_) -> None
*)
