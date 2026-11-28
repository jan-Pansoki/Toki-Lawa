module Parser

open Combinator
open AST
open System.Collections.Generic

(*
 *  program   ::= funcDecl*
 *  funcDecl  ::= pali [type] ID (kepeken formal)* li ni:
 *  formal    ::= type ID
 *
 *  type      ::= nanpa | sitelen | linja type
 *
 *  block     ::= varDecl* stmt* : (defined by whitespace)
 *  varDecl   ::= type ID li (expr | lon)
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
 *             |  call
 *             |  pini pi ni: call
 *             |  expr binop expr
 *             |  expr unop
 *             |  literal
 *
 *  call      ::= o pali ID (e expr)*
 *
 *  location  ::= type ID 
 *             |  kulupu type ID lon expr
 *
 *  binop     ::= wan | weka | mute | kipisi | anpa | suli | sama
 *  unop      ::= ala
 *
 *  literal   ::= nanpa [0-9]+ | sitelen "[a-zA-Z][a-zA-Z0-9]*"
 *
 *  ID ::= [A-Z][a-z]*
 *)

// Context for types
type Context = Dictionary<string,string->TLType>
let tlContext = Dictionary<string,string->TLType>()

// Padding, excluding newlines
//let pad (p) = pbetween pwsNoNL0 p pwsNoNL0
let pad (p) = pbetween pws0 p pws0

let pType: Parser<string -> TLType> = pad (
        (pstr "nanpa" |>> fun s -> 
            match tlContext.TryGetValue(s) with
            | true, v -> v
            | false, _ -> 
                printfn "Couldn't find key '%s'" s
                exit 1
        )
        <|> (pstr "sitelen" |>> fun s -> tlContext[s])
        <|> (pstr "linja" |>> fun s -> tlContext[s])
                                            ) <!> "pType"

let pNum: Parser<string> =
    pmany1 pdigit |>> stringify <!> "num"
let pNanpaLit: Parser<string> =
    pseq (pchar '-') (pNum) (fun (_,n) -> "-" + n) <|> pNum <!> "nanpa"
let pSitelenLit: Parser<string> =
    pbetween (pchar '"')
        (pseq pletter (pmany0 (pletter <|> pdigit) |>> stringify)
            (fun (c,cs) -> string(c) + cs))
        (pchar '"')
    <!> "sitelen"

let pLit: Parser<TLExpr> = pad (
    pseq
        (pType)
        (pad (pNanpaLit <|> pSitelenLit))
        (fun (cons, input) -> cons input)
        |>> Ijo
    <!> "literal"
    )

let pExpr, pExprImpl = recparser()

// binops
let pBinopAddOp: Parser<TLExpr * TLExpr->TLExpr> = pad (
    pfresult (pstr "wan") Wan
    <|> pfresult (pstr "weka") Weka
    )
 
let pBinopMulOp: Parser<TLExpr * TLExpr->TLExpr> = pad (
    pfresult (pstr "mute") Mute
    <|> pfresult (pstr "kipisi") Kipisi
    )
 
let pBinopComOp: Parser<TLExpr * TLExpr->TLExpr> = pad (
    pfresult (pstr "anpa") Anpa
    <|> pfresult (pstr "suli") Suli
    <|> pfresult (pstr "sama") Sama
    )

(*
 * Takes a list of TLExprs and associated builders,
 * then plugs them in to create a single left-associative TLExpr for binary ops
 *)
let binaryHelper(head: TLExpr, exprs: (TLExpr * (TLExpr * TLExpr->TLExpr)) list) : TLExpr =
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

let pexprPrimary: Parser<TLExpr> =
    pLit

let pBinopCom: Parser<TLExpr> =
    pseq
        pexprPrimary
        (pmany0 (pseq pBinopComOp pexprPrimary (fun (builder, expr) -> (expr, builder))))
        (fun (e, es) -> binaryHelper(e, es))

let pBinopMul: Parser<TLExpr> =
    pseq
        pBinopCom
        (pmany0 (pseq pBinopMulOp pBinopCom (fun (builder, expr) -> (expr, builder))))
        (fun (bc, bcs) -> binaryHelper(bc, bcs))

let pBinopAdd: Parser<TLExpr> =
    pseq
        pBinopMul
        (pmany0 (pseq pBinopAddOp pBinopMul (fun (builder, expr) -> (expr, builder))))
        (fun (bm, bms) -> binaryHelper(bm, bms))

let pBinop: Parser<TLExpr> = pad pBinopAdd <!> "binop"

pExprImpl := pBinop
            <!> "expr"

let pExprs: Parser<TLExpr list> = pmany1 pExpr 

let grammar = pleft pExprs peof <!> "grammar"

let parse (input: string) (doDebug: bool) =
    tlContext.Add ("nanpa", (fun (s: string) -> Nanpa (int s))) |> ignore
    tlContext.Add ("sitelen", (fun (s: string) -> Sitelen s)) |> ignore
    tlContext.Add ("linja", (fun (s: string) -> failwith "TODO")) |> ignore
    //printfn "%A" tlContext.Keys

    let i = (if doDebug then debug else prepare) input
    match grammar i with
    | Success(ast,_) -> Some ast
    | Failure(_,_) -> None

