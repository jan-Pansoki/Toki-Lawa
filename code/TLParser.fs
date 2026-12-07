module Parser

open Combinator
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

// Stack for keeping track of indent for blocks
let indentStack = Stack<IndentType>()

// Padding, excluding newlines
let pad (p) = pbetween pwsNoNL0 p pwsNoNL0
//let pad (p) = pbetween pws0 p pws0

// calls

// *** EXPRESSIONS ***

// recursive parsers, as needed
let pExpr, pExprImpl = recparser()

let pType: Parser<string->TLType> = pad (
    (pstr "nanpa"
    <|> pstr "sitelen"
    <|> pstr "linja sitelen"
    <|> pstr "linja")
    |>> fun s ->
        match tlContext.TryGetValue(s) with
        | true, v -> v
        | false, _ -> 
            printfn "Couldn't find key '%s'" s
            exit 1
                                          ) <!> "pType"

// *** literals and locations ***

let pNum: Parser<string> =
    pmany1 pdigit |>> stringify <!> "num"
let pNanpaLit: Parser<string> =
    pseq (pchar '-') (pNum) (fun (_,n) -> "-" + n) <|> pNum <!> "nanpa"
let pSitelenLit: Parser<string> =
    pbetween (pchar ''' <|> pchar '"')
        (pletter |>> string)
        (pchar ''' <|> pchar '"')
    <!> "sitelen"
let pLinjaSitelenLit: Parser<string> =
    pbetween (pchar '"')
        (pseq pletter (pmany0 (pletter <|> pdigit) |>> stringify)
            (fun (c,cs) -> string(c) + cs))
        (pchar '"')
    <!> "linja sitelen"
let pKen: Parser<string> =
    pstr "ken" <|> pstr "powe"

let pID: Parser<string> =
    pseq
        pupper
        (pmany0 (pletter <|> pdigit))
        (fun (c, cs) -> c::cs |> stringify)

let pCall: Parser<CallType> =
    pseq
        (pright
            (pad(pstr "pali"))
            pID)
        (pmany0
            (pright
                (pad(pchar 'e'))
                pExpr))
        (fun (ID, args) -> Call (ID, args))

let pmaybeArr: Parser<option<TLExpr>> =
    pright
        (pad (pstr "lon"))
        pExpr |>> Some
    <|> presult None

let pLit: Parser<ValType> =
    pad (
        pNanpaLit <|> pSitelenLit <|> pLinjaSitelenLit) |>> LitVal
    <!> "literal"

let pVal: Parser<ValType> =
    pseq
        pID
        pmaybeArr
        (fun (valID, arrLoc) ->
            match arrLoc with
            // array case
            | Some loc ->
                ArrLoc (valID, loc)
            // non-array case
            | None ->
                VarLoc valID
        )
    <|> pLit
    <!> "val"

let pLocOrLit: Parser<TLExpr> =
    pseq
        pType
        pVal
        (fun (itemType, itemVal) ->
            match itemVal with
            | ArrLoc (arr, loc) -> failwith "TODO"
            | VarLoc varID -> Var (itemType, varID)
            | LitVal lit -> Lit (itemType lit)
        )

// binops
let pBinopAddOp: Parser<TLExpr * TLExpr->TLExpr> = pad (
    pfresult (pstr "wan") Wan
    <|> pfresult (pstr "weka") Weka
)
 
let pBinopMulOp: Parser<TLExpr * TLExpr->TLExpr> = pad (
    pfresult (pstr "mute") Mute
    <|> pfresult (pstr "kipisi") Kipisi
)
 
let pBinopComOp: Parser<TLExpr * TLExpr->TLExpr> =
    pright
        (pad (pstr "li"))
        (pad (
            pfresult (pstr "anpa") Anpa
            <|> pfresult (pstr "suli") Suli
            <|> pfresult (pstr "sama") Sama
        ))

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
    pLocOrLit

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

//let pExprs: Parser<TLExpr list> = pmany1 pExpr

// *** STATEMENTS ***
let pBlock, pBlockImpl = recparser()

// assignment
let pLi: Parser<TLStmt> = pad(
    pseq
        pLocOrLit
        (pright (pad (pstr "li")) pExpr)
        (fun (locOrLit, expr) ->
    match locOrLit with
    | Lit _ -> failwith "PAKALA: pali Assign li ken sitelen ala tawa ijo awen!"
    | Var (_,_) -> Li (locOrLit, expr)
    | _ -> failwith "PAKALA: nasa li lon!"
        )
)

// o statements
let poPiniTail: Parser<TLStmt> =
    pright
        (pstr "kepeken") pExpr
        |>> fun (expr) -> Pini(Some(expr))
    <|> pfresult (pstr "e sike") PiniSike
    <|> pfresult pws0 (Pini None)

let poTail: Parser<TLStmt> = pad(
    pCall |>> CallStmt
    <|> pright (pad (pstr "pini")) poPiniTail
    <|> ((pright (pad (pstr "sike e ni:")) pBlock) |>> Sike)
)

let poStmt: Parser<TLStmt> = pad(
    pright
        (pad (pchar 'o'))
        poTail
)

// conditional
let pLa: Parser<TLStmt> =
    pseq
        (pseq
            (pleft
                pExpr
                (pad(pstr "la,")))
            pBlock
            (fun (cond: TLExpr, block: BlockType) ->
                fun (anu: option<BlockType>) -> La (cond, block, anu)))
        (((pright (pad(pstr "anu")) pBlock) |>> Some) <|> presult option<BlockType>.None)
        (fun (builder, anu) -> builder anu)


let pIndent: Parser<int> =
    pmany0 (pchar ' ') |>> fun (spaces: char list) -> spaces.Length

let pStmt: Parser<TLStmt> =
    pseq
        pIndent
        (pLi <|> poStmt)
        (fun (currIndent, stmt) ->
    // start by defining an indent token to push (matching based on stmt)
    let indentTok =
        match stmt with
        // only a couple statements expect indents
        | Sike (_) | La (_) -> Indent (currIndent, true)
        | _ -> Indent (currIndent, false)
    // check current indent against head of list
    let prevIndent, blockExpected =
        match indentStack.Peek() with
        | Indent (level, blockExpected) -> level, blockExpected
    // currIndent > prevIndent?
    if currIndent > prevIndent then
        // if a block wasn't expected then we have an error
        if not blockExpected then
            failwith "PAKALA: poka open ni li suli ike!"
        else
            failwith "TODO" 
    // currIndent < prevIndent?
    else if currIndent < prevIndent then
        // keep popping until found
        let rec findIndent(indentToCheck: IndentType): unit =
            match indentToCheck with
            // if we're at zero then we didn't find it (and that's bad)
            | Indent(0, _) -> failwith "PAKALA: poka open ni li sona ala!"
            | Indent(prevLevel, _) ->
            // if we find it we are good (and can stop)
                if prevLevel = currIndent then
                    ()
            // otherwise continue popping off the stack
                else 
                    findIndent (indentStack.Pop())
        findIndent (indentStack.Peek())
    // currIndent = prevIndent then we fine
    indentStack.Push indentTok
    stmt
        )
    <!> "stmt"

pBlockImpl :=
    pmany0
        (pleft pStmt pnl)
    |>> Block
    <!> "block"

let grammar = pleft (pleft pBlock pws0) peof <!> "grammar"

let parse (input: string) (doDebug: bool) =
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

    // push 0 onto indentStack
    indentStack.Push (Indent (0, false))

    let i = (if doDebug then debug else prepare) input
    match grammar i with
    | Success(ast,_) -> 
        if doDebug then printfn "%A" ast
        Some ast
    | Failure(_,_) -> None

