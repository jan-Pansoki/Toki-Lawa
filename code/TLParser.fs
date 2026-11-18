module Parser

open Combinator
open AST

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
type Context = Map<string,string->TLType>

// Padding, excluding newlines
//let pad (p) = pbetween pwsNoNL0 p pwsNoNL0
let pad (p) = pbetween pws0 p pws0

let pType (tlContext: Context) : Parser<string -> TLType> = pad (
        (pstr "nanpa" |>> fun s -> tlContext[s])
        <|> (pstr "sitelen" |>> fun s -> tlContext[s])
        <|> (pstr "linja" |>> fun s -> tlContext[s])
                                                            ) <!> "pType"

let pNum: Parser<string> = pmany1 pdigit |>> stringify <!> "num"
let pNanpaLit: Parser<string> = pseq (pchar '-') (pNum) (fun (_,n) -> "-" + n) <|> pNum <!> "nanpa"
let pSitelenLit: Parser<string> = pbetween (pchar '"') 
                                    (pseq pletter (pmany0 (pletter <|> pdigit) |>> stringify)
                                        (fun (c,cs) -> string(c) + cs)) 
                                    (pchar '"') <!> "sitelen"
let pLit (tlContext: Context) : Parser<TLType> = pseq (pType tlContext) (pad (pNanpaLit <|> pSitelenLit)) (fun (cons, input) -> cons input) <!> "literal"

let pExpr, pExprImpl (tlContext: Context) = recparser()
let pBinopOp: Parser<string> = pstr "wan" <|> pstr "weka" <|> pstr "mute" <|> pstr "kipisi" 
                            <|> pstr "anpa" <|> pstr "suli" <|> pstr "sama"
let pBinop (tlContext: Context) : Parser<TLExpr> = pseq (pseq (pad pExpr tlContext) 
                                                   (pad (pBinopOp)) id) (pad pExpr tlContext)
                                                   (fun ((l, op), r) -> 
                                                    match op with
                                                    | "wan" -> Wan (l,r)
                                                    | "weka" -> Weka (l,r)
                                                    | "mute" -> Mute (l,r)
                                                    | "kipisi" -> Kipisi (l,r)
                                                    | "anpa" -> Anpa (l,r)
                                                    | "suli" -> Suli (l,r)
                                                    | "sama" -> Sama (l,r)
                                                    | _ -> failwith "TODO"
                                                   )
                                                    <!> "binop"
pExprImpl := (pLit tlContext |>> Ijo)
            <|> pBinop tlContext
            <!> "expr"

let grammar (tlContext: Context) = pleft pExpr tlContext peof

let parse (input: string) (doDebug: bool) =
    let tlContext: Context = Map.empty
    tlContext.Add ("nanpa", (fun (s: string) -> Nanpa (int s))) |> ignore
    tlContext.Add ("sitelen", (fun (s: string) -> Sitelen s)) |> ignore
    tlContext.Add ("linja", (fun (s: string) -> failwith "TODO")) |> ignore
    println"%A" tlContext.Keys

    let i = (if doDebug then debug else prepare) input
    match grammar i tlContext with
    | Success(ast,_) -> Some ast
    | Failure(_,_) -> None

