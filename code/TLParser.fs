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
let tlContext = Map.empty
tlContext.Add ("nanpa", (fun (s: string) -> Nanpa (int s))) |> ignore
tlContext.Add ("sitelen", (fun (s: string) -> Sitelen s)) |> ignore
tlContext.Add ("linja", (fun (s: string) -> failwith "TODO")) |> ignore

// Padding, excluding newlines
let pad (p) = pbetween pwsNoNL0 p pwsNoNL0

let pType: Parser<string -> TLType> = pad (pfresult(pstr "nanpa") tlContext["nanpa"]
                                        <|> pfresult(pstr "sitelen") tlContext["sitelen"]
                                        <|> pfresult(pstr "linja") tlContext["linja"]) 
                                        <!> "pType"

let pNum: Parser<string> = pmany1 pdigit |>> stringify <!> "num"
let pNanpaLit: Parser<string> = pseq (pchar '-') (pNum) (fun (_,n) -> "-" + n) <|> pNum <!> "nanpa"
let pSitelenLit: Parser<string> = pbetween (pchar '"') 
                                    (pseq pletter (pmany0 (pletter <|> pdigit) |>> stringify)
                                        (fun (c,cs) -> string(c) + cs)) 
                                    (pchar '"') <!> "sitelen"
let pLit: Parser<TLType> = pseq pType (pad (pNanpaLit <|> pSitelenLit))
                            (fun (cons, input) -> cons input) <!> "literal"

let pExpr, pExprImpl = recparser()
let pBinopOp: Parser<string> = pstr "wan" <|> pstr "weka" <|> pstr "mute" <|> pstr "kipisi" 
                            <|> pstr "anpa" <|> pstr "suli" <|> pstr "sama"
let pBinop: Parser<TLExpr> = pseq (pseq (pad pExpr) (pad (pBinopOp)) id) (pad pExpr)
                                (fun ((l, op), r) -> match op with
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
pExprImpl := pBinop 
            <|> (pLit |>> Ijo)
            <!> "expr"

let grammar = pleft pExpr peof

