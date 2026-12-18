module AST

type Token =
// type tokens
| NanpaTok
| KenTok
| LinjaSitelenTok
| SitelenTok
| LinjaTok
// literal tokens
| LonTok
| PoweTok
| LitTok of string
| IDTok of string
// keyword tokens
| LiTok
| NiTok
| PaliTok
| OTok
| PiniTok
| LaTok
| AnuTok
| SikeTok
| ETok
| PiTok
| KepekenTok
// operators
| WanTok
| WekaTok
| MuteTok
| KipisiTok
| AnpaTok
| SuliTok
| SamaTok
| AlaTok
// built-in functions
| PakalaTok
| TokiTok
// indent and dedent tokens
| IndentTok
| DedentTok
| DedentToks of Token list
| BlockTok of Token list
// special token for open
| OpenTok

type TLType =
| Nanpa of int
| Ken of bool
| Sitelen of char
| LinjaSitelen of string
| Linja of TLType array

type BinExpr = TLExpr * TLExpr
and TLExpr =
| Lit of TLType
| Wan of BinExpr
| Weka of BinExpr
| Mute of BinExpr
| Kipisi of BinExpr
| Anpa of BinExpr
| Suli of BinExpr
| Sama of BinExpr
| Var of varType: TLType * name: string
| CallExpr of CallType
and CallType =
| Call of name: string * args: (TLExpr list)

type ValType =
| ArrLoc of string * TLExpr
| VarLoc of string
| LitVal of string

type BlockType =
| Block of TLStmt list
and TLStmt =
| Li of name: TLExpr * e: TLExpr
| CallStmt of CallType
| Pini of value: option<TLExpr>
| La of cond: TLExpr * la: TLStmt * anu: option<TLStmt>
| Sike of BlockType
| PiniSike
| BlockStmt of BlockType
| BuiltinCall of Token * args: (TLExpr list)
| PaliDecl of paliType: option<TLType> * name: string * args: (TLExpr list) * block: BlockType 

type Program = TLStmt list

