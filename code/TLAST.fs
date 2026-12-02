module AST

type KenType =
    | lon  = 0
    | powe = 1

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
| Var of varType: (string->TLType) * name: string
| Li of name: TLExpr * e: TLExpr
| Block of TLExpr list

type ValType =
| ArrLoc of string * TLExpr
| VarLoc of string
| LitVal of string
