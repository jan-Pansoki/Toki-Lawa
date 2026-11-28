module AST

type TLType =
| Nanpa of int
| Sitelen of string
| Linja of TLType list

type BinExpr = TLExpr * TLExpr
and TLExpr =
| Ijo of TLType
| Wan of BinExpr
| Weka of BinExpr
| Mute of BinExpr
| Kipisi of BinExpr
| Anpa of BinExpr
| Suli of BinExpr
| Sama of BinExpr

(*
type Binop =
| wan = 0
| weka = 1
| mute = 2
| kipisi = 3
| anpa = 4
| suli = 5
| sama = 6
*)

//type BinopTail = string * TLExpr
