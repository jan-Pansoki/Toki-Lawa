module AST

type TLType =
| Nanpa of int
| Sitelen of string
| Linja of TLType list

type Binop = TLExpr * TLExpr
and TLExpr =
| Ijo of TLType
| Wan of Binop
| Weka of Binop
| Mute of Binop
| Kipisi of Binop
| Anpa of Binop
| Suli of Binop
| Sama of Binop
