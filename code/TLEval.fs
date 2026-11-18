module Eval

open AST
open System

type Env = Map<string,TLExpr>

let rec eval (e: TLExpr) (env: Env) = None
