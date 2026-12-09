module Tokenizer

open Combinator
open AST
open System.Collections.Generic

// Stack for keeping track of indent for blocks
let indentStack = System.Collections.Generic.Stack<int>()
// Count to keep track of final dedents
let mutable finalDedents : Token list = []

// Padding, excluding newlines
let pad (p) = pbetween pwsNoNL0 p ((pmany1 (pchar ',')) <|> pwsNoNL0)

// calls

let tKeyword (k: string, t: Token) =
    pfresult
        (pad
            (pstr k))
        t
    <!> "t" + k

let tNanpa: Parser<Token> =
    tKeyword ("nanpa", NanpaTok)
let tKen: Parser<Token> =
    tKeyword ("ken", KenTok)
let tSitelen: Parser<Token> =
    tKeyword ("sitelen", SitelenTok)
let tLinja: Parser<Token> =
    tKeyword ("nanpa", LinjaTok)
// literal tokens
let tLon: Parser<Token> =
    tKeyword ("lon", LonTok)
let tPowe: Parser<Token> =
    tKeyword ("powe", PoweTok)
let tLit: Parser<Token> =
    // num
    pseq
        ((pchar '-' |>> Some) <|> (presult None))
        (pmany1 pdigit |>> stringify)
        (fun (minus, num) ->
            match minus with
            | Some _ -> LitTok ("-" + num)
            | None -> LitTok num)
        <!> "num"
    // char
    <|> pbetween
        (pchar ''')
        (((pletter |>> string) <|> (pdigit |>> string)) |>> LitTok)
        (pchar ''')
        <!> "char"
    // str
    <|> pbetween
        (pchar '"')
        ((pmany0 (pletter <|> pdigit) |>> stringify) |>> LitTok)
        (pchar '"')
        <!> "str"
let tID: Parser<Token> =
    pseq
        pupper
        (pmany0 (pletter <|> pdigit))
        (fun (c, cs) -> c::cs |> stringify |> IDTok)
        <!> "ID"
// keyword tokens
let tLi: Parser<Token> =
    tKeyword ("li", LiTok)
let tNi: Parser<Token> =
    tKeyword ("ni", NiTok)
let tPali: Parser<Token> =
    tKeyword ("pali", PaliTok)
let tO: Parser<Token> =
    tKeyword ("O", OTok)
let tPini: Parser<Token> =
    tKeyword ("pini", PiniTok)
let tLa: Parser<Token> =
    tKeyword ("la", LaTok)
let tSike: Parser<Token> =
    tKeyword ("sike", SikeTok)
let tE: Parser<Token> =
    tKeyword ("E", ETok)
let tPi: Parser<Token> =
    tKeyword ("pi", PiTok)
let tKepeken: Parser<Token> =
    tKeyword ("kepeken", PiTok)
// operators
let tWan: Parser<Token> =
    tKeyword ("wan", WanTok)
let tWeka: Parser<Token> =
    tKeyword ("weka", WekaTok)
let tMute: Parser<Token> =
    tKeyword ("mute", MuteTok)
let tKipisi: Parser<Token> =
    tKeyword ("kipisi", KipisiTok)
let tAnpa: Parser<Token> =
    tKeyword ("anpa", AnpaTok)
let tSuli: Parser<Token> =
    tKeyword ("suli", SuliTok)
let tSama: Parser<Token> =
    tKeyword ("sama", SamaTok)
let tAla: Parser<Token> =
    tKeyword ("ala", AlaTok)
// whitespace
let tIndent: Parser<option<Token>> =
    pmany0 (pchar ' ') <!> "indent" |>> fun (spaces: char list) ->
        let currIndent = spaces.Length
        let prevIndent = indentStack.Peek()
        // if indent is equal nothing happens
        if currIndent = prevIndent then None
        // if indent is greater then indent and emit a token
        else if currIndent > prevIndent then
            indentStack.Push(currIndent)
            Some IndentTok
        // if indent is less then search
        else
            let rec findIndent() : Token list =
                match indentStack.TryPeek() with
                | false, _ ->
                    failwith "bad dedent"
                | true, 0 ->
                    []
                | true, _ ->
                    if currIndent = indentStack.Pop() then []
                    else DedentTok :: findIndent()

            let toks = findIndent()
            finalDedents <- toks
            Some (DedentToks(toks))

let tLine: Parser<Token list> =
    pleft
        (pseq
            tIndent
            (pmany1 (tNanpa <|> tKen <|> tSitelen <|> tLinja <|> tLon <|> tPowe
            <|> tLi <|> tNi <|> tPali <|> tO <|> tPini <|> tLa <|> tSike <|> tE
            <|> tPi <|> tKepeken <|> tWan <|> tWeka <|> tMute <|> tKipisi
            <|> tAnpa <|> tSuli <|> tSama <|> tAla <|> tLit <|> tID)
            )
            (fun (indent, toks) ->
                match indent with
                | Some tok when toks.Length = 0 ->
                    printfn "no toks but indent: %A" tok
                    [tok]
                | Some tok -> match tok with
                              | DedentToks (dedents) -> dedents @ toks
                              | _ -> tok :: toks
                | None -> toks
            )
        )
        pnl
        <!> "Line"

let tInput = pleft (pmany0 tLine) peof <!> "Whole file"

// take a list of tokens and return block tokens where there are blocks
let rec blockify (toks: Token list): Token list * Token list =
    match toks with
    | IndentTok :: toks ->
        printfn "consuming IndentTok"
        // on indent, blockify toks until a dedent stops it
        match blockify toks with
        | blockToks, tail -> // blockToks is tokens going into block, tail is all after
            printfn "found blockToks: %A\ntoks: %A" blockToks tail
            match blockify tail with
            | tailToks, tailTail ->
                printfn "tailToks: %A\ntailTail: %A" tailToks tailTail
                BlockTok(blockToks) :: tailTail, []
    | DedentTok :: tail ->
        // stop the list, pass up remaining tokens
        printfn "consuming dedent, tail: %A" tail
        [], tail
    | [] ->
        [], []
    | tok :: tail ->
        printfn "consuming %A, tail: %A" tok tail
        match blockify tail with
        | tailToks, _ -> tok :: tailToks, tail

let tokenize (input: string) (doDebug: bool) =
    // push 0 onto indent stack, just to start
    indentStack.Push 0

    let i = (if doDebug then debug else prepare) input
    match tInput i with
    | Success(tokens,_) -> 
        // add dedents
        let tokens = tokens @ [finalDedents]
        if doDebug then printfn "**** pre-blockify:\n%A" tokens
        // blockify
        let tokens, _ = blockify (List.concat tokens)
        if doDebug then printfn "**** blockify:\n%A" tokens
        Some tokens
    | Failure(_,_) -> failwith "PAKALA: nimi ike!"

