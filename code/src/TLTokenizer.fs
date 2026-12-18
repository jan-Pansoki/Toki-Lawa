module Tokenizer

open Combinator
open AST
open System.Collections.Generic

exception TokenError of string

// Stack for keeping track of indent for blocks
let indentStack = System.Collections.Generic.Stack<int>()
// Count to keep track of final dedents
let mutable finalDedents : Token list = []

// Padding, excluding newlines
let pad (p) = pbetween pwsNoNL0 p ((pmany1 ((pchar ',') <|> (pchar ':'))) <|> pwsNoNL0)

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
let tLinjaSitelen =
    tKeyword ("linja sitelen", LinjaSitelenTok)
let tSitelen: Parser<Token> =
    tKeyword ("sitelen", SitelenTok)
let tLinja: Parser<Token> =
    tKeyword ("linja", LinjaTok)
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
        ((pmany0 (pletter <|> pdigit <|> pchar ' ' <|> pchar '.' <|> pchar '?' <|> pchar '!')
            |>> stringify) |>> LitTok)
        (pchar '"')
        <!> "str"
let tID: Parser<Token> =
    pseq
        pupper
        (pmany0 (pletter <|> pdigit))
        (fun (c, cs) -> c::cs |> stringify |> IDTok)
        <!> "ID"
// main
let tOpen = tKeyword("open", OpenTok)
// keyword tokens
let tLi: Parser<Token> =
    tKeyword ("li", LiTok)
let tNi: Parser<Token> =
    tKeyword ("ni", NiTok)
let tPali: Parser<Token> =
    tKeyword ("pali", PaliTok)
let tO: Parser<Token> =
    tKeyword ("o", OTok)
let tPini: Parser<Token> =
    tKeyword ("pini", PiniTok)
let tLa: Parser<Token> =
    tKeyword ("la", LaTok)
let tAnu: Parser<Token> =
    tKeyword ("anu", AnuTok)
let tSike: Parser<Token> =
    tKeyword ("sike", SikeTok)
let tE: Parser<Token> =
    tKeyword ("e", ETok)
let tPi: Parser<Token> =
    tKeyword ("pi", PiTok)
let tKepeken: Parser<Token> =
    tKeyword ("kepeken", KepekenTok)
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
    tKeyword ("li anpa", AnpaTok)
let tSuli: Parser<Token> =
    tKeyword ("li suli", SuliTok)
let tSama: Parser<Token> =
    tKeyword ("li sama", SamaTok)
let tAla: Parser<Token> =
    tKeyword ("ala", AlaTok)
// built-in functions
let tToki: Parser<Token> =
    tKeyword ("toki", TokiTok)
let tPakala: Parser<Token> =
    tKeyword ("pakala", PakalaTok)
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
                    raise(TokenError("PAKALA: weka pi poka open ni li ike."))
                | true, i when i = currIndent ->
                    []
                | true, _ ->
                    indentStack.Pop() |> ignore
                    DedentTok :: findIndent()

            let toks = findIndent()
            finalDedents <- toks
            Some (DedentToks(toks))

// groupings to keep things sane
let tOp = tWan <|> tWeka <|> tMute <|> tKipisi <|> tAnpa <|> tSuli <|> tSama <|> tAla

let tType = tNanpa <|> tKen <|> tLinjaSitelen <|> tSitelen <|> tLinja

let tKey = tLon <|> tPowe <|> tLi <|> tNi <|> tPali <|> tO <|> tPini <|> tLa <|> tAnu <|> tSike <|> tE <|> tPi <|> tKepeken

let tBuiltin = tPakala <|> tToki

let tOther = tLit <|> tID


// lines to catch indents and newlines
let tLine: Parser<Token list> =
    pleft
        (pseq
            tIndent
            (pmany0 (
                tOpen <|> tOp <|> tType <|> tKey <|> tBuiltin <|> tOther
            ))
            (fun (indent, toks) ->
                match indent with
                | Some indent when toks.Length = 0 -> [indent]
                | Some indent -> match indent with
                                 | DedentToks (dedents) -> dedents @ toks
                                 | _ -> indent :: toks
                | None -> toks
            )
        )
        (pseq
            pwsNoNL0
            pnl
            id
        )
        <!> "Line"

let tInput = pleft (pmany0 tLine) peof <!> "Whole file"

// take a list of tokens and return block tokens where there are blocks
let blockify (toks: Token list) : Token list =
    // need this mutable to survive nuking after dedent is processed
    let mutable lifeAfterDedent : Token list = []
    
    let rec bfy (toks: Token list) : Token list =
        //if (not (List.isEmpty toks)) then printfn $"bfy: {toks.Head}"
        match toks with
        // this only exists because i have not implemented dedents well
        | DedentToks(ds) :: toks ->
            bfy (ds @ toks)
        | DedentTok :: toks ->
            // if there is a dedent, save the tail and terminate
            lifeAfterDedent <- toks
            []
        | IndentTok :: toks ->
            // if there is an indent, go until there is a dedent and process saved
            BlockTok (bfy toks) :: bfy lifeAfterDedent
        // otherwise just continue through the list
        | tok :: toks -> tok :: bfy toks
        // until the list ends, that is
        | [] -> []
    
    bfy toks

let tokenize (input: string) (doDebug: bool) =
    // push 0 onto indent stack, just to start
    indentStack.Push 0

    let i = (if doDebug then debug else prepare) input
    match tInput i with
    | Success(tokens,_) -> 
        // add dedents
        let tokens = tokens @ [finalDedents]
        if doDebug then printfn "\n\n**** pre-blockify ****\n\n%A" tokens
        // blockify
        let tokens = blockify (List.concat tokens)
        if doDebug then printfn "\n\n**** blockify ****\n\n%A" tokens
        Some tokens
    | Failure(_,_) ->
        raise(TokenError("PAKALA: nimi ike!"))

