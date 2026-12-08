namespace test

open System
open Microsoft.VisualStudio.TestTools.UnitTesting
open CS334

[<TestClass>]
type Test1 () =

    [<TestMethod>]
    member this.PlusOneAndTwo () =
        let prog = "(plus 1 2)"
        let ast_maybe = parse prog
        match ast_maybe with
        | Some ast ->
            let actual = eval ast
            let expected = 3
            printfn "***** DIAGNOSTIC %A *******" ast
            Assert.AreEqual(expected, actual)
        | None ->
            Assert.IsTrue false

    [<TestMethod>]
    member this.ReadingInvalidProgramFails () =
        let prog = System.IO.File.ReadAllText "prog1.plus"
        let ast_maybe = parse prog
        match ast_maybe with
        | Some ast ->
            Assert.IsTrue false
        | None ->
            Assert.IsTrue true

