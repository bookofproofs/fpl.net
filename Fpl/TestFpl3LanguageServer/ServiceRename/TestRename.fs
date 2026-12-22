namespace TestFpl3LanguageServer.ServiceRename

open System
open System.IO
open Microsoft.VisualStudio.TestTools.UnitTesting
open OmniSharp.Extensions.LanguageServer.Protocol.Models
open Fpl2Interpreter.SymbolTable.Storage.Heap
open Fpl3LanguageServer.ServiceRename.RenameCore
open TestFpl3LanguageServer.Helpers.SampleFpl

[<TestClass>]
type TestRename() =

    /// <summary>
    /// Converts a 0-based LSP position into an offset inside the text.
    /// </summary>
    let offsetOf (text: string) (position: Position) : int =
        let mutable offset = 0
        for _ in 1 .. position.Line do
            offset <- text.IndexOf('\n', offset) + 1
        offset + position.Character

    /// <summary>
    /// Returns the text covered by an LSP range.
    /// </summary>
    let rangeText (text: string) (range: Range) : string =
        let start = offsetOf text range.Start
        let finish = offsetOf text range.End
        text.Substring(start, finish - start)

    // group 1 and 2 (variables and axioms): the first version of the rename service
    [<DataRow("01", "axiom A1", 0, "A1", 1)>]
    [<DataRow("01a", "byax A1", 5, "A1", 1)>]
    [<DataRow("V01", "x, y:", 0, "x", 2)>]
    [<DataRow("V01a", "(x ⇒ (y ⇒ x))", 1, "x", 2)>]
    [<DataRow("V01b", "y ⇒ x", 4, "x", 2)>]
    [<DataRow("V01c", "x ⇒ x", 0, "x", 2)>]
    [<DataRow("V01d", "x ⇒ x", 4, "x", 2)>]
    [<TestMethod>]
    member _.TestPrepareRename(no: string, cursorAnchor: string, cursorOffset: int, expectedName: string, where: int) =

        let (cursorLine, cursorColumn, cursorNode) = assertPrepareWorked cursorAnchor cursorOffset where

        Assert.IsTrue(cursorNode.IsSome, $"No node found at {cursorLine}:{cursorColumn} at code #{where}.")

        match prepareRenameAt File.ReadAllText cursorNode.Value cursorLine cursorColumn with
        | Result.Error message ->
            Assert.Fail($"prepareRename rejected '{cursorAnchor}' (case {no}): {message}")
        | Result.Ok(path, range) ->
            let text = File.ReadAllText path
            Assert.AreEqual<string>(expectedName, rangeText text range, $"Identifier range differs for case {no}.")

    // rows mirror TestFindReferences.fs and TestGoToDefinition.fs
    // columns: no, cursorAnchor, cursorOffset, newName, expectedEditCount, where
    // expectedEditCount is the number of nodes that find-references returns for the same cursor
    [<DataRow("01", "axiom A1", 0, "Ax1", 3, 1)>]
    [<DataRow("01a", "byax A1", 5, "Ax1", 3, 1)>]
    [<DataRow("02", "theorem T1", 0, "Renamed", 4, 1)>]
    [<DataRow("02a", "cor T1$2", 0, "Renamed$1", 3, 1)>]
    [<DataRow("03", "inf ModusPonens", 0, "Renamed", 5, 1)>]
    [<DataRow("03a", "byinf ModusPonens", 0, "Renamed", 5, 1)>]
    // find references to arguments that have justifications
    [<DataRow("04", "6 |-", 0, "Renamed", 2, 1)>]
    [<DataRow("04a", "6.", 0, "Renamed", 2, 1)>]
    [<DataRow("05", "4. byax A1 |-", 0, "Renamed", 3, 1)>]
    [<DataRow("05a", "T1$1:4", 0, "T1$1:Renamed", 3, 1)>]
    // find references to arguments that have no justifications
    [<DataRow("06", "1,2, byinf ModusPonens |-", 0, "Renamed", 3, 1)>]
    [<DataRow("06a", "1:", 0, "Renamed", 3, 1)>]
    // cross-file referencing
    [<DataRow("07", "lem Le", 0, "Renamed", 3, 1)>]
    [<DataRow("07a", "Le, Pr", 0, "Renamed", 2, 2)>]
    [<DataRow("08", "conj Co", 0, "Renamed", 3, 1)>]
    [<DataRow("08a", "byconj Co", 0, "Renamed", 3, 2)>]
    [<DataRow("09", "cor Le$1", 0, "Renamed$1", 5, 2)>]
    [<DataRow("09a", "bycor Le$1", 0, "Renamed$1", 3, 2)>]
    [<DataRow("10", "cor Le$1$2", 0, "Renamed$1", 5, 2)>]
    [<DataRow("10a", "bycor Le$1$2", 0, "Renamed$1", 3, 2)>]
    // group 1: variables
    [<DataRow("V01", "x, y:", 0, "z", 5, 2)>]
    [<DataRow("V01a", "(x ⇒ (y ⇒ x))", 1, "z", 5, 2)>]
    [<DataRow("V01b", "y ⇒ x", 4, "z", 5, 2)>]
    [<DataRow("V01c", "x ⇒ x", 0, "z", 5, 2)>]
    [<DataRow("V01d", "x ⇒ x", 4, "z", 5, 2)>]
    // group 2: predicate and byDef
    [<DataRow("P01", "pred Q", 5, "Renamed", 3, 2)>]
    [<DataRow("P01a", "Q(f)", 0, "Renamed", 3, 2)>]
    [<DataRow("P01b", "bydef Q", 6, "Renamed", 3, 2)>]
    // group 3: functional term
    [<DataRow("F01", "def func Id", 4, "Renamed", 2, 2)>]
    [<DataRow("F01a", "Id(true)", 1, "Renamed", 2, 2)>]
    // classes
    [<DataRow("C01", "class Cls", 0, "Renamed", 4, 2)>]
    [<DataRow("C01a", "Sub : Cls", 6, "Renamed", 4, 2)>]
    [<DataRow("C02", "cl Cl1", 3, "Renamed", 2, 2)>]
    [<DataRow("C02a", "z:Cl1", 3, "Renamed", 2, 2)>]
    // group 9: properties
    [<DataRow("Pp01", "prty pred PropP(", 10, "Renamed", 2, 2)>]
    [<DataRow("Pp01a", "x.PropP()", 2, "Renamed", 2, 2)>]
    [<DataRow("Pp02", "prty func PropF(", 10, "Renamed", 2, 2)>]
    [<DataRow("Pp02a", "x.PropF()", 2, "Renamed", 2, 2)>]
    // group 10: extensions
    [<DataRow("Ext01", "ext Digits", 4, "Renamed", 2, 2)>]
    [<DataRow("Ext01a", "@1}", 0, "3", 2, 2)>]
    // group 11: array type occurrences
    [<DataRow("Arr01", "cl ArrCl", 3, "Renamed", 3, 2)>]
    [<DataRow("Arr01a", "*ind[ArrCl]", 5,  "Renamed", 3, 2)>]
    [<DataRow("Arr01b", "*ArrCl[ind]", 2,  "Renamed", 3, 2)>]
    // group 12: array type occurrences with index references
    [<DataRow("Arr02", "cl ArrIdx", 3, "Renamed", 2, 2)>]
    [<DataRow("Arr02a", "i:ArrIdx", 3, "Renamed", 2, 2)>]
    // group 13: array variable references
    [<DataRow("Arr03", "x:*pred[ind,ind]", 0, "z", 3, 2)>]
    [<DataRow("Arr03a", "x[i,j]:=x[j,i]", 0, "z", 3, 2)>]
    [<DataRow("Arr03b", "x[i,j]:=x[j,i]", 8, "z", 3, 2)>]
    // constructors
    [<DataRow("Co1", "ctor Cls()", 6, "Renamed", 3, 2)>]
    [<DataRow("Co1a", "x:=Cls()", 4, "Renamed", 3, 2)>]
    [<DataRow("Co1b", "base.Cls()", 6, "Renamed", 3, 2)>]
    // group 6: proposition
    [<DataRow("PR01", "prop Pr", 5, "Renamed", 2, 1)>]
    [<DataRow("PR01a", "Le, Pr |-", 4, "Renamed", 2, 2)>]

    // infix operation
    [<DataRow("I01x", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "Renamed", 3, 2)>]
    [<DataRow("I01", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "⇒", 3, 2)>]
    [<DataRow("I01a", "x => y", 2, "⇒", 3, 2)>]
    [<DataRow("I01b", "y => z", 3, "⇒", 3, 2)>]
    [<DataRow("I01c", "Inf(x,Inf(y,z))", 0, "Renamed", 3, 2)>]
    [<DataRow("I01d", "Inf(x,Inf(y,z))", 6, "Renamed", 3, 2)>]

    // postfix operation
    [<DataRow("Pos01x", """def func Post(a: obj) -> obj postfix "'""", 9, "Renamed", 2, 2)>]
    [<DataRow("Pos01", """def func Post(a: obj) -> obj postfix "'""", 38, "!", 2, 2)>]
    [<DataRow("Pos01a", "x'", 1, "!", 2, 2)>]
    [<DataRow("Pos01b", "Post(x)", 0, "Renamed", 2, 2)>]

    // prefix operation
    [<DataRow("Pre01x", """def func Pref(a: obj) -> obj prefix "-""", 9, "Renamed", 2, 2)>]
    [<DataRow("Pre01", """def func Pref(a: obj) -> obj prefix "-""", 37, "~", 2, 2)>]
    [<DataRow("Pre01a", "-x", 0, "~", 2, 2)>]
    [<DataRow("Pre01b", "Pref(x)", 0, "Renamed", 2, 2)>]

    // symbol operation
    [<DataRow("Sym01x", """def cl Cl2 symbol "∅""", 7, "Renamed", 3, 2)>]
    [<DataRow("Sym01", """def cl Cl2 symbol "∅""", 19, "∠", 3, 2)>]
    [<DataRow("Sym01a", "∅ = ∅", 0, "∠", 3, 2)>]
    [<DataRow("Sym01b", "∅ = ∅", 4, "∠", 3, 2)>]
    [<DataRow("Sym01c", "Cl2 = Cl2", 0, "Renamed", 3, 2)>]
    [<DataRow("Sym01d", "Cl2 = Cl2", 7, "Renamed", 3, 2)>]

    // group 14: is operator
    [<DataRow("IS01", "cl IsCl", 3, "Renamed", 2, 2)>]
    [<DataRow("IS01a", "is(x,IsCl)", 5, "Renamed", 2, 2)>]
    [<TestMethod>]
    member _.TestRename(no: string, cursorAnchor: string, cursorOffset: int, newName: string, expectedCount: int, where: int) =

        let (cursorLine, cursorColumn, cursorNode) = assertPrepareWorked cursorAnchor cursorOffset where

        Assert.IsTrue(cursorNode.IsSome, $"No node found at {cursorLine}:{cursorColumn} at code #{where}.")

        // the identifier that the rename must replace, as reported by prepareRename, along with its
        // path and range so that we can identify the one edit that corresponds to the cursor itself.
        let cursorPath, cursorRange, oldName =
            match prepareRenameAt File.ReadAllText cursorNode.Value cursorLine cursorColumn with
            | Result.Ok(path, range) -> path, range, rangeText (File.ReadAllText path) range
            | Result.Error message -> failwith $"prepareRename rejected '{cursorAnchor}' (case {no}): {message}"
        let myEdits = renameEdits File.ReadAllText cursorNode.Value cursorLine cursorColumn heap.SymbolTable.Nodes newName
        match myEdits with
        | Result.Error message ->
            Assert.Fail($"Rename to '{newName}' rejected (case {no}): {message}")
        | Result.Ok edits ->
            Assert.AreEqual(expectedCount, edits.Length, $"Edit count differs for case {no}.")
            let cursorEdit =
                edits
                |> List.tryFind (fun (path, range, _) -> path = cursorPath && range = cursorRange)
            match cursorEdit with
            | None ->
                Assert.Fail($"No edit found matching the cursor position for case {no}.")
            | Some(path, range, newText) ->
                Assert.AreEqual<string>(newName, newText, $"New text differs for case {no}.")
                Assert.AreEqual<string>(oldName, rangeText (File.ReadAllText path) range, $"Edited range differs for case {no}.")


    // columns: no, cursorAnchor, cursorOffset, newName, where, isValid, substring of error 
    [<DataRow("01",  "axiom A1", 0, "Ren", 1, true, "")>]
    [<DataRow("01a", "axiom A1", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01b", "axiom A1", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01c", "axiom A1", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01d", "axiom A1", 0, "T1", 1, false, "already exists for theorem")>]
    [<DataRow("01e", "axiom A1", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01f", "axiom A1", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("01g", "axiom A1", 0, "A1", 1, true, "")>] // same 
    [<DataRow("01_1",  "byax A1", 5, "Ren", 1, true, "")>]
    [<DataRow("01_1a", "byax A1", 5, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01_1b", "byax A1", 5, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01_1c", "byax A1", 5, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01_1d", "byax A1", 5, "T1", 1, false, "already exists for theorem")>]
    [<DataRow("01_1e", "byax A1", 5, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("01_1f", "byax A1", 5, "xor", 1, false, "is a keyword")>]
    [<DataRow("01_1g", "byax A1", 0, "A1", 1, true, "")>] // same 
    [<DataRow("02",  "theorem T1", 0, "Ren", 1, true, "")>]
    [<DataRow("02a", "theorem T1", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02b", "theorem T1", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02c", "theorem T1", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02d", "theorem T1", 0, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("02e", "theorem T1", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02f", "theorem T1", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("02g",  "theorem T1", 0, "T1", 1, true, "")>] // same 
    [<DataRow("02_1",  "1. T1 |-", 3, "Ren", 2, true, "")>]
    [<DataRow("02_1a", "1. T1 |-", 3, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02_1b", "1. T1 |-", 3, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02_1c", "1. T1 |-", 3, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02_1d", "1. T1 |-", 3, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("02_1e", "1. T1 |-", 3, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("02_1f", "1. T1 |-", 3, "xor", 2, false, "is a keyword")>]
    [<DataRow("02_1g",  "1. T1 |-", 3, "T1", 2, true, "")>] // same 
    [<DataRow("03",  "cor T1$2", 0, "Ren$1", 1, true, "")>]
    [<DataRow("03a", "cor T1$2", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03b", "cor T1$2", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03c", "cor T1$2", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03d", "cor T1$2", 0, "A1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03e", "cor T1$2", 0, "Ren", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03f", "cor T1$2", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("03g",  "cor T1$2", 0, "T1$2", 1, true, "")>] // same
    [<DataRow("03_1",  "bycor T1$2", 6, "Ren$1", 2, true, "")>]
    [<DataRow("03_1a", "bycor T1$2", 6, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03_1b", "bycor T1$2", 6, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03_1c", "bycor T1$2", 6, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03_1d", "bycor T1$2", 6, "A1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03_1e", "bycor T1$2", 6, "Ren", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("03_1f", "bycor T1$2", 6, "xor", 2, false, "is a keyword")>]
    [<DataRow("03_1g",  "bycor T1$2", 6, "T1$2", 2, true, "")>] // same
    [<DataRow("04",  "lem Le", 0, "Ren", 1, true, "")>]
    [<DataRow("04a", "lem Le", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04b", "lem Le", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04c", "lem Le", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04d", "lem Le", 0, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("04e", "lem Le", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04f", "lem Le", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("04g",  "lem Le", 0, "Le", 1, true, "")>] // same
    [<DataRow("04_1",  "Le, Pr |-", 0, "Ren", 2, true, "")>]
    [<DataRow("04_1a", "Le, Pr |-", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04_1b", "Le, Pr |-", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04_1c", "Le, Pr |-", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04_1d", "Le, Pr |-", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("04_1e", "Le, Pr |-", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("04_1f", "Le, Pr |-", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("04_1g",  "Le, Pr |-", 0, "Le", 2, true, "")>] // same
    [<DataRow("05",  "prop Pr", 0, "Ren", 1, true, "")>]
    [<DataRow("05a", "prop Pr", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05b", "prop Pr", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05c", "prop Pr", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05d", "prop Pr", 0, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("05e", "prop Pr", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05f", "prop Pr", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("05g",  "prop Pr", 0, "Pr", 1, true, "")>] // same
    [<DataRow("05_1",  "Le, Pr |-", 4, "Ren", 2, true, "")>]
    [<DataRow("05_1a", "Le, Pr |-", 4, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05_1b", "Le, Pr |-", 4, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05_1c", "Le, Pr |-", 4, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05_1d", "Le, Pr |-", 4, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("05_1e", "Le, Pr |-", 4, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("05_1f", "Le, Pr |-", 4, "xor", 2, false, "is a keyword")>]
    [<DataRow("05_1",  "Le, Pr |-", 4, "Pr", 2, true, "")>] // same
    [<DataRow("06",  "conj Co", 0, "Ren", 1, true, "")>]
    [<DataRow("06a", "conj Co", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06b", "conj Co", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06c", "conj Co", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06d", "conj Co", 0, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("06e", "conj Co", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06f", "conj Co", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("06g",  "conj Co", 0, "Co", 1, true, "")>] // true
    [<DataRow("06_1",  "byconj Co", 7, "Ren", 2, true, "")>]
    [<DataRow("06_1a", "byconj Co", 7, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06_1b", "byconj Co", 7, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06_1c", "byconj Co", 7, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06_1d", "byconj Co", 7, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("06_1e", "byconj Co", 7, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("06_1f", "byconj Co", 7, "xor", 2, false, "is a keyword")>]
    [<DataRow("06_1g",  "byconj Co", 7, "Co", 2, true, "")>] // same
    [<DataRow("07",  "inf ModusPonens", 0, "Ren", 1, true, "")>]
    [<DataRow("07a", "inf ModusPonens", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07b", "inf ModusPonens", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07c", "inf ModusPonens", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07d", "inf ModusPonens", 0, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("07e", "inf ModusPonens", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07f", "inf ModusPonens", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("07g",  "inf ModusPonens", 0, "ModusPonens", 1, true, "")>] // same
    [<DataRow("07_1",  "byinf ModusPonens", 6, "Ren", 1, true, "")>]
    [<DataRow("07_1a", "byinf ModusPonens", 6, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07_1b", "byinf ModusPonens", 6, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07_1c", "byinf ModusPonens", 6, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07_1d", "byinf ModusPonens", 6, "A1", 1, false, "already exists for axiom")>]
    [<DataRow("07_1e", "byinf ModusPonens", 6, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("07_1f", "byinf ModusPonens", 6, "xor", 1, false, "is a keyword")>]
    [<DataRow("07_1g", "byinf ModusPonens", 6, "ModusPonens", 1, true, "")>] // same
    [<DataRow("08",  "pred Q", 0, "Ren", 2, true, "")>]
    [<DataRow("08a", "pred Q", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08b", "pred Q", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08c", "pred Q", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08d", "pred Q", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("08e", "pred Q", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08f", "pred Q", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("08g",  "pred Q", 0, "Q", 2, true, "")>] // same
    [<DataRow("08_1",  "Q(f)", 0, "Ren", 2, true, "")>]
    [<DataRow("08_1a", "Q(f)", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_1b", "Q(f)", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_1c", "Q(f)", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_1d", "Q(f)", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("08_1e", "Q(f)", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_1f", "Q(f)", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("08_1g",  "Q(f)", 0, "Q", 2, true, "")>] // same
    [<DataRow("08_2",  "bydef Q", 6, "Ren", 2, true, "")>]
    [<DataRow("08_2a", "bydef Q", 6, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_2b", "bydef Q", 6, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_2c", "bydef Q", 6, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_2d", "bydef Q", 6, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("08_2e", "bydef Q", 6, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("08_2f", "bydef Q", 6, "xor", 2, false, "is a keyword")>]
    [<DataRow("08_2g",  "bydef Q", 6, "Ren", 2, true, "")>] // true
    [<DataRow("09",  "func Id", 0, "Ren", 2, true, "")>]
    [<DataRow("09a", "func Id", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09b", "func Id", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09c", "func Id", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09d", "func Id", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("09e", "func Id", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09f", "func Id", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("09g",  "func Id", 0, "Id", 2, true, "")>] // true
    [<DataRow("09_1",  "Id(true)", 0, "Ren", 2, true, "")>]
    [<DataRow("09_1a", "Id(true)", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09_1b", "Id(true)", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09_1c", "Id(true)", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09_1d", "Id(true)", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("09_1e", "Id(true)", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("09_1f", "Id(true)", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("09_1g",  "Id(true)", 0, "Id", 2, true, "")>] // true
    [<DataRow("10",  "prf T2$1", 0, "Ren$1", 1, true, "")>]
    [<DataRow("10a", "prf T2$1", 0, "1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("10b", "prf T2$1", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("10c", "prf T2$1", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("10d", "prf T2$1", 0, "A1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("10e", "prf T2$1", 0, "Ren", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+`")>]
    [<DataRow("10f", "prf T2$1", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("10g", "prf T2$1", 0, "T2$2", 1, false, "already exists for proof")>]
    [<DataRow("10h",  "prf T2$1", 0, "T2$1", 1, true, "")>] // same
    [<DataRow("11",  "class Cls", 0, "Ren", 2, true, "")>]
    [<DataRow("11a", "class Cls", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("11b", "class Cls", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("11c", "class Cls", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("11d", "class Cls", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("11e", "class Cls", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("11f", "class Cls", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("11g",  "class Cls", 0, "Cls", 2, true, "")>] // same
    [<DataRow("12",  "ext Digits", 0, "Ren", 2, true, "")>]
    [<DataRow("12a", "ext Digits", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("12b", "ext Digits", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("12c", "ext Digits", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("12d", "ext Digits", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("12e", "ext Digits", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("12f", "ext Digits", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("12g",  "ext Digits", 0, "Digits", 2, true, "")>] // same
    [<DataRow("13",  "6. 2,4 |-", 0, "Ren", 1, true, "")>]
    [<DataRow("13a", "6. 2,4 |-", 0, "1", 1, false, "already exists for argument")>]
    [<DataRow("13b", "6. 2,4 |-", 0, "", 1, false, "must match pattern `[a-zA-Z0-9_]+`")>]
    [<DataRow("13c", "6. 2,4 |-", 0, "x", 1, true, "")>]
    [<DataRow("13d", "6. 2,4 |-", 0, "A1", 1, true, "")>]
    [<DataRow("13e", "6. 2,4 |-", 0, "Ren$1", 1, false, "must match pattern `[a-zA-Z0-9_]+`")>]
    [<DataRow("13f", "6. 2,4 |-", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("13g", "6. 2,4 |-", 0, "8", 1, false, "")>]
    [<DataRow("13h",  "6. 2,4 |-", 0, "6", 1, true, "")>] // same
    [<DataRow("13_1",  "6 |-", 0, "Ren", 1, true, "")>]
    [<DataRow("13_1a", "6 |-", 0, "1", 1, false, "already exists for argument")>]
    [<DataRow("13_1b", "6 |-", 0, "", 1, false, "must match pattern `[a-zA-Z0-9_]+`")>]
    [<DataRow("13_1c", "6 |-", 0, "x", 1, true, "")>]
    [<DataRow("13_1d", "6 |-", 0, "A1", 1, true, "")>]
    [<DataRow("13_1e", "6 |-", 0, "Ren$1", 1, false, "must match pattern `[a-zA-Z0-9_]+`")>]
    [<DataRow("13_1f", "6 |-", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("13_1g", "6 |-", 0, "8", 1, false, "")>]
    [<DataRow("13_1g",  "6 |-", 0, "6", 1, true, "")>] // same
    [<DataRow("14",  "T1$1:4", 0, "Ren", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+\:[a-zA-Z0-9_]+`")>]
    [<DataRow("14a", "T1$1:4", 0, "T1$1:5", 1, false, "already exists for argument")>]
    [<DataRow("14b", "T1$1:4", 0, "", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+\:[a-zA-Z0-9_]+`")>]
    [<DataRow("14c", "T1$1:4", 0, "x", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+\:[a-zA-Z0-9_]+`")>]
    [<DataRow("14d", "T1$1:4", 0, "A1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+\:[a-zA-Z0-9_]+`")>]
    [<DataRow("14e", "T1$1:4", 0, "Ren$1", 1, false, "must match pattern `[A-Z][a-zA-Z0-9_]*(?:\$\d+)+\:[a-zA-Z0-9_]+`")>]
    [<DataRow("14f", "T1$1:4", 0, "xor", 1, false, "is a keyword")>]
    [<DataRow("14g", "T1$1:4", 0, "T1$1:x", 1, true, "")>]
    [<DataRow("14h", "T1$1:4", 0, "T1$1:Ren", 1, true, "")>]
    [<DataRow("14i", "T1$1:4", 0, "T1$1:A1", 1, true, "")>]
    [<DataRow("14j", "T1$1:4", 0, "T1$1:9", 1, true, "")>]
    [<DataRow("14j", "T1$1:4", 0, "Bla1$1:9", 1, false, "no proof with identifier `Bla1$1` exists")>]
    [<DataRow("14k", "T1$1:4", 0, "T1$1:4", 1, true, "")>] // same 
    [<DataRow("14l", "T1$1:4", 0, "T2$1:a", 1, true, "")>]
    [<DataRow("14m", "T1$1:4", 0, "T2$1:3", 1, false, "already exists for argument")>]
    [<DataRow("15", "x, y:", 0, "z", 2, true, "")>]
    [<DataRow("15a", "x, y:", 0, "y", 2, false, "already exists for variable")>]
    [<DataRow("15b", "x, y:", 0, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15c", "x, y:", 0, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15d", "x, y:", 0, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15e", "x, y:", 0, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15f", "x, y:", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("15g", "x, y:", 0, "x", 2, true, "")>] // same 
    [<DataRow("15_1",  "(x ⇒ (y ⇒ x))", 1, "z", 2, true, "")>]
    [<DataRow("15_1a", "(x ⇒ (y ⇒ x))", 1, "y", 2, false, "already exists for variable")>]
    [<DataRow("15_1b", "(x ⇒ (y ⇒ x))", 1, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_1c", "(x ⇒ (y ⇒ x))", 1, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_1d", "(x ⇒ (y ⇒ x))", 1, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_1e", "(x ⇒ (y ⇒ x))", 1, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_1f", "(x ⇒ (y ⇒ x))", 1, "xor", 2, false, "is a keyword")>]
    [<DataRow("15_1g", "(x ⇒ (y ⇒ x))", 1, "x", 2, true, "")>] // same 
    [<DataRow("15_2",  "y ⇒ x", 4, "z", 2, true, "")>]
    [<DataRow("15_2a", "y ⇒ x", 4, "y", 2, false, "already exists for variable")>]
    [<DataRow("15_2b", "y ⇒ x", 4, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_2c", "y ⇒ x", 4, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_2d", "y ⇒ x", 4, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_2e", "y ⇒ x", 4, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_2f", "y ⇒ x", 4, "xor", 2, false, "is a keyword")>]
    [<DataRow("15_2g", "y ⇒ x", 4, "x", 2, true, "")>] // same 
    [<DataRow("15_3",  "x ⇒ x", 0, "z", 2, true, "")>]
    [<DataRow("15_3a", "x ⇒ x", 0, "y", 2, false, "already exists for variable")>]
    [<DataRow("15_3b", "x ⇒ x", 0, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_3c", "x ⇒ x", 0, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_3d", "x ⇒ x", 0, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_3e", "x ⇒ x", 0, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_3f", "x ⇒ x", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("15_3g", "x ⇒ x", 0, "x", 2, true, "")>] // same 
    [<DataRow("15_4",  "x ⇒ x", 4, "z", 2, true, "")>]
    [<DataRow("15_4a", "x ⇒ x", 4, "y", 2, false, "already exists for variable")>]
    [<DataRow("15_4b", "x ⇒ x", 4, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_4c", "x ⇒ x", 4, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_4d", "x ⇒ x", 4, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_4e", "x ⇒ x", 4, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("15_4f", "x ⇒ x", 4, "xor", 2, false, "is a keyword")>]
    [<DataRow("15_4g", "x ⇒ x", 4, "x", 2, true, "")>] // same 
    [<DataRow("16",  "class Cls", 0, "Ren", 2, true, "")>]
    [<DataRow("16a", "class Cls", 0, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16b", "class Cls", 0, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16c", "class Cls", 0, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16d", "class Cls", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("16e", "class Cls", 0, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16f", "class Cls", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("16g", "class Cls", 0, "Cls", 2, true, "")>] // same 
    [<DataRow("16_1",  "Sub : Cls", 6, "Ren", 2, true, "")>]
    [<DataRow("16_1a", "Sub : Cls", 6, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_1b", "Sub : Cls", 6, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_1c", "Sub : Cls", 6, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_1d", "Sub : Cls", 6, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("16_1e", "Sub : Cls", 6, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_1f", "Sub : Cls", 6, "xor", 2, false, "is a keyword")>]
    [<DataRow("16_1g", "Sub : Cls", 6, "Cls", 2, true, "")>] // same 
    [<DataRow("16_2",  "cl Cl1", 3, "Ren", 2, true, "")>]
    [<DataRow("16_2a", "cl Cl1", 3, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_2b", "cl Cl1", 3, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_2c", "cl Cl1", 3, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_2d", "cl Cl1", 3, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("16_2e", "cl Cl1", 3, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_2f", "cl Cl1", 3, "xor", 2, false, "is a keyword")>]
    [<DataRow("16_2g", "cl Cl1", 3, "Cl1", 2, true, "")>] // same 
    [<DataRow("16_3",  "z:Cl1", 3, "Ren", 2, true, "")>]
    [<DataRow("16_3a", "z:Cl1", 3, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_3b", "z:Cl1", 3, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_3c", "z:Cl1", 3, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_3d", "z:Cl1", 3, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("16_3e", "z:Cl1", 3, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("16_3f", "z:Cl1", 3, "xor", 2, false, "is a keyword")>]
    [<DataRow("16_3g", "z:Cl1", 3, "Cl1", 2, true, "")>] // same 
    [<DataRow("17",  "prty pred PropP(", 10, "Ren", 2, true, "")>]
    [<DataRow("17a", "prty pred PropP(", 10, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17b", "prty pred PropP(", 10, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17c", "prty pred PropP(", 10, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17d", "prty pred PropP(", 10, "PropF1", 2, false, "already exists for functional term property")>]
    [<DataRow("17e", "prty pred PropP(", 10, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17f", "prty pred PropP(", 10, "xor", 2, false, "is a keyword")>]
    [<DataRow("17g", "prty pred PropP(", 10, "PropP", 2, true, "")>] // same 
    [<DataRow("17_1",  "x.PropP()", 2, "Ren", 2, true, "")>]
    [<DataRow("17_1a", "x.PropP()", 2, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17_1b", "x.PropP()", 2, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17_1c", "x.PropP()", 2, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17_1d", "x.PropP()", 2, "PropF1", 2, false, "already exists for functional term property")>]
    [<DataRow("17_1e", "x.PropP()", 2, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("17_1f", "x.PropP()", 2, "xor", 2, false, "is a keyword")>]
    [<DataRow("17_1g", "x.PropP()", 2, "PropP", 2, true, "")>] // same 
    [<DataRow("18",  "prty func PropF(", 10, "Ren", 2, true, "")>]
    [<DataRow("18a", "prty func PropF(", 10, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18b", "prty func PropF(", 10, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18c", "prty func PropF(", 10, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18d", "prty func PropF(", 10, "PropP1", 2, false, "already exists for predicate property")>]
    [<DataRow("18e", "prty func PropF(", 10, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18f", "prty func PropF(", 10, "xor", 2, false, "is a keyword")>]
    [<DataRow("18g", "prty func PropF(", 10, "PropF", 2, true, "")>] // same 
    [<DataRow("18_1",  "x.PropF()", 2, "Ren", 2, true, "")>]
    [<DataRow("18_1a", "x.PropF()", 2, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18_1b", "x.PropF()", 2, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18_1c", "x.PropF()", 2, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18_1d", "x.PropF()", 2, "PropP1", 2, false, "already exists for predicate property")>]
    [<DataRow("18_1e", "x.PropF()", 2, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("18_1f", "x.PropF()", 2, "xor", 2, false, "is a keyword")>]
    [<DataRow("18_1g", "x.PropF()", 2, "PropF", 2, true, "")>] // same 
    [<DataRow("19",  "ext Digits", 4, "Ren", 2, true, "")>]
    [<DataRow("19a", "ext Digits", 4, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("19b", "ext Digits", 4, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("19c", "ext Digits", 4, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("19d", "ext Digits", 4, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("19e", "ext Digits", 4, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("19f", "ext Digits", 4, "xor", 2, false, "is a keyword")>]
    [<DataRow("19g", "ext Digits", 4, "Digits", 2, true, "")>] // same 
    [<DataRow("19_1",  "@1}", 0, "Ren", 2, false, "symbolic expression")>]
    [<DataRow("19_1a", "@1}", 0, "1", 2, false, "symbolic expression")>]
    [<DataRow("19_1b", "@1}", 0, "", 2, false, "symbolic expression")>]
    [<DataRow("19_1c", "@1}", 0, "x", 2, false, "symbolic expression")>]
    [<DataRow("19_1d", "@1}", 0, "A1", 2, false, "symbolic expression")>]
    [<DataRow("19_1e", "@1}", 0, "Ren$1", 2, false, "symbolic expression")>]
    [<DataRow("19_1f", "@1}", 0, "xor", 2, false, "symbolic expression")>]
    [<DataRow("19_1g", "@1}", 0, "Digits", 2, false, "symbolic expression")>] // same 
    [<DataRow("20",  "ctor Cls()", 5, "Ren", 2, true, "")>]
    [<DataRow("20a", "ctor Cls()", 5, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20b", "ctor Cls()", 5, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20c", "ctor Cls()", 5, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20d", "ctor Cls()", 5, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("20e", "ctor Cls()", 5, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20f", "ctor Cls()", 5, "xor", 2, false, "is a keyword")>]
    [<DataRow("20g", "ctor Cls()", 5, "Cls", 2, true, "")>] // same 
    [<DataRow("20_1",  "x:=Cls()", 4, "Ren", 2, true, "")>]
    [<DataRow("20_1a", "x:=Cls()", 4, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_1b", "x:=Cls()", 4, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_1c", "x:=Cls()", 4, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_1d", "x:=Cls()", 4, "A1", 2,  false, "already exists for axiom")>]
    [<DataRow("20_1e", "x:=Cls()", 4, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_1f", "x:=Cls()", 4, "xor", 2, false, "is a keyword")>]
    [<DataRow("20_1g", "x:=Cls()", 4, "Cls", 2, true, "")>] // same 
    [<DataRow("20_2",  "base.Cls()", 6, "Ren", 2, true, "")>]
    [<DataRow("20_2a", "base.Cls()", 6, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_2b", "base.Cls()", 6, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_2c", "base.Cls()", 6, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_2d", "base.Cls()", 6, "A1", 2,  false, "already exists for axiom")>]
    [<DataRow("20_2e", "base.Cls()", 6, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("20_2f", "base.Cls()", 6, "xor", 2, false, "is a keyword")>]
    [<DataRow("20_2g", "base.Cls()", 6, "Cls", 2, true, "")>] // same 
    [<DataRow("21",  "*ind[ArrCl]", 5, "Ren", 2, true, "")>]
    [<DataRow("21a", "*ind[ArrCl]", 5, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21b", "*ind[ArrCl]", 5, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21c", "*ind[ArrCl]", 5, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21d", "*ind[ArrCl]", 5, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("21e", "*ind[ArrCl]", 5, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21f", "*ind[ArrCl]", 5, "xor", 2, false, "is a keyword")>]
    [<DataRow("21g", "*ind[ArrCl]", 5, "ArrCl", 2, true, "")>] // same 
    [<DataRow("21_1",  "*ind[ArrCl]", 3, "Ren", 2, true, "")>]
    [<DataRow("21_1a", "*ArrCl[ind]", 3, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21_1b", "*ArrCl[ind]", 3, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21_1c", "*ArrCl[ind]", 3, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21_1d", "*ArrCl[ind]", 3, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("21_1e", "*ArrCl[ind]", 3, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("21_1f", "*ArrCl[ind]", 3, "xor", 2, false, "is a keyword")>]
    [<DataRow("21_1g", "*ArrCl[ind]", 3, "ArrCl", 2, true, "")>] // same 
    [<DataRow("22",  "i:ArrIdx", 3, "Ren", 2, true, "")>]
    [<DataRow("22a", "i:ArrIdx", 3, "1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("22b", "i:ArrIdx", 3, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("22c", "i:ArrIdx", 3, "x", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("22d", "i:ArrIdx", 3, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("22e", "i:ArrIdx", 3, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("22f", "i:ArrIdx", 3, "xor", 2, false, "is a keyword")>]
    [<DataRow("22g", "i:ArrIdx", 3, "ArrIdx", 2, true, "")>] // same 
    [<DataRow("23",  "x:*pred[ind,ind]", 0, "z", 2, true, "")>]
    [<DataRow("23a", "x:*pred[ind,ind]", 0, "i", 2, false, "already exists for variable")>]
    [<DataRow("23b", "x:*pred[ind,ind]", 0, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23c", "x:*pred[ind,ind]", 0, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23d", "x:*pred[ind,ind]", 0, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23e", "x:*pred[ind,ind]", 0, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23f", "x:*pred[ind,ind]", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("23g", "x:*pred[ind,ind]", 0, "x", 2, true, "")>] // same 
    [<DataRow("23_1",  "x[i,j]:=x[j,i]", 0, "z", 2, true, "")>]
    [<DataRow("23_1a", "x[i,j]:=x[j,i]", 0, "i", 2, false, "already exists for variable")>]
    [<DataRow("23_1b", "x[i,j]:=x[j,i]", 0, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_1c", "x[i,j]:=x[j,i]", 0, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_1d", "x[i,j]:=x[j,i]", 0, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_1e", "x[i,j]:=x[j,i]", 0, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_1f", "x[i,j]:=x[j,i]", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("23_1g", "x[i,j]:=x[j,i]", 0, "x", 2, true, "")>] // same 
    [<DataRow("23_2",  "x[i,j]:=x[j,i]", 8, "z", 2, true, "")>]
    [<DataRow("23_2a", "x[i,j]:=x[j,i]", 8, "i", 2, false, "already exists for variable")>]
    [<DataRow("23_2b", "x[i,j]:=x[j,i]", 8, "", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_2c", "x[i,j]:=x[j,i]", 8, "6", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_2d", "x[i,j]:=x[j,i]", 8, "A1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_2e", "x[i,j]:=x[j,i]", 8, "Ren$1", 2, false, "must match pattern `[a-z][a-zA-Z0-9_]*`")>]
    [<DataRow("23_2f", "x[i,j]:=x[j,i]", 8, "xor", 2, false, "is a keyword")>]
    [<DataRow("23_2g", "x[i,j]:=x[j,i]", 8, "x", 2, true, "")>] // same 
    [<DataRow("24x",  """def pred Inf(a, b: obj) infix "=>" 1""", 10, "Renamed", 2, true, "")>]
    [<DataRow("24xa", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24xb", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24xc", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24xd", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("24xe", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24xf", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "xor", 2, false, "is a keyword")>]
    [<DataRow("24xg", """def pred Inf(a, b: obj) infix "=>" 1""", 10, "Inf", 2, true, "")>] // same
    [<DataRow("24",  """def pred Inf(a, b: obj) infix "=>" 1""", 31, "⇒", 2, true, "")>]
    [<DataRow("24a", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("24b", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("24c", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "6", 2, false, "must use characters from alphabet")>]
    [<DataRow("24d", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24e", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24f", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("24g", """def pred Inf(a, b: obj) infix "=>" 1""", 31, "=>", 2, true, "")>] // same
    [<DataRow("24_1",  "x => y", 2, "⇒", 2, true, "")>]
    [<DataRow("24_1a", "x => y", 2, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1b", "x => y", 2, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1c", "x => y", 2, "6", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1d", "x => y", 2, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1e", "x => y", 2, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1f", "x => y", 2, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_1g", "x => y", 2, "=>", 2, true, "")>] // same
    [<DataRow("24_2",  "y => z", 3, "⇒", 2, true, "")>]
    [<DataRow("24_2a", "y => z", 3, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2b", "y => z", 3, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2c", "y => z", 3, "6", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2d", "y => z", 3, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2e", "y => z", 3, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2f", "y => z", 3, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("24_2g", "y => z", 3, "=>", 2, true, "")>] // same
    [<DataRow("24_3",  "Inf(x,Inf(y,z))", 0, "Renamed", 2, true, "")>]
    [<DataRow("24_3a", "Inf(x,Inf(y,z))", 0, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_3b", "Inf(x,Inf(y,z))", 0, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_3c", "Inf(x,Inf(y,z))", 0, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_3d", "Inf(x,Inf(y,z))", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("24_3e", "Inf(x,Inf(y,z))", 0, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_3f", "Inf(x,Inf(y,z))", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("24_3g", "Inf(x,Inf(y,z))", 0, "Inf", 2, true, "")>] // same
    [<DataRow("24_4",  "Inf(x,Inf(y,z))", 6, "Renamed", 2, true, "")>]
    [<DataRow("24_4a", "Inf(x,Inf(y,z))", 6, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_4b", "Inf(x,Inf(y,z))", 6, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_4c", "Inf(x,Inf(y,z))", 6, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_4d", "Inf(x,Inf(y,z))", 6, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("24_4e", "Inf(x,Inf(y,z))", 6, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("24_4f", "Inf(x,Inf(y,z))", 6, "xor", 2, false, "is a keyword")>]
    [<DataRow("24_4g", "Inf(x,Inf(y,z))", 6, "Inf", 2, true, "")>] // same
    [<DataRow("25x",  """def func Post(a: obj) -> obj postfix "'""", 9, "Renamed", 2, true, "")>]
    [<DataRow("25xa", """def func Post(a: obj) -> obj postfix "'""", 9, "i", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25xb", """def func Post(a: obj) -> obj postfix "'""", 9, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25xc", """def func Post(a: obj) -> obj postfix "'""", 9, "6", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25xd", """def func Post(a: obj) -> obj postfix "'""", 9, "A1", 2, false, "name already exists for axiom")>]
    [<DataRow("25xe", """def func Post(a: obj) -> obj postfix "'""", 9, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25xf", """def func Post(a: obj) -> obj postfix "'""", 9, "xor", 2, false, "is a keyword")>]
    [<DataRow("25xg", """def func Post(a: obj) -> obj postfix "'""", 9, "Post", 2, true, "")>] // same
    [<DataRow("25",  """def func Post(a: obj) -> obj postfix "'""", 38, "!", 2, true, "")>]
    [<DataRow("25a", """def func Post(a: obj) -> obj postfix "'""", 38, "i", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25b", """def func Post(a: obj) -> obj postfix "'""", 38, "", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25c", """def func Post(a: obj) -> obj postfix "'""", 38, "6", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25d", """def func Post(a: obj) -> obj postfix "'""", 38, "A1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25e", """def func Post(a: obj) -> obj postfix "'""", 38, "Ren$1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25f", """def func Post(a: obj) -> obj postfix "'""", 38, "xor", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25g", """def func Post(a: obj) -> obj postfix "'""", 38, "'", 2, true, "")>] // same
    [<DataRow("25_1",  "x'", 1, "!", 2, true, "")>]
    [<DataRow("25_1a", "x'", 1, "i", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1b", "x'", 1, "", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1c", "x'", 1, "6", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1d", "x'", 1, "A1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1e", "x'", 1, "Ren$1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1f", "x'", 1, "xor", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("25_1g", "x'", 1, "'", 2, true, "")>] // same
    [<DataRow("25_2",  "Post(x)", 0, "Renamed", 2, true, "")>]
    [<DataRow("25_2a", "Post(x)", 0, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25_2b", "Post(x)", 0, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25_2c", "Post(x)", 0, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25_2d", "Post(x)", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("25_2e", "Post(x)", 0, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("25_2f", "Post(x)", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("25_2g", "Post(x)", 0, "Post", 2, true, "")>] // same
    [<DataRow("26x",  """def func Pref(a: obj) -> obj prefix "-""", 9, "Renamed", 2, true, "")>]
    [<DataRow("26xa", """def func Pref(a: obj) -> obj prefix "-""", 9, "i", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26xb", """def func Pref(a: obj) -> obj prefix "-""", 9, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26xc", """def func Pref(a: obj) -> obj prefix "-""", 9, "6", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26xd", """def func Pref(a: obj) -> obj prefix "-""", 9, "A1", 2, false, "name already exists for axiom")>]
    [<DataRow("26xe", """def func Pref(a: obj) -> obj prefix "-""", 9, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26xf", """def func Pref(a: obj) -> obj prefix "-""", 9, "xor", 2, false, "is a keyword")>]
    [<DataRow("26xg", """def func Pref(a: obj) -> obj prefix "-""", 9, "Pref", 2, true, "")>] // same
    [<DataRow("26",  """def func Pref(a: obj) -> obj prefix "-""", 37, "~", 2, true, "")>]
    [<DataRow("26a", """def func Pref(a: obj) -> obj prefix "-""", 37, "i", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26b", """def func Pref(a: obj) -> obj prefix "-""", 37, "", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26c", """def func Pref(a: obj) -> obj prefix "-""", 37, "6", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26d", """def func Pref(a: obj) -> obj prefix "-""", 37, "A1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26e", """def func Pref(a: obj) -> obj prefix "-""", 37, "Ren$1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26f", """def func Pref(a: obj) -> obj prefix "-""", 37, "xor", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26g", """def func Pref(a: obj) -> obj prefix "-""", 37, "-", 2, true, "")>] // same
    [<DataRow("26_1",  "-x", 0, "~", 2, true, "")>]
    [<DataRow("26_1a", "-x", 0, "i", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1b", "-x", 0, "", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1c", "-x", 0, "6", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1d", "-x", 0, "A1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1e", "-x", 0, "Ren$1", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1f", "-x", 0, "xor", 2, false, "must use exactly one character from the alphabet")>]
    [<DataRow("26_1g", "-x", 0, "-", 2, true, "")>] // same
    [<DataRow("26_2",  "Pref(x)", 0, "Renamed", 2, true, "")>]
    [<DataRow("26_2a", "Pref(x)", 0, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26_2b", "Pref(x)", 0, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26_2c", "Pref(x)", 0, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26_2d", "Pref(x)", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("26_2e", "Pref(x)", 0, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("26_2f", "Pref(x)", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("26_2g", "Pref(x)", 0, "Pref", 2, true, "")>] // same    [<DataRow("27x",  """def cl Cl2 symbol "∅""", 7, "Renamed", 2, true, "")>]
    [<DataRow("27xa", """def cl Cl2 symbol "∅""", 7, "i", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27xb", """def cl Cl2 symbol "∅""", 7, "", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27xc", """def cl Cl2 symbol "∅""", 7, "6", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27xd", """def cl Cl2 symbol "∅""", 7, "A1", 2, false, "name already exists for axiom")>]
    [<DataRow("27xe", """def cl Cl2 symbol "∅""", 7, "Ren$1", 2, false, "must match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27xf", """def cl Cl2 symbol "∅""", 7, "xor", 2, false, "is a keyword")>]
    [<DataRow("27xg", """def cl Cl2 symbol "∅""", 7, "Cl2", 2, true, "")>] // same
    [<DataRow("27",  """def cl Cl2 symbol "∅""", 19, "∠", 2, true, "")>]
    [<DataRow("27a", """def cl Cl2 symbol "∅""", 19, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("27b", """def cl Cl2 symbol "∅""", 19, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("27c", """def cl Cl2 symbol "∅""", 19, "6", 2, true, "")>]
    [<DataRow("27d", """def cl Cl2 symbol "∅""", 19, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27e", """def cl Cl2 symbol "∅""", 19, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27f", """def cl Cl2 symbol "∅""", 19, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("27g", """def cl Cl2 symbol "∅""", 19, "∅", 2, true, "")>] // same
    [<DataRow("27_1",  "∅ = ∅", 0, "∠", 2, true, "")>]
    [<DataRow("27_1a", "∅ = ∅", 0, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_1b", "∅ = ∅", 0, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_1c", "∅ = ∅", 0, "6", 2, true, "")>]
    [<DataRow("27_1d", "∅ = ∅", 0, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_1e", "∅ = ∅", 0, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_1f", "∅ = ∅", 0, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_1g", "∅ = ∅", 0, "∅", 2, true, "")>] // same
    [<DataRow("27_2",  "∅ = ∅", 4, "∠", 2, true, "")>]
    [<DataRow("27_2a", "∅ = ∅", 4, "i", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_2b", "∅ = ∅", 4, "", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_2c", "∅ = ∅", 4, "6", 2, true, "")>]
    [<DataRow("27_2d", "∅ = ∅", 4, "A1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_2e", "∅ = ∅", 4, "Ren$1", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_2f", "∅ = ∅", 4, "xor", 2, false, "must use characters from alphabet")>]
    [<DataRow("27_2g", "∅ = ∅", 4, "∅", 2, true, "")>] // same
    [<DataRow("27_3",  "Cl2 = Cl2", 0, "Renamed", 2, true, "")>]
    [<DataRow("27_3a", "Cl2 = Cl2", 0, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_3b", "Cl2 = Cl2", 0, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_3c", "Cl2 = Cl2", 0, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_3d", "Cl2 = Cl2", 0, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("27_3e", "Cl2 = Cl2", 0, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_3f", "Cl2 = Cl2", 0, "xor", 2, false, "is a keyword")>]
    [<DataRow("27_3g", "Cl2 = Cl2", 0, "Cl2", 2, true, "")>] // same
    [<DataRow("27_4",  "Cl2 = Cl2", 7, "Renamed", 2, true, "")>]
    [<DataRow("27_4a", "Cl2 = Cl2", 7, "i", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_4b", "Cl2 = Cl2", 7, "", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_4c", "Cl2 = Cl2", 7, "6", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_4d", "Cl2 = Cl2", 7, "A1", 2, false, "already exists for axiom")>]
    [<DataRow("27_4e", "Cl2 = Cl2", 7, "Ren$1", 2, false, "match pattern `[A-Z][a-zA-Z0-9_]*`")>]
    [<DataRow("27_4f", "Cl2 = Cl2", 7, "xor", 2, false, "is a keyword")>]
    [<DataRow("27_4g", "Cl2 = Cl2", 7, "Cl2", 2, true, "")>] // same

    [<TestMethod>]
    member _.TestValidateRename(no: string, cursorAnchor: string, cursorOffset: int, newName: string, where: int, isValid:bool, sError:string) =

        let (cursorLine, cursorColumn, cursorNode) = assertPrepareWorked cursorAnchor cursorOffset where

        Assert.IsTrue(cursorNode.IsSome, $"No node found at {cursorLine}:{cursorColumn} at code #{where}.")
        let validated = validateRename cursorNode.Value cursorLine cursorColumn newName heap.SymbolTable.Nodes

        match isValid, validated with 
        | true, Result.Error error ->
            Assert.Fail($"Failed - produced error for a valid rename to '{newName}' at '{cursorAnchor}'{Environment.NewLine}{error}")
        | true, Result.Ok _ ->
            printfn "%s" $"Succeeded validation to '{newName}' at '{cursorAnchor}'"
        | false, Result.Error error when error.Contains(sError) ->
            printfn "%s" $"Succeeded check for invalid rename to '{newName}' at '{cursorAnchor}' with error {Environment.NewLine}{error}"
        | false, Result.Error error when not (error.Contains(sError)) ->
            Assert.Fail($"Failed - produced wrong validation error for an invalid rename to '{newName}' at '{cursorAnchor}'{Environment.NewLine}{error}{Environment.NewLine}does not contain '{sError}'")
        | _, _ ->
            Assert.Fail($"Failed - produced no error for an invalid rename to '{newName}' at '{cursorAnchor}'")
