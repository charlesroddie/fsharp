// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

module Language.OpenDeclarationTests

open System.IO
open Xunit
open FSharp.Test
open FSharp.Test.Compiler
open FSharp.Test.ProjectGeneration
open FSharp.Test.ProjectGeneration.Helpers
open FSharp.Test.ScriptHelpers

let private lib =
    SourceCodeFileKind.Create("Lib.fs", """
namespace Lib

type private Hidden = { HiddenLabel: int }
type internal Shared = | SharedCase
module M =
    let private hiddenValue = 1
    let shownValue = 2
""")

let private opensFromInside =
    SourceCodeFileKind.Create("Inside.fs", """
namespace Lib

module Inside =
    let hidden = box { HiddenLabel = 1 }
    let shared = box SharedCase
""")

let private opensFromOutside =
    SourceCodeFileKind.Create("Outside.fs", """
module Outside
open Lib
open Lib.M
let shared = box SharedCase
let shown = shownValue
let label = { HiddenLabel = 1 }
let value = hiddenValue
""")

let private outsideErrors =
    [
        Error 39, Line 7, Col 15, Line 7, Col 26, "The record label 'HiddenLabel' is not defined."
        Error 39, Line 8, Col 13, Line 8, Col 24, "The value or constructor 'hiddenValue' is not defined."
    ]

let private compileInOrder (files: SourceCodeFileKind list) =
    FSharp "module First"
    |> withAdditionalSourceFiles files
    |> asLibrary
    |> compile

[<Fact>]
let ``Private contents are hidden outside the namespace after being opened inside it`` () =
    compileInOrder [ lib; opensFromInside; opensFromOutside ]
    |> shouldFail
    |> withDiagnostics outsideErrors

[<Fact>]
let ``Private contents are visible inside the namespace after being opened outside it`` () =
    let outside = SourceCodeFileKind.Create("Outside.fs", "module Outside\nopen Lib\nlet shared = box SharedCase")

    // The use of Outside makes parallel checking wait for it.
    let insideAfterOutside =
        SourceCodeFileKind.Create("Inside.fs", "namespace Lib\nmodule Inside =\n    let hidden = Outside.shared, box { HiddenLabel = 1 }")

    compileInOrder [ lib; outside; insideAfterOutside ] |> shouldSucceed

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Internal C# types are opened only with InternalsVisibleTo`` (isFriend: bool) =
    let friend = if isFriend then "opener" else "other"
    let attribute = $"[assembly: System.Runtime.CompilerServices.InternalsVisibleTo(\"{friend}\")]"

    let types = """
namespace CSharpNamespace {
    public class Shown { }
    internal class Hidden { }
}"""

    let csLib = CSharp (attribute + types) |> withName "csOpened"

    FSharp """
module Opener
open CSharpNamespace
let shown = Shown()
let hidden = Hidden() |> ignore
"""
    |> asLibrary
    |> withName "opener"
    |> withReferences [ csLib ]
    |> compile
    |> fun result ->
        if isFriend then result |> shouldSucceed
        else result |> shouldFail |> withErrorCode 39

let private checkPicked =
    SourceCodeFileKind.Create("Program.fs", """
module Program
if AThenB.picked <> "B" then failwith $"A then B: {AThenB.picked}"
if BThenA.picked <> "A" then failwith $"B then A: {BThenA.picked}"
""")

[<Fact>]
let ``The last opened module's extension members win in every file`` () =
    let user (name: string, first: string, second: string) =
        SourceCodeFileKind.Create($"{name}.fs", $"module {name}\nopen {first}\nopen {second}\nlet picked = \"\".Pick")

    FSharp """
module Extensions
module A =
    type System.String with
        member _.Pick = "A"
module B =
    type System.String with
        member _.Pick = "B"
"""
    |> withAdditionalSourceFiles [
        user ("AThenB", "Extensions.A", "Extensions.B")
        user ("BThenA", "Extensions.B", "Extensions.A")
        checkPicked
    ]
    |> asExe
    |> compileAndRun
    |> shouldSucceed

[<Fact>]
let ``F# Interactive opens the latest definition of a module`` () =
    use session = new FSharpScript()
    session.Eval("module M = let value = 1") |> ignoreValue
    session.Eval("open M") |> ignoreValue
    session.Eval("module M = let value = \"two\"") |> ignoreValue
    session.Eval("open M") |> ignoreValue
    let value = session.Eval("value") |> getValue
    Assert.Equal("two", value.Value.ReflectionValue :?> string)

[<Fact>]
let ``F# Interactive finds an extension member once the extended type's assembly is loaded`` () =
    let extended =
        FSharp "namespace Extended\ntype Widget() = class end"
        |> asLibrary
        |> withName "Extended"

    let extending =
        FSharp """
module Extending
type Extended.Widget with
    member _.Extra = 1
"""
        |> asLibrary
        |> withName "Extending"
        |> withReferences [ extended ]

    let compileInto (directory: DirectoryInfo, library: CompilationUnit) =
        let compiled = (library |> compile |> shouldSucceed).OutputPath.Value
        let copy = Path.Combine(directory.FullName, Path.GetFileName compiled)
        File.Copy(compiled, copy)
        copy.Replace('\\', '/')

    // Separate directories, so that loading one assembly does not find the other.
    let extendedPath = compileInto (TestFramework.createTemporaryDirectory (), extended)
    let extendingPath = compileInto (TestFramework.createTemporaryDirectory (), extending)

    use session = new FSharpScript()
    session.Eval($"#r \"{extendingPath}\"") |> ignoreValue
    session.Eval("open Extending") |> ignoreValue
    session.Eval($"#r \"{extendedPath}\"") |> ignoreValue
    session.Eval("open Extending") |> ignoreValue
    let value = session.Eval("Extended.Widget().Extra") |> getValue
    Assert.Equal(1, value.Value.ReflectionValue :?> int)

[<Theory>]
[<InlineData(true)>]
[<InlineData(false)>]
let ``Editing an opened file updates the files that open it`` (useTransparentCompiler: bool) =
    let withSource (source: string) (file: SyntheticSourceFile) = { file with ExtraSource = source }

    let project =
        SyntheticProject.Create(
            sourceFile "Opened" [] |> withSource "type R = { Before: int }",
            sourceFile "Opener" [ "Opened" ] |> withSource "open ModuleOpened\nlet r = { Before = 1 }")

    ProjectWorkflowBuilder(project, useTransparentCompiler = useTransparentCompiler) {
        checkFile "Opener" expectOk
        updateFile "Opened" (withSource "type R = { After: int }")
        saveFile "Opened"
        checkFile "Opener" expectErrors
        updateFile "Opener" (withSource "open ModuleOpened\nlet r = { After = 1 }")
        checkFile "Opener" expectOk
        updateFile "Opened" (withSource "type R = { Before: int }")
        saveFile "Opened"
        checkFile "Opener" expectErrors
    }
