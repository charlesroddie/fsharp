// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

namespace Language

open Xunit
open FSharp.Test.Compiler

module ArrayPresizingTests =

    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``Elements, evaluation order and disposal are preserved`` (optimize: bool) =
        FSharp """
module Presizing
open System
let mutable failures = 0
let check (name: string, expected: 'T, actual: 'T) =
    if expected <> actual then
        failures <- failures + 1
        Console.WriteLine $"FAIL {name}: expected %A{expected}, got %A{actual}"
let top = [| 100; 200 |]
let spread (a: int, xs: int[], ys: int[]) = [| yield a; yield! xs; yield! ys; yield a |]
let branches (c: bool) =
    [|
        yield 1
        if c then yield 2 else yield 3
        yield 4
    |]
let uneven (c: bool) =
    [|
        yield 1
        if c then yield 2
        yield 4
    |]
let three (x: int) =
    [|
        yield 0
        match x with
        | 0 -> yield 1
        | 1 -> yield 10
        | _ -> yield 100
        yield 9
    |]
let lets (a: int, xs: int[]) =
    [|
        let b = a * 2
        yield b
        yield! xs
        let c = b + 1
        yield c
    |]
let toplevel () = [| yield 1; yield! top; yield 2 |]
let onlySpreads (xs: int[], ys: int[]) = [| yield! xs; yield! ys |]
let strings (xs: string[]) = [| yield "a"; yield! xs |]
let covariant (xs: string[]) : obj[] = [| yield box 1; yield! Seq.cast<obj> xs |]
let innerBound () =
    [|
        let zs = [| 5; 6 |]
        yield! zs
        yield 7
    |]
let mutableSource () =
    let mutable zs = [| 1; 2 |]
    [|
        yield! zs
        zs <- [| 9; 9; 9 |]
        yield 0
        yield! zs
    |]
let structs (xs: struct (int * string)[]) = [| yield struct (0, "z"); yield! xs |]
let generic (x: 'T, xs: 'T[]) = [| yield x; yield! xs; yield x |]
let log = Collections.Generic.List<string>()
let say (s: string, v: int) = log.Add s; v
let order (xs: int[]) =
    [|
        yield say ("a", 1)
        yield! xs
        yield say ("b", 2)
        log.Add "c"
        yield 3
    |]
let mutates (xs: int[]) =
    [|
        yield! xs
        xs[0] <- 50
        yield 0
        yield! xs
    |]
type D() = interface IDisposable with member _.Dispose() = log.Add "dispose"
let using (xs: int[]) =
    [|
        use _d = new D()
        yield! xs
        yield say ("in use", 1)
    |]
let tryFin (xs: int[]) =
    [|
        try
            yield 1
            yield! xs
        finally
            log.Add "finally"
    |]
let tryInElement (xs: int[]) = [| yield! xs; yield (try failwith "x" with _ -> 5); yield 6 |]
let closure (xs: int[]) = [| yield (fun () -> xs.Length); yield (fun () -> 1) |] |> Array.map (fun f -> f ())
let logged (f: unit -> int[]) = log.Clear(); let r = f () in r, List.ofSeq log
[<EntryPoint>]
let main _ =
    check ("spread", [| 7; 1; 2; 3; 7 |], spread (7, [| 1; 2 |], [| 3 |]))
    check ("spread empty", [| 7; 7 |], spread (7, [||], [||]))
    check ("branches", ([| 1; 2; 4 |], [| 1; 3; 4 |]), (branches true, branches false))
    check ("uneven", ([| 1; 2; 4 |], [| 1; 4 |]), (uneven true, uneven false))
    check ("three", [ [| 0; 1; 9 |]; [| 0; 10; 9 |]; [| 0; 100; 9 |] ], [ three 0; three 1; three 2 ])
    check ("lets", [| 4; 8; 5 |], lets (2, [| 8 |]))
    check ("toplevel", [| 1; 100; 200; 2 |], toplevel ())
    check ("onlySpreads", [| 1; 2; 3 |], onlySpreads ([| 1 |], [| 2; 3 |]))
    check ("onlySpreads empty", [||], onlySpreads ([||], [||]))
    check ("strings", [| "a"; "b" |], strings [| "b" |])
    check ("covariant", [| box 1; box "b" |], covariant [| "b" |])
    check ("innerBound", [| 5; 6; 7 |], innerBound ())
    check ("mutableSource", [| 1; 2; 0; 9; 9; 9 |], mutableSource ())
    check ("structs", [| struct (0, "z"); struct (1, "y") |], structs [| struct (1, "y") |])
    check ("generic", ([| 'a'; 'b'; 'a' |], [| 1.5; 2.5; 1.5 |]), (generic ('a', [| 'b' |]), generic (1.5, [| 2.5 |])))
    check ("order", ([| 1; 8; 2; 3 |], [ "a"; "b"; "c" ]), logged (fun () -> order [| 8 |]))
    check ("mutates", [| 1; 2; 0; 50; 2 |], mutates [| 1; 2 |])
    check ("using", ([| 4; 1 |], [ "in use"; "dispose" ]), logged (fun () -> using [| 4 |]))
    check ("tryFin", ([| 1; 4 |], [ "finally" ]), logged (fun () -> tryFin [| 4 |]))
    check ("tryInElement", [| 4; 5; 6 |], tryInElement [| 4 |])
    check ("closure", [| 1; 1 |], closure [| 4 |])
    let src = [| 1; 2 |]
    let r = onlySpreads (src, [||])
    check ("fresh", false, obj.ReferenceEquals(src, r))
    for a in 0 .. 3 do
        for b in 0 .. 3 do
            let xs, ys = ResizeArray(seq { 1 .. a }), ResizeArray(seq { 1 .. b })
            check ($"collector {a},{b}", Array.append (xs.ToArray()) (ys.ToArray()), [| yield! xs; yield! ys |])
            check ($"collector+1 {a},{b}", Array.concat [ [| 0 |]; xs.ToArray(); ys.ToArray(); [| 0 |] ], [| yield 0; yield! xs; yield! ys; yield 0 |])
    failures
"""
        |> (if optimize then withOptimize else withNoOptimize)
        |> asExe
        |> compileExeAndRun
        |> shouldSucceed

    let private compiled (source: string) =
        FSharp("module Presizing\n" + source)
        |> withOptimize
        |> compile
        |> shouldSucceed

    [<Theory>]
    [<InlineData("let f (xs: int[]) = [| yield 1; yield! xs; yield 2 |]")>]
    [<InlineData("let f (xs: int[], ys: int[]) = [| yield! xs; yield! ys |]")>]
    [<InlineData("let f (c: bool) = [|\n    yield 1\n    if c then yield 2 else yield 3 |]")>]
    let ``Known count allocates the array directly`` (source: string) =
        compiled source |> verifyILNotPresent [ "ArrayCollector" ]

    [<Theory>]
    [<InlineData("let f (xs: ResizeArray<int>) = [| yield 1; yield! xs |]")>]
    [<InlineData("let f (g: unit -> int[]) = [| yield! g (); yield! g () |]")>]
    [<InlineData("let f (c: bool) = [|\n    yield 1\n    if c then yield 2 |]")>]
    let ``Count not known before evaluation uses the collector`` (source: string) =
        compiled source |> verifyILPresent [ "ArrayCollector" ]
