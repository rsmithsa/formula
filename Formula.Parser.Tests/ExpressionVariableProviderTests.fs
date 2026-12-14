//-----------------------------------------------------------------------
// <copyright file="ExpressionVariableProviderTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System
open System.Collections.Generic
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser
open Formula.Parser.Ast
open Formula.Parser.Parser
open Formula.Parser.Integration

[<TestClass>]
type ExpressionVariableProviderTests () =

    static let functions = DefaultFunctionProvider.Instance :> IFunctionProvider

    static let backing = MapVariableProvider(Map.ofList [ "X", 10.0; "B", 5.0 ]) :> IVariableProvider

    static let astMap (pairs: (string * string) list) =
        pairs |> List.map (fun (k, v) -> k, parseFormula v :> IAstItem<expr>) |> Map.ofList

    static let textDict (pairs: (string * string) list) =
        let d = Dictionary<string, string>()
        for (k, v) in pairs do d.[k] <- v
        d :> IDictionary<string, string>

    static let astDict (pairs: (string * string) list) =
        let d = Dictionary<string, IAstItem<expr>>()
        for KeyValue(k, v) in astMap pairs do d.[k] <- v
        d :> IDictionary<string, IAstItem<expr>>

    static let expressions = [ "A", "1 + 2"; "B", "A * 2"; "N", "null" ]

    // Primary constructor without a backing provider: the 'None' code paths.
    static let standalone () =
        ExpressionVariableProvider(astMap expressions, functions) :> IVariableProvider

    // Primary constructor with a backing provider: the 'Some' code paths.
    static let withBacking () =
        ExpressionVariableProvider(astMap [ "A", "X + 1"; "B", "A * 2" ], functions, backing) :> IVariableProvider

    static let matchNames (provider: IVariableProvider) pattern =
        use c = PooledNameCollector.Rent()
        provider.MatchNames(pattern, c)
        c.ToArray() |> Array.sort

    // ---- Without a backing provider ----

    [<TestMethod>]
    member this.TestStandaloneIsDefined () =
        let p = standalone ()
        Assert.IsTrue(p.IsDefined "A")
        Assert.IsTrue(p.IsDefined("A", null))
        Assert.IsFalse(p.IsDefined "Z")

    [<TestMethod>]
    member this.TestStandaloneLookup () =
        let p = standalone ()
        Assert.AreEqual(Number 3.0, p.Lookup "A")
        Assert.AreEqual(Number 6.0, p.Lookup("B", null))

    [<TestMethod>]
    member this.TestStandaloneLookupOfNullExpressionIsNothing () =
        Assert.AreEqual(Nothing, (standalone ()).Lookup "N")

    [<TestMethod>]
    member this.TestStandaloneLookupMissingThrows () =
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> (standalone ()).Lookup "Z" |> ignore) |> ignore

    [<TestMethod>]
    member this.TestStandaloneLookupRange () =
        let p = standalone ()
        Assert.AreEqual(ValueArray [| Number 3.0; Number 3.0; Number 3.0 |], p.LookupRange("A", Number 1.0, Number 3.0))
        Assert.AreEqual(ValueArray [| Nothing |], p.LookupRange("N", Number 1.0, Number 1.0, null))

    [<TestMethod>]
    member this.TestStandaloneLookupRangeNonNumericThrows () =
        Assert.ThrowsExactly<ArgumentException>(fun () -> (standalone ()).LookupRange("A", Text "a", Number 1.0) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestStandaloneLookupIndexIgnoresIndex () =
        let p = standalone ()
        Assert.AreEqual(Number 3.0, p.LookupIndex("A", Number 5.0))
        Assert.AreEqual(Number 3.0, p.LookupIndex("A", Number 0.0, null))

    [<TestMethod>]
    member this.TestStandaloneMatchNames () =
        let p = standalone ()
        CollectionAssert.AreEqual([| "A"; "B"; "N" |], matchNames p "*")
        use c = PooledNameCollector.Rent()
        p.MatchNames("A*", c, null)
        CollectionAssert.AreEqual([| "A" |], c.ToArray())

    // ---- With a backing provider ----

    [<TestMethod>]
    member this.TestBackedIsDefinedFallsThrough () =
        let p = withBacking ()
        Assert.IsTrue(p.IsDefined "A")
        Assert.IsTrue(p.IsDefined "X")
        Assert.IsFalse(p.IsDefined "Z")

    [<TestMethod>]
    member this.TestBackedLookupUsesBackingVariables () =
        let p = withBacking ()
        Assert.AreEqual(Number 11.0, p.Lookup "A")
        Assert.AreEqual(Number 22.0, p.Lookup "B")   // expression shadows backing 'B'
        Assert.AreEqual(Number 10.0, p.Lookup "X")   // falls through

    [<TestMethod>]
    member this.TestBackedLookupOfNullExpressionIsNothing () =
        let p = ExpressionVariableProvider(astMap [ "N", "null" ], functions, backing) :> IVariableProvider
        Assert.AreEqual(Nothing, p.Lookup "N")
        Assert.AreEqual(ValueArray [| Nothing; Nothing |], p.LookupRange("N", Number 1.0, Number 2.0))

    [<TestMethod>]
    member this.TestBackedLookupRange () =
        let p = withBacking ()
        Assert.AreEqual(ValueArray [| Number 11.0; Number 11.0 |], p.LookupRange("A", Number 1.0, Number 2.0))
        Assert.AreEqual(ValueArray [| Number 10.0; Number 10.0 |], p.LookupRange("X", Number 1.0, Number 2.0))

    [<TestMethod>]
    member this.TestBackedLookupRangeNonNumericThrows () =
        Assert.ThrowsExactly<ArgumentException>(fun () -> (withBacking ()).LookupRange("A", Number 1.0, Nothing) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestBackedMatchNamesIsDistinct () =
        // 'B' is both an expression and a backing variable; it should be reported once.
        CollectionAssert.AreEqual([| "A"; "B"; "X" |], matchNames (withBacking ()) "*")

    // ---- Members and constructors ----

    [<TestMethod>]
    member this.TestKnownAndCompiledExpressions () =
        let p = ExpressionVariableProvider(astMap expressions, functions)
        CollectionAssert.AreEqual([| "A"; "B"; "N" |], p.KnownExpressions |> Map.keys |> Seq.toArray)
        CollectionAssert.AreEqual([| "A"; "B"; "N" |], p.CompiledExpressions |> Map.keys |> Seq.toArray)

    [<TestMethod>]
    member this.TestDictionaryConstructorsWithBacking () =
        let fromText = ExpressionVariableProvider(textDict [ "A", "X + 1" ], functions, backing) :> IVariableProvider
        let fromAst = ExpressionVariableProvider(astDict [ "A", "X + 1" ], functions, backing) :> IVariableProvider
        Assert.AreEqual(Number 11.0, fromText.Lookup "A")
        Assert.AreEqual(Number 11.0, fromAst.Lookup "A")

    [<TestMethod>]
    member this.TestDictionaryConstructorsWithoutBacking () =
        let fromText = ExpressionVariableProvider(textDict expressions, functions) :> IVariableProvider
        let fromAst = ExpressionVariableProvider(astDict expressions, functions) :> IVariableProvider
        for p in [ fromText; fromAst ] do
            Assert.AreEqual(Number 6.0, p.Lookup "B")
            Assert.IsTrue(p.IsDefined "A")

    // Regression: the dictionary constructors used to pass 'null' positionally into the optional
    // '?variableProvider' parameter, which F# wraps as 'Some null', so names that aren't expressions
    // threw NullReferenceException instead of behaving like the primary constructor.
    [<TestMethod>]
    member this.TestDictionaryConstructorsWithoutBackingUnknownName () =
        let fromText = ExpressionVariableProvider(textDict expressions, functions) :> IVariableProvider
        let fromAst = ExpressionVariableProvider(astDict expressions, functions) :> IVariableProvider
        let fromTextNull = ExpressionVariableProvider(textDict expressions, functions, (null: IVariableProvider)) :> IVariableProvider
        let fromAstNull = ExpressionVariableProvider(astDict expressions, functions, (null: IVariableProvider)) :> IVariableProvider
        for p in [ fromText; fromAst; fromTextNull; fromAstNull ] do
            Assert.IsFalse(p.IsDefined "Z")
            Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.Lookup "Z" |> ignore) |> ignore
