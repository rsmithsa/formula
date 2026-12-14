//-----------------------------------------------------------------------
// <copyright file="MutableVariableProviderTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System
open System.Collections.Generic
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser
open Formula.Parser.Ast
open Formula.Parser.Integration

[<TestClass>]
type MutableVariableProviderTests () =

    static let create () =
        let d = Dictionary<string, double>()
        d.["A"] <- 1.0
        d.["B"] <- 2.0
        d, MutableVariableProvider(d) :> IVariableProvider

    [<TestMethod>]
    member this.TestKnownVariablesIsUnderlyingDictionary () =
        let d = Dictionary<string, double>()
        Assert.IsTrue(obj.ReferenceEquals(d, MutableVariableProvider(d).KnownVariables))

    [<TestMethod>]
    member this.TestIsDefinedAndLookup () =
        let _, p = create ()
        Assert.IsTrue(p.IsDefined "A")
        Assert.IsTrue(p.IsDefined("B", null))
        Assert.IsFalse(p.IsDefined "C")
        Assert.AreEqual(Number 1.0, p.Lookup "A")
        Assert.AreEqual(Number 2.0, p.Lookup("B", null))

    [<TestMethod>]
    member this.TestLookupMissingThrows () =
        let _, p = create ()
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.Lookup "C" |> ignore) |> ignore

    [<TestMethod>]
    member this.TestChangesToDictionaryAreVisible () =
        let d, p = create ()
        d.["C"] <- 3.0
        d.["A"] <- 10.0
        d.Remove "B" |> ignore
        Assert.AreEqual(Number 3.0, p.Lookup "C")
        Assert.AreEqual(Number 10.0, p.Lookup "A")
        Assert.IsFalse(p.IsDefined "B")

    [<TestMethod>]
    member this.TestLookupRange () =
        let _, p = create ()
        Assert.AreEqual(ValueArray [| Number 2.0; Number 2.0; Number 2.0 |], p.LookupRange("B", Number 1.0, Number 3.0))
        // Unlike MapVariableProvider, a single-element range is still an array.
        Assert.AreEqual(ValueArray [| Number 1.0 |], p.LookupRange("A", Number 2.0, Number 2.0, null))

    [<TestMethod>]
    member this.TestLookupRangeNonNumericThrows () =
        let _, p = create ()
        Assert.ThrowsExactly<ArgumentException>(fun () -> p.LookupRange("A", Text "a", Number 1.0) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestLookupIndexIgnoresIndex () =
        let _, p = create ()
        Assert.AreEqual(Number 1.0, p.LookupIndex("A", Number 9.0))
        Assert.AreEqual(Number 2.0, p.LookupIndex("B", Number 0.0, null))

    [<TestMethod>]
    member this.TestMatchNames () =
        let d, p = create ()
        d.["AB"] <- 5.0
        use c = PooledNameCollector.Rent()
        p.MatchNames("A*", c)
        CollectionAssert.AreEquivalent([| "A"; "AB" |], c.ToArray())
        use c2 = PooledNameCollector.Rent()
        p.MatchNames("B", c2, null)
        CollectionAssert.AreEqual([| "B" |], c2.ToArray())
