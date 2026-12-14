//-----------------------------------------------------------------------
// <copyright file="MapVariableProviderTests.fs" company="Richard Smith">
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
type MapVariableProviderTests () =

    static let provider () =
        MapVariableProvider(Map.ofList [ "Alpha", 1.0; "Beta", 2.0; "Gamma", 3.0 ]) :> IVariableProvider

    [<TestMethod>]
    member this.TestEmpty () =
        let p = MapVariableProvider.Empty :> IVariableProvider
        Assert.IsTrue(MapVariableProvider.Empty.KnownVariables.IsEmpty)
        Assert.IsFalse(p.IsDefined "Alpha")
        use c = PooledNameCollector.Rent()
        p.MatchNames("*", c)
        Assert.AreEqual(0, c.Count)

    [<TestMethod>]
    member this.TestDictionaryConstructor () =
        let d = Dictionary<string, double>()
        d.["A"] <- 4.0
        let p = MapVariableProvider(d :> IDictionary<string, double>) :> IVariableProvider
        Assert.AreEqual(Number 4.0, p.Lookup "A")

    [<TestMethod>]
    member this.TestIsDefined () =
        let p = provider ()
        Assert.IsTrue(p.IsDefined "Alpha")
        Assert.IsTrue(p.IsDefined("Beta", null))
        Assert.IsFalse(p.IsDefined "Delta")

    [<TestMethod>]
    member this.TestLookup () =
        let p = provider ()
        Assert.AreEqual(Number 1.0, p.Lookup "Alpha")
        Assert.AreEqual(Number 2.0, p.Lookup("Beta", null))

    [<TestMethod>]
    member this.TestLookupMissingThrows () =
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> (provider ()).Lookup "Delta" |> ignore) |> ignore

    [<TestMethod>]
    member this.TestLookupRangeSingleElementIsScalar () =
        Assert.AreEqual(Number 1.0, (provider ()).LookupRange("Alpha", Number 2.0, Number 2.0))

    [<TestMethod>]
    member this.TestLookupRange () =
        let p = provider ()
        Assert.AreEqual(ValueArray [| Number 2.0; Number 2.0; Number 2.0 |], p.LookupRange("Beta", Number 1.0, Number 3.0))
        Assert.AreEqual(ValueArray [| Number 3.0; Number 3.0 |], p.LookupRange("Gamma", Number 0.0, Number 1.0, null))

    [<TestMethod>]
    member this.TestLookupRangeNonNumericThrows () =
        Assert.ThrowsExactly<ArgumentException>(fun () -> (provider ()).LookupRange("Alpha", Text "a", Number 1.0) |> ignore) |> ignore
        Assert.ThrowsExactly<ArgumentException>(fun () -> (provider ()).LookupRange("Alpha", Number 1.0, Nothing) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestLookupIndex () =
        let p = provider ()
        Assert.AreEqual(Number 1.0, p.LookupIndex("Alpha", Number 7.0))
        Assert.AreEqual(Number 3.0, p.LookupIndex("Gamma", Number 0.0, null))

    [<TestMethod>]
    member this.TestLookupIndexNonNumericThrows () =
        Assert.ThrowsExactly<ArgumentException>(fun () -> (provider ()).LookupIndex("Alpha", Text "x") |> ignore) |> ignore

    [<TestMethod>]
    member this.TestMatchNames () =
        let p = provider ()
        use c = PooledNameCollector.Rent()
        p.MatchNames("*a", c)
        CollectionAssert.AreEquivalent([| "Alpha"; "Beta"; "Gamma" |], c.ToArray())
        use c2 = PooledNameCollector.Rent()
        p.MatchNames("?eta", c2, null)
        CollectionAssert.AreEqual([| "Beta" |], c2.ToArray())
