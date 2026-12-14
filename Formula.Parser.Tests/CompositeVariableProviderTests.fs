//-----------------------------------------------------------------------
// <copyright file="CompositeVariableProviderTests.fs" company="Richard Smith">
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
type CompositeVariableProviderTests () =

    static let functions = DefaultFunctionProvider.Instance :> IFunctionProvider

    static let mapProvider (pairs: (string * float) list) =
        MapVariableProvider(Map.ofList pairs) :> IVariableProvider

    static let expressionMap = Map.ofList [ "A", parseFormula "X + 1" :> IAstItem<expr> ]

    static let matchNames (provider: IVariableProvider) pattern (sender: IVariableProvider) =
        use c = PooledNameCollector.Rent()
        provider.MatchNames(pattern, c, sender)
        c.ToArray()

    // 'Shared' is defined by both inner providers so routing order is observable.
    static let first = mapProvider [ "X", 1.0; "Shared", 10.0 ]
    static let second = mapProvider [ "Y", 2.0; "Shared", 20.0 ]
    static let composite () = CompositeVariableProvider([ first; second ]) :> IVariableProvider

    [<TestMethod>]
    member this.TestIsDefined () =
        let p = composite ()
        Assert.IsTrue(p.IsDefined "X")
        Assert.IsTrue(p.IsDefined "Y")
        Assert.IsFalse(p.IsDefined "Z")

    [<TestMethod>]
    member this.TestLookupRoutesToFirstDefiningProvider () =
        let p = composite ()
        Assert.AreEqual(Number 1.0, p.Lookup "X")
        Assert.AreEqual(Number 2.0, p.Lookup "Y")
        Assert.AreEqual(Number 10.0, p.Lookup "Shared")

    [<TestMethod>]
    member this.TestLookupRangeAndIndex () =
        let p = composite ()
        Assert.AreEqual(ValueArray [| Number 2.0; Number 2.0 |], p.LookupRange("Y", Number 1.0, Number 2.0))
        Assert.AreEqual(Number 10.0, p.LookupIndex("Shared", Number 3.0))

    [<TestMethod>]
    member this.TestMissingNameThrows () =
        let p = composite ()
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.Lookup "Z" |> ignore) |> ignore
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.LookupRange("Z", Number 1.0, Number 2.0) |> ignore) |> ignore
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.LookupIndex("Z", Number 1.0) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestSenderIsExcluded () =
        let p = composite ()
        Assert.IsFalse(p.IsDefined("X", first))
        Assert.IsTrue(p.IsDefined("X", second))
        Assert.AreEqual(Number 20.0, p.Lookup("Shared", first))
        Assert.AreEqual(ValueArray [| Number 20.0; Number 20.0 |], p.LookupRange("Shared", Number 1.0, Number 2.0, first))
        Assert.AreEqual(Number 20.0, p.LookupIndex("Shared", Number 0.0, first))
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> p.Lookup("X", first) |> ignore) |> ignore

    [<TestMethod>]
    member this.TestFactoryConstructor () =
        let factories : seq<IVariableProvider -> IVariableProvider> =
            [ (fun self -> ExpressionVariableProvider(expressionMap, functions, self) :> IVariableProvider)
              (fun _ -> mapProvider [ "X", 41.0 ]) ]
        let p = CompositeVariableProvider(factories) :> IVariableProvider
        Assert.AreEqual(Number 42.0, p.Lookup "A")
        Assert.AreEqual(Number 41.0, p.Lookup "X")
        Assert.IsFalse(p.IsDefined "Z")

    [<TestMethod>]
    member this.TestFuncFactoryConstructor () =
        let factories : seq<Func<IVariableProvider, IVariableProvider>> =
            [ Func<_, _>(fun self -> ExpressionVariableProvider(expressionMap, functions, self) :> IVariableProvider)
              Func<_, _>(fun _ -> mapProvider [ "X", 41.0 ]) ]
        let p = CompositeVariableProvider(factories) :> IVariableProvider
        Assert.AreEqual(Number 42.0, p.Lookup "A")
        Assert.AreEqual(Number 41.0, p.Lookup "X")

    [<TestMethod>]
    member this.TestMatchNamesSingleSource () =
        let p = CompositeVariableProvider([ first ]) :> IVariableProvider
        use c = PooledNameCollector.Rent()
        p.MatchNames("*", c)
        CollectionAssert.AreEquivalent([| "X"; "Shared" |], c.ToArray())
        // Two providers, but one is the sender: still a single source.
        CollectionAssert.AreEquivalent([| "Y"; "Shared" |], matchNames (composite ()) "*" first)

    [<TestMethod>]
    member this.TestMatchNamesMultipleSourcesIsDistinct () =
        CollectionAssert.AreEquivalent([| "X"; "Y"; "Shared" |], matchNames (composite ()) "*" null)

    [<TestMethod>]
    member this.TestMatchNamesNoSources () =
        let p = CompositeVariableProvider([ first ]) :> IVariableProvider
        Assert.AreEqual(0, (matchNames p "*" first).Length)
