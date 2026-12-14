//-----------------------------------------------------------------------
// <copyright file="CompositeFunctionProviderTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System.Collections.Generic
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser
open Formula.Parser.Ast
open Formula.Parser.Integration

/// A function that always returns a fixed value, so tests can tell which provider served it.
type private ConstantFunction(name: string, result: float) =
    interface IFunctionImplementation with
        member this.Name = name
        member this.IsNonDeterministic = false
        member this.Execute _ = Number result
        member this.Validate (_, message) =
            message <- ""
            true

type private StubFunctionProvider(functions: IFunctionImplementation list) =
    let map = functions |> List.map (fun f -> f.Name, f) |> Map.ofList
    interface IFunctionProvider with
        member this.KnownFunctions = map |> Map.keys :> seq<string>
        member this.IsDefined name = map.ContainsKey name
        member this.Lookup name = map.[name]

[<TestClass>]
type CompositeFunctionProviderTests () =

    static let stub (fs: (string * float) list) =
        StubFunctionProvider([ for (n, r) in fs -> ConstantFunction(n, r) :> IFunctionImplementation ]) :> IFunctionProvider

    static let composite () =
        CompositeFunctionProvider([ stub [ "ONE", 1.0; "DUP", 10.0 ]; stub [ "TWO", 2.0; "DUP", 20.0 ] ]) :> IFunctionProvider

    [<TestMethod>]
    member this.TestKnownFunctionsIsUnion () =
        CollectionAssert.AreEquivalent([| "DUP"; "ONE"; "TWO" |], (composite ()).KnownFunctions |> Seq.toArray)

    [<TestMethod>]
    member this.TestIsDefined () =
        let p = composite ()
        Assert.IsTrue(p.IsDefined "ONE")
        Assert.IsTrue(p.IsDefined "TWO")
        Assert.IsFalse(p.IsDefined "THREE")

    [<TestMethod>]
    member this.TestLookupDelegatesToOwningProvider () =
        let p = composite ()
        Assert.AreEqual(Number 1.0, (p.Lookup "ONE").Execute [||])
        Assert.AreEqual(Number 2.0, (p.Lookup "TWO").Execute [||])

    [<TestMethod>]
    member this.TestLaterProviderWinsOnDuplicateName () =
        Assert.AreEqual(Number 20.0, ((composite ()).Lookup "DUP").Execute [||])

    [<TestMethod>]
    member this.TestLookupUnknownThrows () =
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> (composite ()).Lookup "THREE" |> ignore) |> ignore

    [<TestMethod>]
    member this.TestWithBuiltInProviders () =
        let p = CompositeFunctionProvider([ DefaultFunctionProvider.Instance; FinancialFunctionProvider.Instance ]) :> IFunctionProvider
        Assert.IsTrue(p.IsDefined "SUM")
        Assert.IsTrue(p.IsDefined "PMT")
        Assert.AreEqual("PMT", (p.Lookup "PMT").Name)

    [<TestMethod>]
    member this.TestEmpty () =
        let p = CompositeFunctionProvider([]) :> IFunctionProvider
        Assert.IsTrue(Seq.isEmpty p.KnownFunctions)
        Assert.IsFalse(p.IsDefined "SUM")
