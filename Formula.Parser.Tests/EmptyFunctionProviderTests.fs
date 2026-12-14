//-----------------------------------------------------------------------
// <copyright file="EmptyFunctionProviderTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System.Collections.Generic
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser

[<TestClass>]
type EmptyFunctionProviderTests () =

    let provider = EmptyFunctionProvider.Instance :> IFunctionProvider

    [<TestMethod>]
    member this.TestInstanceIsSingleton () =
        Assert.AreSame(EmptyFunctionProvider.Instance, EmptyFunctionProvider.Instance)

    [<TestMethod>]
    member this.TestKnownFunctionsIsEmpty () =
        Assert.IsTrue(Seq.isEmpty provider.KnownFunctions)

    [<TestMethod>]
    member this.TestIsDefinedReturnsFalse () =
        Assert.IsFalse(provider.IsDefined "SUM")
        Assert.IsFalse(provider.IsDefined "")

    [<TestMethod>]
    member this.TestLookupThrows () =
        Assert.ThrowsExactly<KeyNotFoundException>(fun () -> provider.Lookup "SUM" |> ignore) |> ignore
