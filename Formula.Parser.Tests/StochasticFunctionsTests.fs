//-----------------------------------------------------------------------
// <copyright file="StochasticFunctionsTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser.Ast
open Formula.Parser.Integration

[<TestClass>]
type StochasticFunctionsTests () =

    [<TestMethod>]
    member this.TestStochasticFunctionList () =
        Assert.IsTrue(StochasticFunctionProvider.Instance.IsDefined "RAND")
        Assert.IsTrue(StochasticFunctionProvider.Instance.IsDefined "RANDBETWEEN")
        
        Assert.AreEqual(2, StochasticFunctionProvider.Instance.KnownFunctions |> Seq.length)

    [<TestMethod>]
    member this.TestStochasticFunctionRand () =
        let functionImplementation = StochasticFunctionProvider.Instance.Lookup "RAND"
        Assert.AreEqual("RAND", functionImplementation.Name)

        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (List.toArray []))
        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (null))
        Assert.AreEqual((false, "RAND expects no arguments."), functionImplementation.Validate (List.toArray [Number(4.0)]))
        Assert.AreEqual((false, "RAND expects no arguments."), functionImplementation.Validate (List.toArray [Number(4.0); Number(4.0)]))
        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (List.toArray [ValueArray([||])]))
        Assert.AreEqual((false, "RAND expects no arguments."), functionImplementation.Validate (List.toArray [ValueArray([| Number(4.0) |])]))

        Assert.IsInRange(0.0, 1.0 - System.Double.Epsilon, (functionImplementation.Execute (List.toArray [])).NumberValue)

    [<TestMethod>]
    member this.TestStochasticFunctionRandBetween () =
        let functionImplementation = StochasticFunctionProvider.Instance.Lookup "RANDBETWEEN"
        Assert.AreEqual("RANDBETWEEN", functionImplementation.Name)

        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (List.toArray [Number(2.0); Number(1.0)]))
        Assert.AreEqual((false, "RANDBETWEEN expects two arguments."), functionImplementation.Validate (List.toArray [Number(2.0)]))
        Assert.AreEqual((false, "RANDBETWEEN expects two arguments."), functionImplementation.Validate (List.toArray [Number(2.0); Number(1.0); Number(1.0)]))
        Assert.AreEqual((false, "RANDBETWEEN expects two arguments."), functionImplementation.Validate (null))
        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (List.toArray [ValueArray([| Number(2.0); Number(1.0) |])]))
        Assert.AreEqual((true, (null: string)), functionImplementation.Validate (List.toArray [Number(2.0); ValueArray([| Number(1.0) |])]))
        Assert.AreEqual((false, "RANDBETWEEN expects two arguments."), functionImplementation.Validate (List.toArray [ValueArray([| Number(2.0); Number(1.0); Number(1.0) |])]))

        Assert.AreEqual(Nothing, functionImplementation.Execute (List.toArray [Number(3.0); Number(1.0)]))
        Assert.AreEqual(Number(2.0), functionImplementation.Execute (List.toArray [Number(2.0); Number(2.0)]))
        Assert.IsInRange(2, 3, int (functionImplementation.Execute (List.toArray [Number(2.0); Number(3.0)])).NumberValue)
        Assert.AreEqual(Nothing, functionImplementation.Execute (List.toArray [Number(2.0); Nothing]))
        Assert.AreEqual(Nothing, functionImplementation.Execute (List.toArray [Nothing; Number(2.0)]))

        let rand = Random(42)
        let a = rand.Next(100);
        let b = a + rand.Next(100);
        Assert.IsInRange(a, b, int (functionImplementation.Execute (List.toArray [Number(a); Number(b)])).NumberValue)
