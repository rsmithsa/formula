//-----------------------------------------------------------------------
// <copyright file="AstTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser
open Formula.Parser.Ast

[<TestClass>]
type AstIdentifierTests () =

    [<TestMethod>]
    member this.TestIdentifierValue () =
        Assert.AreEqual("A", (Identifier "A").IdentifierValue)
        Assert.AreEqual("A", (Identifier "A").Value)

    [<TestMethod>]
    member this.TestWildcardIdentifierValue () =
        Assert.AreEqual("A*", (WildcardIdentifier "A*").Value)

    [<TestMethod>]
    member this.TestWildcardIdentifierValueThrows () =
        Assert.ThrowsExactly<InvalidOperationException>(fun () -> (WildcardIdentifier "A*").IdentifierValue |> ignore) |> ignore

    [<TestMethod>]
    member this.TestImplicitConversionToString () =
        Assert.AreEqual("A", identifier.op_Implicit(Identifier "A"))
        Assert.AreEqual("A*", identifier.op_Implicit(WildcardIdentifier "A*"))

[<TestClass>]
type AstValueTests () =

    [<TestMethod>]
    member this.TestImplicitFromFloat () =
        Assert.AreEqual(Number 1.5, value.op_Implicit(1.5))

    [<TestMethod>]
    member this.TestImplicitFromBool () =
        Assert.AreEqual(Boolean true, value.op_Implicit(true))

    [<TestMethod>]
    member this.TestImplicitFromString () =
        Assert.AreEqual(Text "abc", value.op_Implicit("abc"))
        Assert.AreEqual(Nothing, value.op_Implicit(""))
        Assert.AreEqual(Nothing, value.op_Implicit((null: string)))

    [<TestMethod>]
    member this.TestImplicitFromNullableFloat () =
        Assert.AreEqual(Number 2.0, value.op_Implicit(Nullable<float>(2.0)))
        Assert.AreEqual(Nothing, value.op_Implicit(Nullable<float>()))

    [<TestMethod>]
    member this.TestImplicitFromNullableBool () =
        Assert.AreEqual(Boolean false, value.op_Implicit(Nullable<bool>(false)))
        Assert.AreEqual(Nothing, value.op_Implicit(Nullable<bool>()))

    [<TestMethod>]
    member this.TestImplicitFromArray () =
        let arr = [| Number 1.0; Text "a"; Nothing |]
        Assert.AreEqual(ValueArray arr, value.op_Implicit(arr))

    [<TestMethod>]
    member this.TestEqualityOperators () =
        Assert.IsTrue(value.op_Equality(Number 1.0, Number 1.0))
        Assert.IsFalse(value.op_Equality(Number 1.0, Text "1"))
        Assert.IsTrue(value.op_Inequality(Number 1.0, Number 2.0))
        Assert.IsFalse(value.op_Inequality(Nothing, Nothing))

    [<TestMethod>]
    member this.TestComparisonOperators () =
        Assert.IsTrue(value.op_LessThan(Number 1.0, Number 2.0))
        Assert.IsFalse(value.op_LessThan(Number 2.0, Number 2.0))
        Assert.IsTrue(value.op_LessThanOrEqual(Number 2.0, Number 2.0))
        Assert.IsTrue(value.op_GreaterThan(Number 3.0, Number 2.0))
        Assert.IsFalse(value.op_GreaterThan(Number 2.0, Number 2.0))
        Assert.IsTrue(value.op_GreaterThanOrEqual(Number 2.0, Number 2.0))

    [<TestMethod>]
    member this.TestNumberValue () =
        Assert.AreEqual(4.0, (Number 4.0).NumberValue)

    [<TestMethod>]
    member this.TestNumberValueThrowsForNonNumber () =
        Assert.ThrowsExactly<InvalidOperationException>(fun () -> (Text "x").NumberValue |> ignore) |> ignore
        Assert.ThrowsExactly<InvalidOperationException>(fun () -> Nothing.NumberValue |> ignore) |> ignore
