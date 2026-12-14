//-----------------------------------------------------------------------
// <copyright file="InterpreterTests.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Tests

open System
open FParsec.CharParsers
open Microsoft.VisualStudio.TestTools.UnitTesting

open Formula.Parser
open Formula.Parser.Ast
open Formula.Parser.Parser
open Formula.Parser.Interpreter
open Formula.Parser.Integration
open TestHelper

[<TestClass>]
type InterpreterTests () =

    let varMap = MapVariableProvider(Map.empty
                                        .Add("MyVar", 42.0)
                                        .Add("MyVar1", 4.2)
                                        .Add("_MyVar_1", 0.42)
                                        .Add("My Long Variable", 0.42)
                                        .Add("My Long @$#% Variable 2", 0.42)
                                        .Add("V1", 1.0)
                                        .Add("V2", 2.0)
                                        .Add("V3", 3.0)
                                        .Add("V42", 42.0))

    [<TestMethod>]
    member this.TestInterpretNumberConstant () =
        let result = parseFormulaString "42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretBooleanConstant () =
        let result = parseFormulaString "true"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretTextConstant () =
        let result = parseFormulaString "\"123\""
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(123.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretNegationConstant () =
        let result = parseFormulaString "-42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(-42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretAdditionConstant () =
        let result = parseFormulaString "1 + 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 + 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretSubtractionConstant () =
        let result = parseFormulaString "1 - 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 - 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretMultiplicationConstant () =
        let result = parseFormulaString "1 * 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 * 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretDivisionConstant () =
        let result = parseFormulaString "1 / 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 / 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretPowerConstant () =
        let result = parseFormulaString "1 ^ 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 ** 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretModulusConstant () =
        let result = parseFormulaString "1 % 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 % 42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretOrderOfOperations1 () =
        let result = parseFormulaString "1 + 42 * 2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 + 42.0 * 2.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretOrderOfOperations2 () =
        let result = parseFormulaString "(1 + 42) * 2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some((1.0 + 42.0) * 2.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretOrderOfOperations3 () =
        let result = parseFormulaString "(1 + 42) * 2^3"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some((1.0 + 42.0) * 2.0 ** 3.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretOrderOfOperations4 () =
        let result = parseFormulaString "1 + 42 % 2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0 + 42.0 % 2.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariable1 () =
        let result = parseFormulaString "MyVar"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Helpers.castToDouble(varMap.Lookup "MyVar"), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariable2 () =
        let result = parseFormulaString "MyVar1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Helpers.castToDouble(varMap.Lookup "MyVar1"), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariable3 () =
        let result = parseFormulaString "_MyVar_1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Helpers.castToDouble(varMap.Lookup "_MyVar_1"), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariable4 () =
        let result = parseFormulaString "[My Long Variable]"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Helpers.castToDouble(varMap.Lookup "My Long Variable"), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariable5 () =
        let result = parseFormulaString "[My Long @$#% Variable 2]"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Helpers.castToDouble(varMap.Lookup "My Long @$#% Variable 2"), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariableOrderOfOperations1 () =
        let result = parseFormulaString "V1 + V42 * V2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(!!> Helpers.castToDouble(varMap.Lookup "V1") + !!> Helpers.castToDouble(varMap.Lookup "V42") * !!> Helpers.castToDouble(varMap.Lookup "V2")), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariableOrderOfOperations2 () =
        let result = parseFormulaString "(V1 + V42) * V2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some((!!> Helpers.castToDouble(varMap.Lookup "V1") + !!> Helpers.castToDouble(varMap.Lookup "V42")) * !!> Helpers.castToDouble(varMap.Lookup "V2")), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariableOrderOfOperations3 () =
        let result = parseFormulaString "(V1 + V42) * V2^V3"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some((!!> Helpers.castToDouble(varMap.Lookup "V1") + !!> Helpers.castToDouble(varMap.Lookup "V42")) * !!> Helpers.castToDouble(varMap.Lookup "V2") ** !!> Helpers.castToDouble(varMap.Lookup "V3")), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretVariableOrderOfOperations4 () =
        let result = parseFormulaString "V1 + V42 % V2"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(!!> Helpers.castToDouble(varMap.Lookup "V1") + !!> Helpers.castToDouble(varMap.Lookup "V42") % !!> Helpers.castToDouble(varMap.Lookup "V2")), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretFunction () =
        let result = parseFormulaString "COUNT()"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "COUNT").Execute (List.toArray []))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretFunctionWithParameters () =
        let result = parseFormulaString "SUM(1 + 42, MyVar)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "SUM").Execute (List.toArray [Number(1.0 + 42.0); varMap.Lookup "MyVar"]))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretFunctionOfFunction () =
        let result = parseFormulaString "COUNT(COUNT())"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "COUNT").Execute (List.toArray [(DefaultFunctionProvider.Instance.Lookup "COUNT").Execute (List.toArray [])]))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretFunctionOfFunctionWithRange () =
        let result = parseFormulaString "SUM(SUM(1 + 42, MyVar|1:10|), 1)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "SUM").Execute (List.toArray [(DefaultFunctionProvider.Instance.Lookup "SUM").Execute ([| Number(1.0 + 42.0); varMap.LookupRange "MyVar" (Number(1.0)) (Number(10.0)) |]); Number(1.0)]))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
    
    [<TestMethod>]
    member this.TestInterpretFunctionWithRange () =
        let result = parseFormulaString "SUM(1 + 42, MyVar|1:10|)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "SUM").Execute ([| Number(1.0 + 42.0); varMap.LookupRange "MyVar" (Number(1.0)) (Number(10.0)) |]))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
            
    [<TestMethod>]
    member this.TestInterpretFunctionWithIndex () =
        let result = parseFormulaString "SUM(1 + 42, MyVar|1|)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Helpers.castToDouble((DefaultFunctionProvider.Instance.Lookup "SUM").Execute ([| Number(1.0 + 42.0); varMap.LookupIndex "MyVar" (Number(1.0)) |]))
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretLogicalTrue () =
        let result = parseFormulaString "true"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretLogicalFalse () =
        let result = parseFormulaString "false"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(0.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretInversion () =
        let result = parseFormulaString "!false"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretLogicalAnd () =
        let result = parseFormulaString "true && false"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(0.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretLogicalOr () =
        let result = parseFormulaString "true || false"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonEqual () =
        let result = parseFormulaString "42 = 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(0.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonNotEqual () =
        let result = parseFormulaString "42 <> 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonGreaterThan () =
        let result = parseFormulaString "42 > 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonLessThan () =
        let result = parseFormulaString "42 < 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(0.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonGreaterThanEqual () =
        let result = parseFormulaString "42 >= 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretComparisonLessThanEqual () =
        let result = parseFormulaString "42 <= 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(0.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretBranch1 () =
        let result = parseFormulaString "IF true THEN 42 ELSE 1"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretBranch2 () =
        let result = parseFormulaString "IF(42<=1)THEN(42)ELSE(1)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretNothingArithmetic () =
        let result = parseFormulaString "-1 * (42 + null)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(None, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretNothingNegation () =
        let result = parseFormulaString "-null"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(None, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
            
    [<TestMethod>]
    member this.TestInterpretBug51Variable () =
        let result = parseFormulaString "MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar + MyVar"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Some(Helpers.castToDouble(varMap.Lookup "MyVar").Value * 20.0)
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
            
    [<TestMethod>]
    member this.TestInterpretBug51Constant () =
        let result = parseFormulaString "1 + 2 + 3 + 4 + 5 + 6 + 7 + 8 + 9 + 10 + 11 + 12 + 13 + 14 + 15 + 16 + 17 + 18 + 19 + 20"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            let expected = Some(210.0)
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretBug55IndexVariable () =
        let result = parseFormulaString "MyVar|13|"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            let expected = Some(Helpers.castToDouble(varMap.LookupIndex "MyVar" (Number(13.0))).Value)
            Assert.AreEqual(expected, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
            
    [<TestMethod>]
    member this.TestInterpretCoalesceConstant () =
        let result = parseFormulaString "1 ?? 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(1.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)
            
    [<TestMethod>]
    member this.TestInterpretCoalesceNothingConstant () =
        let result = parseFormulaString "null ?? 42"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast MapVariableProvider.Empty DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(42.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretWildcard () =
        let result = parseFormulaString "SUM({V*})"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(48.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretWildcardNoMatch () =
        let result = parseFormulaString "SUM({Z*})"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(None, value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretWildcardWithIndex () =
        let result = parseFormulaString "SUM({V*}|1|)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(48.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretWildcardWithRange () =
        let result = parseFormulaString "SUM({V*}|1:20|)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(960.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)

    [<TestMethod>]
    member this.TestInterpretWildcardWithRange2 () =
        let result = parseFormulaString "SUM({V*}|1:1|)"
        match result with
        | Success (ast, userState, endPos) ->
            let value = interpretFormula ast varMap DefaultFunctionProvider.Instance
            Assert.AreEqual(Some(48.0), value);
        | Failure (msg, error, userState) ->
            Assert.Fail(msg)