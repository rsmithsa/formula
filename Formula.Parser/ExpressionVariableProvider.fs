//-----------------------------------------------------------------------
// <copyright file="ExpressionVariableProvider.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Integration

open Formula.Parser
open Formula.Parser.Ast
open Formula.Parser.Parser
open Formula.Parser.ConstantFolder
open Formula.Parser.ILCompiler

type ExpressionVariableProvider(expressionMap: Map<string, IAstItem<expr>>, functionProvider: IFunctionProvider, ?variableProvider: IVariableProvider) =

    static let dictionaryToMap (dictionary : System.Collections.Generic.IDictionary<_, _>) = 
        dictionary 
        |> Seq.map (|KeyValue|)  
        |> Map.ofSeq

    // The map is immutable, so cache its keys once: enumerating Map.Keys allocates per call.
    let expressionNames = [| for KeyValue(k, _) in expressionMap -> k |]

    new(expressions: System.Collections.Generic.IDictionary<string, IAstItem<expr>>, functionProvider: IFunctionProvider, variableProvider: IVariableProvider) = ExpressionVariableProvider(dictionaryToMap expressions, functionProvider, ?variableProvider = Option.ofObj variableProvider)

    new(expressions: System.Collections.Generic.IDictionary<string, string>, functionProvider: IFunctionProvider, variableProvider: IVariableProvider) =
        let expressionMap =
            dictionaryToMap expressions
            |> Map.toSeq
            |> Seq.map (fun (x, y) -> (x, parseFormula y :> IAstItem<expr>))
            |> Map.ofSeq

        ExpressionVariableProvider(expressionMap, functionProvider, ?variableProvider = Option.ofObj variableProvider)

    new(expressions: System.Collections.Generic.IDictionary<string, IAstItem<expr>>, functionProvider: IFunctionProvider) = ExpressionVariableProvider(expressions, functionProvider, null)

    new(expressions: System.Collections.Generic.IDictionary<string, string>, functionProvider: IFunctionProvider) = ExpressionVariableProvider(expressions, functionProvider, null)

    member this.KnownExpressions: Map<string, IAstItem<expr>> = expressionMap

    member this.CompiledExpressions =
        expressionMap
        |> Map.toSeq
        |> Seq.map (fun (x, y) -> (x, foldConstantsFunctions y functionProvider |> compileFormula))
        |> Map.ofSeq

    member this.IsDefined name =
        match variableProvider with
        | None -> this.KnownExpressions.ContainsKey name
        | Some v ->
            match this.KnownExpressions.ContainsKey name with
            | true -> true
            | false -> v.IsDefined (name, this)
    member this.Lookup name =
        match variableProvider with
        | None ->
            match this.CompiledExpressions.[name].Invoke(this, functionProvider) with
            | Some x -> Number(x)
            | None -> Nothing
        | Some v ->
            match this.CompiledExpressions.TryGetValue name with
            | (true, f) ->
                match f.Invoke(this, functionProvider) with
                | Some x -> Number(x)
                | None -> Nothing
            | (false, f) -> v.Lookup (name, this)

    member this.LookupRange name lower upper =
        match variableProvider with
        | None ->
            let result =
                match this.CompiledExpressions.[name].Invoke(this, functionProvider) with
                | Some x -> Number(x)
                | None -> Nothing
            
            match (lower, upper) with
            | (Number a, Number b) -> ValueArray(Array.init (int(b - a) + 1) (fun x -> result))
            | _ -> invalidArg "range" "Numeric range expected."
        | Some v ->
            match this.CompiledExpressions.TryGetValue name with
            | (true, f) ->
                let result =
                    match f.Invoke(this, functionProvider) with
                    | Some x -> Number(x)
                    | None -> Nothing
                    
                match (lower, upper) with
                | (Number a, Number b) -> ValueArray(Array.init (int(b - a) + 1) (fun x -> result))
                | _ -> invalidArg "range" "Numeric range expected."
            | (false, f) -> v.LookupRange (name, lower, upper, this)
    member this.LookupIndex name index =
        this.Lookup name
    member this.MatchNames (pattern, collector) =
        match variableProvider with
        | None ->
            Helpers.collectWildcardMatchesFromArray expressionNames pattern collector
        | Some v ->
            let distinct = DistinctNameCollector.Rent collector
            try
                Helpers.collectWildcardMatchesFromArray expressionNames pattern distinct
                v.MatchNames (pattern, distinct, this)
            finally
                distinct.Release()

    interface IVariableProvider with
        member this.IsDefined (name) = this.IsDefined name
        member this.IsDefined (name, sender) = this.IsDefined name
        member this.Lookup (name) = this.Lookup name
        member this.Lookup (name, sender) = this.Lookup name
        member this.LookupRange (name, lower, upper) = this.LookupRange name lower upper
        member this.LookupRange (name, lower, upper, sender) = this.LookupRange name lower upper
        member this.LookupIndex (name, index) = this.LookupIndex name index
        member this.LookupIndex (name, index, sender) = this.LookupIndex name index
        member this.MatchNames (pattern, collector) = this.MatchNames (pattern, collector)
        member this.MatchNames (pattern, collector, sender) = this.MatchNames (pattern, collector)
