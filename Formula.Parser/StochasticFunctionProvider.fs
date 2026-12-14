//-----------------------------------------------------------------------
// <copyright file="StochasticFunctionProvider.fs" company="Richard Smith">
//     Copyright (c) Richard Smith. All rights reserved.
// </copyright>
//-----------------------------------------------------------------------

namespace Formula.Parser.Integration

open System.Runtime.InteropServices

open Formula.Parser
open Formula.Parser.Ast

type RandFunction() =
    member this.Name =
        "RAND"
        
    member this.IsNonDeterministic = true

    member this.Execute (input: value[]) =
        Number(System.Random.Shared.NextDouble())

    member this.Validate (input: value[], [<Out>]message: string byref) =
        match isNull input with
        | true -> true
        | false ->
            let flat = Helpers.flattenValues input
            match flat.Length with
            | 0 -> true
            | _ ->
                message <- "RAND expects no arguments."
                false

    interface IFunctionImplementation with
        member this.Name = this.Name
        member this.IsNonDeterministic = this.IsNonDeterministic
        member this.Execute input = this.Execute input
        member this.Validate (input, message) = this.Validate (input, &message)

type RandBetweenFunction() =
    member this.Name =
        "RANDBETWEEN"
        
    member this.IsNonDeterministic = true

    member this.Execute (input: value[]) =
        let values = Helpers.castToDoubles input
        match (values.[0], values.[1]) with
        | (Some a, Some b) -> if a > b then Nothing else Number(System.Random.Shared.Next(int a, int b + 1))
        | _ -> Nothing

    member this.Validate (input: value[], [<Out>]message: string byref) =
        match isNull input with
        | true ->
            message <- "RANDBETWEEN expects two arguments."
            false
        | false ->
            let flat = Helpers.flattenValues input
            match flat.Length with
            | 2 -> true
            | _ ->
                message <- "RANDBETWEEN expects two arguments."
                false

    interface IFunctionImplementation with
        member this.Name = this.Name
        member this.IsNonDeterministic = this.IsNonDeterministic
        member this.Execute input = this.Execute input
        member this.Validate (input, message) = this.Validate (input, &message)

type StochasticFunctionProvider() =

    static let instance = StochasticFunctionProvider()

    let knownFunctions: Map<string, IFunctionImplementation> =
        Map.empty.
            Add("RAND", RandFunction() :> IFunctionImplementation).
            Add("RANDBETWEEN", RandBetweenFunction())

    static member Instance = instance

    member this.KnownFunctions =
        knownFunctions |> Map.toSeq |> Seq.map fst
    member this.IsDefined name = 
        knownFunctions.ContainsKey name
    member this.Lookup name =
        knownFunctions.[name]

    interface IFunctionProvider with
        member this.KnownFunctions = this.KnownFunctions
        member this.IsDefined name = this.IsDefined name
        member this.Lookup name = this.Lookup name
