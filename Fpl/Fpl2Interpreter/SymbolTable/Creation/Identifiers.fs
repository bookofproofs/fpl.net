/// <summary>
/// Specialized evaluators for AST nodes that represent identifiers and identifier dispatchers.
/// </summary>
/// <remarks>
/// This module inspects identifier-related AST nodes and updates the interpreter evaluation
/// stack and nodes (top of stack) accordingly. It resolves candidates for predicates and types,
/// sets identifier and type information on the relevant evaluation nodes, and emits project
/// diagnostics (IDxxx, PRxxx) through the emitter helpers when ambiguities or errors are detected.
/// The function performs side-effects on the global interpreter <c>heap</c> and may call other
/// evaluator modules via <c>evalRef.Value</c>.
/// </remarks>
module Fpl2Interpreter.SymbolTable.Creation.Identifiers
open System
open Fpl0Base.Primitives
open Fpl1Parser.Types
open Fpl0Base.Errors.Emitter
open Fpl0Base.Errors.Messages
open Fpl2Interpreter.BasicTypes
open Fpl2Interpreter.Helpers.Checks
open Fpl2Interpreter.Helpers.Basic
open Fpl2Interpreter.SymbolTable.Storage.Heap
open Fpl2Interpreter.SymbolTable.Storage.Util
open Fpl2Interpreter.SymbolTable.Types2.Variables
open Fpl2Interpreter.SymbolTable.Types2.References
open Fpl2Interpreter.SymbolTable.Types3.DefinitionProperties
open Fpl2Interpreter.SymbolTable.Types3.Extensions
open Fpl2Interpreter.SymbolTable.Types3.Delegates
open Fpl2Interpreter.SymbolTable.Types3.ForStmt
open Fpl2Interpreter.SymbolTable.ExpressionMatching
open Fpl2Interpreter.SymbolTable.Types4.Proofs
open Fpl2Interpreter.SymbolTable.Creation.Forward

/// <summary>
/// Evaluate an identifier or identifier-dispatcher AST node and apply its semantics to the current evaluation context.
/// </summary>
/// <param name="ast">An AST node expected to represent an identifier or identifier dispatcher (for example
/// <c>PascalCaseId</c>, <c>PredicateIdentifier</c>, <c>ArgumentIdentifier</c>, etc.).</param>
/// <returns>Unit. The function updates the top evaluation node on the interpreter stack and performs side effects
/// such as setting <c>FplId</c>, <c>TypeId</c>, linking references, or pushing auxiliary nodes.</returns>
/// <remarks>
/// - The evaluator mutates global interpreter state via <c>heap</c> and uses diagnostic emitters such as
///   <c>emitID008Diagnostics</c>, <c>emitID010Diagnostics</c>, <c>emitID017Diagnostics</c>, <c>emitPR005Diagnostics</c>.
/// - Candidate resolution uses helpers like <c>findCandidatesByName</c>, <c>findPropertyCandidatesByNameInBlock</c>
///   and <c>filterCandidates</c>. For ambiguous or missing candidates appropriate diagnostics are emitted.
/// - Some AST cases call into the main evaluator via <c>evalRef.Value</c> for nested AST evaluation.
/// </remarks>
/// <exception cref="System.Exception">
/// Thrown via <c>failwith</c> when the supplied <paramref name="ast"/> is not recognized as an identifier node.
/// </exception>
let evalIdentifiers ast =
    match ast with
    | Ast.PascalCaseId ((pos1, pos2), pascalCaseId) ->
        let fv = heap.Eval.PeekEvalStack()
        match fv.Name with
        | LiteralAxL
        | LiteralThmL
        | LiteralPropL
        | LiteralLemL
        | LiteralConjL
        | LiteralCorL
        | PrimFunctionalTermL
        | PrimPredicateL
        | LiteralPrfL
        | PrimMandatoryFunctionalTermL
        | PrimMandatoryPredicateL
        | PrimPredicateL
        | PrimFunctionalTermL
        | PrimRuleOfInference -> 
            fv.FplId <- pascalCaseId
        | LiteralCtorL ->
            fv.FplId <- pascalCaseId
            fv.TypeId <- pascalCaseId
            fv.ErrorOccurred <- emitID008Diagnostics pascalCaseId fv.Parent.Value.FplId pos1 pos2
        | PrimClassL ->
            fv.FplId <- pascalCaseId
            fv.TypeId <- pascalCaseId
        | _ -> ()

    | Ast.BaseClassName((pos1, pos2), identifier) ->
        let fv = heap.Eval.PeekEvalStack()
        fv.FplId <- identifier
        fv.TypeId <- identifier
        let candidates = findCandidatesByName identifier false true
        if candidates.Length = 0 then 
            fv.ErrorOccurred <- emitID010Diagnostics identifier pos1 pos2
    | Ast.PredicateIdentifier((pos1, pos2), identifier) ->
        let fv = heap.Eval.PeekEvalStack()
        let searchIdentifier = 
            if heap.Helper.InReferenceToProofOrCorollary then 
                $"{identifier}{fv.FplId}"
            else
                identifier
            
        let candidatesFromTheory = findCandidatesByName searchIdentifier false heap.Helper.InReferenceToProofOrCorollary
        let candidatesLocal = findPropertyCandidatesByNameInBlock fv searchIdentifier
        let candidatesOfMapping = findCandidateOfExtensionMapping fv searchIdentifier
        let candidates, candidatesNames =  filterCandidates (candidatesFromTheory @ candidatesLocal @ candidatesOfMapping) searchIdentifier true
        let correctIds (fv1:FplGenericNode) = 
            match fv with 
            | :? FplForInStmtDomain -> 
                fv1.FplId <- searchIdentifier
                fv1.TypeId <- searchIdentifier
            | :? FplReference -> 
                fv1.FplId <- searchIdentifier
                fv1.TypeId <- searchIdentifier
            | :? FplGenericJustificationItem as fvJi -> 
                fvJi.FplId <- searchIdentifier
            | _ -> ()

        match candidates.Length with
        | 0 -> 
            match fv.Parent with
            | Some (:? FplReference as parent) when parent.DottedChild.IsSome && Object.ReferenceEquals(fv, parent.DottedChild.Value) ->
                // do not emit ID010 diagnostics, if fv is a dotted child, whose identifier we are still being evaluated
                // only with this identifier, it will be possible in AST.PredicateWithOptSpecification to search for correct candidates 
                () 
            | _ -> 
                // otherwise, issue ID010 diagnostics
                fv.ErrorOccurred <- emitID010Diagnostics identifier pos1 pos2
            match fv with 
            | :? FplVariableArray as arr -> arr.SetType identifier None pos1 pos2
            | :? FplMapping as map -> map.SetType identifier None pos1 pos2
            | :? FplVariable ->
                let fvWithValue = fv :?> FplGenericHasValue
                fvWithValue.TypeId <- identifier
                fvWithValue.SetDefaultValue()
            | _ -> correctIds fv 
        | 1 ->
            let candidate = candidates.Head
            match fv with 
            | :? FplVariableArray as arr ->  arr.SetType identifier (Some candidate) pos1 pos2
            | :? FplMapping as map -> 
                let candidate = candidates.Head
                // mappings can point to classes 
                map.SetType identifier (Some candidate) pos1 pos2
            | :? FplVariable -> 
                fv.TypeId <- identifier
                fv.RefersTo <- Some candidate
            | :? FplReference ->
                fv.StartPos <- pos1
                fv.EndPos <- pos2
                correctIds fv
            | _ -> correctIds fv
        | _ ->
            match fv with 
            | :? FplMapping 
            | :? FplVariable ->
                let candidatesNames =
                    candidates
                    |> List.map (fun fv ->
                        if isDefinition fv then
                            qualifiedNameSimple fv
                        else
                            $"{qualifiedNameSimple fv} (incompatible: not a type)"
                    )
                    |> List.sort
                    |> numbered
                fv.ErrorOccurred <- emitID017Diagnostics identifier candidatesNames false pos1 pos2
            | _ -> correctIds fv
    | Ast.NamespaceIdentifier((pos1, pos2), asts) ->
        asts |> List.map evalRef.Value |> ignore
    | Ast.ClassIdentifier((pos1, pos2), ast1) ->
        evalRef.Value ast1
        let fv = heap.Eval.PeekEvalStack()
        fv.EndPos <- pos2
    | Ast.AliasedNamespaceIdentifier((pos1, pos2), (ast1, optAst)) ->
        evalRef.Value ast1
        optAst |> Option.map evalRef.Value |> ignore
    | Ast.ArgumentIdentifier((pos1, pos2), argumentId) -> 
        let testNode = heap.Eval.PeekEvalStack()
        match testNode with
        | :? FplJustification as justification ->
            match justification.Parent with
            | Some argument -> argument.FplId <- argumentId.Substring(0,argumentId.Length-1) // argument id without the "." at the end
            | _ -> ()
        | :? FplArgument as argument ->
            argument.FplId <- argumentId.Substring(0,argumentId.Length-1)
        | _ -> ()
    | Ast.RefArgumentIdentifier((pos1, pos2), argumentId) -> 
        let fv = heap.Eval.PeekEvalStack()
        match fv.Name with 
        | PrimJIByProofArgument -> fv.FplId <- $"{fv.FplId}:{argumentId}"
        | PrimArgInfRevoke -> fv.FplId <- argumentId
        | PrimJustificationL -> 
            let fvAi = new FplJustificationItemByRefArgument((pos1, pos2), fv)
            fvAi.FplId <- argumentId
            let just = fvAi.ParentJustification
            let arg = just.ParentArgument
            let proof = arg.ParentProof
            if not (proof.HasArgument argumentId) then
                fvAi.ErrorOccurred <- emitPR005Diagnostics argumentId pos1 pos2
            else
                fvAi.RefersTo <- Some proof.Scope[argumentId]
            heap.Eval.PushEvalStack(fvAi)
            heap.Eval.PopEvalStack()
        | _ -> ()
    | Ast.DelegateName((pos1, pos2), delegateId) ->
        let fv = heap.Eval.PeekEvalStack()
        match delegateId with 
        | PrimDelegateEqualL -> 
            let deleg = new FplEquality(delegateId, (pos1, pos2), fv)
            heap.Eval.PushEvalStack(deleg)
        | PrimDelegateDecrementL -> 
            let deleg = new FplDecrement(delegateId, (pos1, pos2), fv)
            heap.Eval.PushEvalStack(deleg)
        | _ -> 
            let deleg = new FplReference((pos1, pos2), fv)
            deleg.FplId <- delegateId
            deleg.TypeId <- delegateId
            heap.Eval.PushEvalStack(deleg)
            deleg.ErrorOccurred <- emitID013Diagnostics $"Unknown delegate `{delegateId}`." pos1 pos2
    | Ast.ExtensionName((pos1, pos2), extensionName) ->
        let fv = heap.Eval.PeekEvalStack()
        match fv with 
        | :? FplExtension ->
            fv.FplId <- extensionName
            fv.TypeId <- extensionName
        | _ -> ()
    | Ast.ReferencingIdentifier((pos1, pos2), (predicateIdentifierAst, dollarDigitListAsts)) ->
        dollarDigitListAsts |> List.map evalRef.Value |> ignore
        evalRef.Value predicateIdentifierAst
        let fv = heap.Eval.PeekEvalStack()
        match fv with 
        | :? FplReference ->
            let candidates = findCandidatesByName fv.FplId false true
            if candidates.Length > 0 then 
                let candidate = candidates.Head
                fv.RefersTo <- Some candidate
                match fv.UltimateBlockNode with
                | Some block ->
                    fv.ErrorOccurred <- checkID025Diagnostics (qualifiedNameSimple candidate) block.Name fv.StartPos fv.EndPos
                | _ -> ()
        | _ -> ()
    | _ ->
        failwith (sprintf "{%O} is not an identifier or identifier dispatcher" ast) 
