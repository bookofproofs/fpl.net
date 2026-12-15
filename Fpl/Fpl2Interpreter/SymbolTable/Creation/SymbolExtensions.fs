/// <summary>
/// Provides specialized evaluators for AST nodes related to symbol extensions of the FPL
/// language. Evaluators update interpreter state on the shared <c>heap</c>, set expression
/// and auxiliary information on evaluation frames, and create extension blocks when needed.
/// </summary>
/// <remarks>
/// This module handles parser-produced AST nodes that declare or define symbol-related
/// constructs such as prefix/postfix/infix operators, precedences, and definition extensions.
/// The primary side effects are performed on <c>heap.Eval</c> (evaluation stack frames)
/// and <c>heap.Helper</c> (helper flags and run-order allocation).
/// </remarks>
module Fpl2Interpreter.SymbolTable.Creation.SymbolExtensions
open Fpl0Base.Primitives
open Fpl1Parser.Types
open Fpl2Interpreter.BasicTypes
open Fpl2Interpreter.SymbolTable.Storage.Heap
open Fpl2Interpreter.SymbolTable.Types3.Extensions
open Fpl2Interpreter.SymbolTable.Creation.Forward
open Fpl2Interpreter.SymbolTable.Types2.Variables
open Fpl2Interpreter.SymbolTable.Types2.Definitions


/// <summary>
/// Registers a definition node with the same type as which is being created in the symbol table
/// based on an optional symbolic notation.  
/// </summary>
/// <param name="def">Actual definition node being created in the symbol table</param>
/// <param name="symbol">User-defined symbol of the definition node being created in the symbol table</param>
/// <param name="pos1">Starting position of the symbol declaration.</param>
/// <param name="pos1">Ending position of the symbol declaration.</param>
/// <returns>Unit</returns>
/// <remarks>
/// A helper to support the language server services "rename", "go-to-definition", and "find-references" 
/// when the cursor position points to the symbol instead of the PascalCase identifier of the definition.
/// </remarks>
let private registerSymbolDeclarationNode (def:FplGenericNode) symbol pos1 pos2 =
    match def with
    | :? FplPredicate ->
        let node = new FplPredicate((pos1, pos2),def,0)
        node.FplId <- symbol
        node.TypeId <- symbol
        heap.SymbolTable.NodesCollector.Add node
    | :? FplFunctionalTerm ->
        let node = new FplFunctionalTerm((pos1, pos2),def,0)
        node.FplId <- symbol
        node.TypeId <- symbol
        heap.SymbolTable.NodesCollector.Add node
    | _ ->
        let node = new FplClass((pos1, pos2),def,0)
        node.FplId <- symbol
        node.TypeId <- symbol
        heap.SymbolTable.NodesCollector.Add node


/// <summary>
/// Evaluate an AST node that pertains to symbol extension declarations or definitions.
/// </summary>
/// <param name="ast">AST node to evaluate. Expected node shapes include:
/// <c>Ast.SymbolDecl</c>, <c>Ast.PrefixDecl</c>, <c>Ast.PostfixDecl</c>,
/// <c>Ast.InfixDeclWithPrecedence</c>, <c>Ast.Precedence</c>,
/// <c>Ast.DefinitionExtension</c>, <c>Ast.ExtensionSignature</c>,
/// <c>Ast.ExtensionRegex</c>, and <c>Ast.ExtensionAssignment</c>.</param>
/// <returns>Unit. The function performs side effects on interpreter state (heap and evaluation frames).</returns>
/// <remarks>
/// Behavior by AST shape:
/// - <c>Ast.SymbolDecl</c>, <c>Ast.PrefixDecl</c>, <c>Ast.PostfixDecl</c>:
///   Set the <c>ExpressionType</c> of the current evaluation frame to the corresponding <c>FixType</c>.
/// - <c>Ast.InfixDeclWithPrecedence</c>:
///   Evaluates the precedence AST child(s), then stores the symbol and evaluated auxiliary
///   precedence information as <c>FixType.Infix</c> on the current frame.
/// - <c>Ast.Precedence</c>:
///   Stores precedence information in the current frame's <c>AuxiliaryInfo</c>.
/// - <c>Ast.DefinitionExtension</c>:
///   Creates a new <c>FplExtension</c> block with the current parent frame, pushes it onto the
///   eval stack, evaluates name, signature and term children, and then pops the block.
///   The block receives a run-order id from <c>heap.Helper.GetNextAvailableFplBlockRunOrder</c>.
/// - <c>Ast.ExtensionSignature</c>, <c>Ast.ExtensionAssignment</c>:
///   Evaluate signature and assignment children. During <c>ExtensionAssignment</c> evaluation,
///   <c>heap.Helper.InSignatureEvaluation</c> is toggled to true to signal signature-context evaluation.
/// - <c>Ast.ExtensionRegex</c>:
///   Stores the regex string into the current frame's <c>TypeId</c>.
/// </remarks>
/// <exception cref="System.Exception">
/// Raised via <c>failwith</c> when <paramref name="ast"/> is not recognized as a node relevant
/// to symbol extensions.
/// </exception>
let evalExtendSymbols ast =
    match ast with
    | Ast.SymbolDecl((pos1, pos2), symbol) -> 
        let fv = heap.Eval.PeekEvalStack()
        registerSymbolDeclarationNode fv symbol pos1 pos2
        fv.ExpressionType <- FixType.Symbol(symbol, (pos1, pos2))
    | Ast.PrefixDecl((pos1, pos2), symbol) ->
        let fv = heap.Eval.PeekEvalStack()
        registerSymbolDeclarationNode fv symbol pos1 pos2
        fv.ExpressionType <- FixType.Prefix(symbol, (pos1, pos2))
    | Ast.PostfixDecl((pos1, pos2), symbol) -> 
        let fv = heap.Eval.PeekEvalStack()
        registerSymbolDeclarationNode fv symbol pos1 pos2
        fv.ExpressionType <- FixType.Postfix(symbol, (pos1, pos2))
    | Ast.InfixDeclWithPrecedence((pos1, pos2), (symbol, precedenceAsts)) -> 
        let fv = heap.Eval.PeekEvalStack()
        registerSymbolDeclarationNode fv symbol pos1 pos2
        evalRef.Value precedenceAsts
        fv.ExpressionType <- FixType.Infix(symbol, fv.AuxiliaryInfo, (pos1, pos2))
    | Ast.Precedence((pos1, pos2), precedence) ->
        let fv = heap.Eval.PeekEvalStack()
        fv.AuxiliaryInfo <- precedence
    // Definitions of extensions
    | Ast.DefinitionExtension((pos1, pos2), ((extensionNameAst, extensionSignatureAst), extensionTermAst)) ->
        let parent = heap.Eval.PeekEvalStack()
        let fv = new FplExtension((pos1,pos2), parent, heap.Helper.GetNextAvailableFplBlockRunOrder)
        heap.Eval.PushEvalStack(fv)
        evalRef.Value extensionNameAst
        evalRef.Value extensionSignatureAst
        evalRef.Value extensionTermAst
        heap.Eval.PopEvalStack()
    | Ast.ExtensionSignature((pos1, pos2), (extensionAssignmentAst, extensionMappingAst)) ->
        evalRef.Value extensionAssignmentAst
        evalRef.Value extensionMappingAst
    | Ast.ExtensionRegex s -> 
        let fv = heap.Eval.PeekEvalStack()
        fv.TypeId <- s
    | Ast.ExtensionAssignment((pos1, pos2), (varAst, extensionRegexAst)) ->
        heap.Helper.InSignatureEvaluation <- true
        evalRef.Value varAst
        evalRef.Value extensionRegexAst
        heap.Helper.InSignatureEvaluation <- false
    | _ ->
        failwith (sprintf "{%O} is not a node needed for symbol extensions" ast)
