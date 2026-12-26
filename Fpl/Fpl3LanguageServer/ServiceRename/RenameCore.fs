/// <summary>
/// Pure rename logic of the FPL language server: declaration lookup, new-name validation and edit computation.
/// </summary>
/// <remarks>
/// The reference set is computed by <c>findReferenceNodes</c>, the same function used by find-references,
/// so rename and find-references always agree. Identifier ranges are read from the source text, not approximated
/// from the identifier length. The module does not depend on the LSP request types, so it can be tested directly.
/// </remarks>
module Fpl3LanguageServer.ServiceRename.RenameCore

open System
open System.Collections.Generic
open System.Text.RegularExpressions
open OmniSharp.Extensions.LanguageServer.Protocol.Models
open Fpl0Base.Primitives
open Fpl2Interpreter.BasicTypes
open Fpl2Interpreter.Helpers.Checks
open Fpl2Interpreter.SymbolTable.Storage.Util
open Fpl2Interpreter.SymbolTable.Types2.Variables
open Fpl2Interpreter.SymbolTable.Types3.Extensions
open Fpl2Interpreter.SymbolTable.Types4.Proofs
open Fpl2Interpreter.SymbolTable.GoToDefinition

/// <summary>
/// Returns true if the node is a proof or a corollary. These nodes are their own declarations.
/// </summary>
/// <param name="node">Node to test.</param>
/// <returns><c>true</c> for proofs and corollaries; otherwise <c>false</c>.</returns>
/// <remarks>
/// Mirrors the special case in <c>findReferenceNodes</c>. Depends on the <c>Name</c> of these nodes matching
/// <c>LiteralPrfL</c> and <c>LiteralCorL</c>, which is not verified yet.
/// </remarks>
let private isProofOrCorollary (node: FplGenericNode) : bool =
    node.Name = LiteralPrfL || node.Name = LiteralCorL

/// <summary>
/// Returns true if the declaration carries a user-defined symbolic notation (infix, prefix, postfix or
/// plain symbol), as opposed to being referred to only by its PascalCase identifier.
/// </summary>
/// <param name="declaration">Declaration to test.</param>
/// <returns><c>true</c> if <paramref name="declaration"/> declares a fixity symbol; otherwise <c>false</c>.</returns>
let private hasUserDefinedSymbol (declaration: FplGenericNode) : bool =
    match declaration.ExpressionType with
    | FixType.Infix _
    | FixType.Prefix _
    | FixType.Postfix _
    | FixType.Symbol _ -> true
    | _ -> false

/// <summary>
/// Distinguishes which occurrence kind the cursor landed on, for declarations that carry a
/// user-defined symbolic notation in addition to their PascalCase identifier.
/// </summary>
/// <remarks>
/// <c>Identifier</c> is also used for every declaration that has no symbolic notation at all, which
/// covers the vast majority of renames (variables, arguments, proofs, plain predicates, etc.).
/// <c>Symbol</c> is only produced when the cursor itself sits on the declared infix/prefix/postfix/plain
/// symbol token, either at its declaration site or at one of its usages.
/// </remarks>
type private RenameTarget =
    | Identifier of declaration: FplGenericNode
    | Symbol of declaration: FplGenericNode

/// <summary>
/// Returns the declaration that a rename target refers to, regardless of its occurrence kind.
/// </summary>
let private declarationOfTarget (target: RenameTarget) : FplGenericNode =
    match target with
    | Identifier declaration -> declaration
    | Symbol declaration -> declaration

/// <summary>
/// Returns true if the cursor position lies inside the declaration's declared symbol token span,
/// as captured by the parser (e.g. the <c>"⇒"</c> in <c>infix "⇒" 0</c>).
/// </summary>
/// <param name="declaration">Declaration whose symbol declaration site is tested.</param>
/// <param name="line">1-based cursor line.</param>
/// <param name="column">1-based cursor column.</param>
/// <returns><c>true</c> if the declaration has a symbolic notation and the cursor lies inside its token span.</returns>
let private isCursorOnDeclaredSymbol (declaration: FplGenericNode) (line: int64) (column: int64) : bool =
    match declaration.ExpressionType.SymbolPositions with
    | Some(startPos, endPos) ->
        (startPos.Line, startPos.Column) <= (line, column) && (line, column) <= (endPos.Line, endPos.Column)
    | None -> false

/// <summary>
/// Returns true if the occurrence node's own identifier text is the declaration's user-defined
/// symbol, as opposed to its PascalCase identifier. A declaration with a user-defined symbol can
/// still be used through its PascalCase identifier (for example <c>Inf(x, y)</c> as well as
/// <c>x ⇒ y</c>), so this must be decided per occurrence, not per declaration.
/// </summary>
/// <param name="declaration">The declaration that defines the symbol.</param>
/// <param name="node">Candidate occurrence node, distinct from the declaration itself.</param>
/// <returns><c>true</c> if <paramref name="node"/>'s own <c>FplId</c> is the declared symbol text.</returns>
let private isSymbolOccurrence (declaration: FplGenericNode) (node: FplGenericNode) : bool =
    hasUserDefinedSymbol declaration
    && node.FplId = declaration.ExpressionType.GetUserDefinedLiteral declaration.FplId
    && node.FplId <> declaration.FplId

/// <summary>
/// Resolves the declaration that a cursor node refers to, together with the occurrence kind the cursor
/// landed on (its PascalCase identifier or its user-defined symbolic notation).
/// </summary>
/// <param name="cursorNode">Innermost symbol-table node containing the cursor.</param>
/// <param name="cursorLine">1-based cursor line, used to disambiguate a click on the declaration's own
/// symbol token from a click on its PascalCase identifier, because both share the same node.</param>
/// <param name="cursorColumn">1-based cursor column, see <paramref name="cursorLine"/>.</param>
/// <returns>
/// <c>Result.Ok</c> with the rename target, or <c>Result.Error</c> with a message for the client.
/// </returns>
/// <remarks>
/// Variables, proofs and corollaries are their own declarations. Justification items by reference or by
/// proof argument are also their own declarations here: <c>resolveDeclaration</c> dereferences them through
/// <c>RefersTo</c> for go-to-definition and find-references, but the rename validation and grammar rules
/// for these two kinds (see <c>validateNewName</c>'s <c>PrimJIByProofArgument</c> and <c>PrimJIByRefArgument</c>
/// branches) apply to the justification item's own identifier, not to the argument it points to.
/// Every other node uses <c>resolveDeclaration</c> on its cursor target. An unresolved reference, an
/// intrinsic (built-in) symbol and a node without an identifier are rejected.
/// A declaration's symbolic notation (infix/prefix/postfix/plain symbol) is not a separate node: the parser
/// mutates the declaration's own <c>ExpressionType</c> in place (see <c>evalExtendSymbols</c>), so a cursor on
/// the declaration site resolves to the exact same node object whether it was placed on the PascalCase
/// identifier or on the quoted symbol. The occurrence kind for that case is therefore decided by comparing
/// the cursor's own position against <c>ExpressionType.SymbolPositions</c>, the exact span the parser captured
/// for the quoted symbol token. For every other node (a usage, which is a distinct reference node whose own
/// <c>FplId</c> already is either the identifier or the symbol text), the occurrence kind follows directly
/// from whether the declaration has a symbolic notation at all.
/// </remarks>
let private declarationOf (cursorNode: FplGenericNode) (cursorLine: int64) (cursorColumn: int64) : Result<RenameTarget, string> =
    let target = cursorTargetNode cursorNode
    let declaration =
        match target with
        | :? FplGenericVariable -> Some target
        | _ when isProofOrCorollary target -> Some target
        | :? FplJustificationItemByRefArgument
        | :? FplJustificationItemByProofArgument -> Some target
        | :? FplExtensionObj -> Some target
        | _ -> resolveDeclaration target
    match declaration with
    | None -> Result.Error "The identifier under the cursor does not resolve to a declaration."
    | Some node when node.FplId = "" -> Result.Error "The node under the cursor has no identifier."
    | Some declaration ->
        if not (hasUserDefinedSymbol declaration) then
            Result.Ok(Identifier declaration)
        elif obj.ReferenceEquals(cursorNode, declaration) then
            // the declaration site: the identifier and the symbol share this single node, so the
            // cursor's own position against the parser-captured symbol span is the only way to tell
            // which text was clicked
            if isCursorOnDeclaredSymbol declaration cursorLine cursorColumn then
                Result.Ok(Symbol declaration)
            else
                Result.Ok(Identifier declaration)
        else
            // a usage: decide the occurrence kind from the node's own text, because a declaration
            // with a user-defined symbol can still be used through its PascalCase identifier
            // (e.g. Inf(x, y)) as well as through its symbol (e.g. x ⇒ y)
            if isSymbolOccurrence declaration cursorNode then
                Result.Ok(Symbol declaration)
            else
                Result.Ok(Identifier declaration)

/// <summary>
/// Returns true if the text matches the a whole pattern.
/// </summary>
/// <param name="pattern">Unanchored pattern.</param>
/// <param name="name">Text to test.</param>
/// <returns><c>true</c> if the whole text matches the pattern; otherwise <c>false</c>.</returns>
/// <remarks>
/// The pattern is anchored in ^ ... $ to be matched as a whole pattern. Empty strings are matched by any pattern.
/// </remarks>
let private matchesGrammar (pattern: string) (name: string) : bool =
    name <> "" && Regex.IsMatch(name, $"^{pattern}$", RegexOptions.CultureInvariant)

/// <summary>
/// Checks for the rename service if <paramref name="symbol"/> matches <paramref name="validChars"/> depending on <paramref name="singleChar"/> flag, matching the grammar so that only syntactically correct symbolic renames are possible.
/// </param>
/// <param name="validChars">The set of characters the fixity kind allows (e.g. <c>LiteralValidInfixSymbols</c>).</param>
/// <param name="symbol">Proposed new symbol.</param>
/// <returns>
/// If <paramref name="singleChar"/> is true, returns true if <paramref name="symbol"/> is a single character and is contained in <paramref name="validChars"/>.
/// If <paramref name="singleChar"/> is false, returns true if every character of <paramref name="symbol"/> belongs to <paramref name="validChars"/>.
/// </returns>
let private matchesSymbolAlphabet (validChars: string) (symbol: string) (singleChar: bool) =
    if singleChar then
        symbol <> "" && (validChars.Contains symbol)
    else
        symbol <> "" && symbol |> Seq.forall validChars.Contains

/// <summary>
/// Validates a proposed new symbol for a declaration with a user-defined symbolic notation.
/// </summary>
/// <param name="declaration">The declaration whose symbol will be renamed.</param>
/// <param name="newSymbol">The proposed new symbol.</param>
/// <returns><c>Result.Ok ()</c> if the symbol is valid; otherwise <c>Result.Error</c> with the reason.</returns>
/// <remarks>
/// Checks the character set for the declared fixity kind (infix/prefix/postfix/plain symbol), then rejects
/// collisions with any other declaration using the same symbol (and, for infix, the same precedence), mirroring
/// <c>checkSIG01Diagnostics</c>/<c>checkSIG02Diagnostics</c>. Renaming a symbol to its current value is allowed.
/// </remarks>
let private validateNewSymbol (declaration: FplGenericNode) (newSymbol: string) (nodes: seq<FplGenericNode>) =
    let prefix = $"`{newSymbol}` is not a valid {declaration.ExpressionType.Type} for {declaration.Name} `{declaration.FplId}`; "
    let currentSymbol = declaration.ExpressionType.GetUserDefinedLiteral declaration.FplId
    let reasonAlphabet validCharsDescr singleChar =
        if singleChar then
            $"must use exactly one character from the alphabet `{validCharsDescr}`."
        else
            $"must use characters from alphabet `{validCharsDescr}`."
    let reasonCollision (collision: FplGenericNode) =
        $"the same symbol already exists for {qualifiedNameSimple collision}{collision.StartPos}."

    // every other declaration whose own symbol would collide with newSymbol, for the same fixity kind
    // (and, for infix, the same precedence)
    let collidesWith () =
        nodes
        |> Seq.filter (fun node -> not (obj.ReferenceEquals(node, declaration)))
        |> Seq.tryFind (fun node ->
            match declaration.ExpressionType, node.ExpressionType with
            | FixType.Infix(_, precedence, _), FixType.Infix(symbol, otherPrecedence, _) ->
                symbol = newSymbol && precedence = otherPrecedence
            | FixType.Prefix _, FixType.Prefix(symbol, _)
            | FixType.Postfix _, FixType.Postfix(symbol, _)
            | FixType.Symbol _, FixType.Symbol(symbol, _) -> symbol = newSymbol
            | _ -> false)

    if newSymbol = currentSymbol then
        Result.Ok()
    else
        match declaration.ExpressionType with
        | FixType.Infix _ when not (matchesSymbolAlphabet LiteralValidInfixSymbols newSymbol false) ->
            Result.Error $"{prefix}{reasonAlphabet LiteralValidInfixSymbols false}"
        | FixType.Prefix _ when not (matchesSymbolAlphabet LiteralValidPrefixSymbols newSymbol true) ->
            Result.Error $"{prefix}{reasonAlphabet LiteralValidPrefixSymbols true}"
        | FixType.Postfix _ when not (matchesSymbolAlphabet LiteralValidPostfixSymbols newSymbol true) ->
            Result.Error $"{prefix}{reasonAlphabet LiteralValidPostfixSymbols true}"
        | FixType.Symbol _ when not (matchesSymbolAlphabet LiteralValidObjectSymbols newSymbol false) ->
            Result.Error $"{prefix}{reasonAlphabet LiteralValidObjectSymbols false}"
        | _ ->
            match collidesWith () with
            | Some collision -> Result.Error $"{prefix}{reasonCollision collision}"
            | None -> Result.Ok()

/// <summary>
/// Validates a proposed new name for the declaration.
/// </summary>
/// <param name="declaration">The declaration that will be renamed.</param>
/// <param name="newName">The proposed new name.</param>
/// <returns><c>Result.Ok ()</c> if the name is valid; otherwise <c>Result.Error</c> with the reason.</returns>
/// <remarks>
/// Checks the identifier form, then the keyword set, then the scope of the declaration. The scope check ignores
/// the declaration itself, so renaming a node to its current name is allowed.
/// </remarks>
let private validateNewName (declaration: FplGenericNode) (newName: string) (nodes:seq<FplGenericNode>)=
    let prefix = $"`{newName}` is not a valid identifier for {declaration.Name} `{declaration.FplId}`; "
    let reasonScope (collision:FplGenericNode) = $"name already exists for {qualifiedNameSimple collision}{collision.StartPos}."
    let reasonKeyword name = $"`{name}` is a keyword."
    let reasonPattern pattern patternDescr = $"must match pattern `{pattern}` ({patternDescr})."
    let reasonExtension (ext:FplGenericNode) =
        match ext.RefersTo with 
        | Some ext ->
            $"cannot rename `@{declaration.FplId}` because it is a symbolic expression of {qualifiedNameSimple ext}{ext.StartPos}"
        | _ ->
            $"cannot rename `@{declaration.FplId}` because it is a symbolic expression of some undefined extension"

    let collidesForScopeOfUltimateNode (name:string) =
        match declaration.UltimateBlockNode with
        | Some ultimate -> ultimate.Scope |> Seq.map (fun kvp -> kvp.Value) |> Seq.tryFind (fun kvp -> kvp.FplId = name) 
        | None -> None

    let collidesForMainBlock (name:string) =
        nodes
        |> Seq.tryFind (fun fv -> fv.FplId = name)
    let collidesForScopeOfNextNode (name:string) =
        match declaration.NextBlockNode with
        | Some next -> next.Scope |> Seq.map (fun kvp -> kvp.Value) |> Seq.tryFind (fun kvp -> kvp.FplId = name) 
        | None -> None

    match declaration with
    | _ when declaration.Name = PrimExtensionObj ->
        Result.Error (reasonExtension declaration)
    | _ when declaration.FplId = newName ->
        Result.Ok()
    | _ when keyWordSet.Contains newName ->
        Result.Error $"{prefix}{reasonKeyword newName}"
    | _ ->
        match declaration.Name with
        | PrimJIByProofArgument ->
            if not (matchesGrammar PrimFplArgumentInAnotherProof newName) then
                let reason = reasonPattern PrimFplArgumentInAnotherProof "an argument identifier in another proof"
                Result.Error $"{prefix}{reason}"
            else                 
                let candidates, proofName, argId = findCandidatesForArgumentInAnotherProofIdentifier newName
                if candidates.Length = 0 then
                    let reason = $"no proof with identifier `{proofName}` exists"
                    Result.Error $"{prefix}{reason}"
                else
                    let candidate = candidates.Head
                    match candidate.Scope.TryGetValue argId with
                    | true, argInAnotherProof ->
                        Result.Error $"{prefix}{reasonScope argInAnotherProof}"
                    | _,_ ->                           
                        Result.Ok()
        | PrimArgL 
        | PrimJIByRefArgument ->
            match collidesForScopeOfNextNode newName with
            | Some collision ->
                Result.Error $"{prefix}{reasonScope collision}"
            | None when matchesGrammar PrimFplArgumentId newName -> Result.Ok()
            | _ ->
                let reason = reasonPattern PrimFplArgumentId "an argument identifier"
                Result.Error $"{prefix}{reason}"
        | PrimJIByCor
        | LiteralPrfL 
        | LiteralCorL ->
            match collidesForScopeOfUltimateNode newName with
            | Some collision ->
                Result.Error $"{prefix}{reasonScope collision}"
            | None when matchesGrammar PrimFplPascalCaseQualified newName -> Result.Ok()
            | _ ->
                let reason = reasonPattern PrimFplPascalCaseQualified "a pascal-case identifier followed by a one or more $number sequences"
                Result.Error $"{prefix}{reason}"
        | _ when declaration.Name = PrimVariableL || declaration.Name = PrimVariableArrayL || declaration.RefersTo.IsSome && (declaration.RefersTo.Value.Name = PrimVariableL || declaration.RefersTo.Value.Name = PrimVariableArrayL) ->
            match collidesForScopeOfUltimateNode newName with
            | Some collision ->
                Result.Error $"{prefix}{reasonScope collision}"
            | None when matchesGrammar PrimFplLowerCase newName -> Result.Ok()
            | _ when not (matchesGrammar PrimFplLowerCase newName)->
                let reason = reasonPattern PrimFplLowerCase "a lower-case identifier"
                Result.Error $"{prefix}{reason}"
            | _ ->
                Result.Ok()
        | _ when not (matchesGrammar PrimFplPascalCase newName) ->
            let reason = reasonPattern PrimFplPascalCase "a pascal-case identifier"
            Result.Error $"{prefix}{reason}"
        | PrimMandatoryPredicateL
        | PrimMandatoryFunctionalTermL ->
            match collidesForScopeOfUltimateNode newName with
            | Some collision ->
                Result.Error $"{prefix}{reasonScope collision}"
            | None ->
                Result.Ok()
        | _ ->
            match collidesForMainBlock newName with
            | Some collision ->
                Result.Error $"{prefix}{reasonScope collision}"
            | None ->
                Result.Ok()

/// <summary>
/// Validates a proposed new name against the occurrence kind of the rename target: the PascalCase identifier
/// grammar and scope rules for <c>Identifier</c>, or the symbol alphabet and collision rules for <c>Symbol</c>.
/// </summary>
/// <param name="target">The rename target, carrying the declaration and the occurrence kind.</param>
/// <param name="newName">The proposed new name or symbol.</param>
/// <param name="nodes">All flattened symbol-table nodes of the current evaluation, across all files.</param>
/// <returns><c>Result.Ok ()</c> if the new name/symbol is valid; otherwise <c>Result.Error</c> with the reason.</returns>
let private validateRenameTarget (target: RenameTarget) (newName: string) (nodes: seq<FplGenericNode>) =
    match target with
    | Identifier declaration -> validateNewName declaration newName nodes
    | Symbol declaration -> validateNewSymbol declaration newName nodes

/// <summary>
/// Returns true if the character can be part of an FPL identifier.
/// </summary>
/// <param name="c">Character to test.</param>
/// <returns><c>true</c> for letters, digits, underscore and dollar sign; otherwise <c>false</c>.</returns>
let private isIdentifierChar (c: char) : bool =
    Char.IsLetterOrDigit c || c = '_' || c = '$'

/// <summary>
/// Finds the first occurrence of <paramref name="name"/> in <paramref name="span"/> that is not part of a longer identifier.
/// </summary>
/// <param name="span">Source text to search.</param>
/// <param name="name">Identifier to find.</param>
/// <returns>The 0-based offset inside <paramref name="span"/>, or <c>None</c>.</returns>
/// <remarks>
/// Checks the characters before and after each match, so <c>x</c> does not match inside <c>max</c>, and
/// <c>Le$1</c> does not match inside <c>Le$1$2</c>. This avoids a regular expression.
/// </remarks>
let private findWholeWord (span: string) (name: string) : int option =
    let rec search (from: int) : int option =
        if from > span.Length - name.Length then
            None
        else
            match span.IndexOf(name, from, StringComparison.Ordinal) with
            | -1 -> None
            | index ->
                let startsWord = (index = 0) || not (isIdentifierChar span[index - 1])
                let endIndex = index + name.Length
                let endsWord = (endIndex >= span.Length) || not (isIdentifierChar span[endIndex])
                if startsWord && endsWord then Some index else search (index + 1)
    if name = "" then None else search 0

/// <summary>
/// Converts a 0-based offset in a text into an LSP position.
/// </summary>
/// <param name="text">Full source text.</param>
/// <param name="index">0-based character offset.</param>
/// <returns>The LSP position with a 0-based line and character.</returns>
/// <remarks>
/// Lines are separated by <c>\n</c>. A preceding <c>\r</c> stays on the previous line, so CRLF files work.
/// </remarks>
let private toPosition (text: string) (index: int) : Position =
    let before = text.Substring(0, index)
    let line = before |> Seq.filter (fun c -> c = '\n') |> Seq.length
    let lastNewline = before.LastIndexOf '\n'
    Position(Line = line, Character = index - (lastNewline + 1))

/// <summary>
/// Converts a parser-captured <c>Positions</c> pair into an LSP <c>Range</c>.
/// </summary>

/// <param name="startPos">1-based start position captured by the parser.</param>
/// <param name="endPos">1-based end position captured by the parser.</param>
/// <returns>The equivalent 0-based LSP range.</returns>
let private rangeOfPositions (startPos: FParsec.Position, endPos: FParsec.Position) : Range =
    Range(
        Start = Position(Line = int startPos.Line - 1, Character = int startPos.Column - 1),
        End = Position(Line = int endPos.Line - 1, Character = int endPos.Column - 1))

/// <summary>
/// Returns the range of a node that is itself a symbolic-notation occurrence (a usage of an
/// infix/prefix/postfix/plain symbol), using the node's own parser-captured span.
/// </summary>
/// <param name="node">Candidate occurrence node.</param>
/// <returns>
/// <c>Some</c> range if <paramref name="node"/>'s own <c>FplId</c> is the symbol carried by its
/// <c>ExpressionType</c>; otherwise <c>None</c> (for example, a declaration node, whose <c>FplId</c>
/// is its PascalCase identifier rather than its symbol).
/// </returns>
/// <remarks>
/// Symbol tokens such as <c>-</c> in <c>-x</c> or <c>'</c> in <c>x'</c> are written directly adjacent
/// to their operand, with no separating whitespace or punctuation. The generic word-boundary search
/// used by <c>identifierRange</c> for ordinary identifiers therefore cannot locate them reliably.
/// Symbol-usage nodes do not need that search at all: <c>StartPos</c>/<c>EndPos</c> are set directly
/// from the parser's own position for the symbol token by <c>evalLeafTokens</c>, and are therefore
/// exact and unique per occurrence. <c>ExpressionType.SymbolPositions</c> is deliberately not used here:
/// for infix usages, <c>checkSIG01Diagnostics</c> copies the declaration's whole <c>ExpressionType</c>
/// (including its <c>Positions</c>) onto every resolved usage node, so all usages of the same infix
/// symbol would otherwise collapse onto the declaration's single span.
/// </remarks>
let private symbolOccurrenceRange (node: FplGenericNode) : Range option =
    match node.ExpressionType.SymbolPositions with
    | Some _ when node.FplId = node.ExpressionType.GetUserDefinedLiteral node.FplId ->
        Some(rangeOfPositions (node.StartPos, node.EndPos))
    | _ -> None

/// <summary>
/// Returns the exact LSP range of the node's identifier in the source text.
/// </summary>
/// <param name="node">Symbol-table node whose <c>FplId</c> is located.</param>
/// <param name="text">Full source text of the file that contains the node.</param>
/// <returns>The range of the identifier, or <c>None</c> if it is not found inside the node's span.</returns>
/// <remarks>
/// <c>StartPos.Index</c> and <c>EndPos.Index</c> are 0-based character offsets into the file text. The identifier is
/// searched as a whole word inside this span. Some nodes start before the identifier, for example <c>base.</c> or
/// <c>.</c> in dotted usages, and the search skips that prefix.
/// A symbolic-notation usage (see <c>symbolOccurrenceRange</c>) is resolved directly from its own parser-captured
/// position instead, because its text is not bounded by word-boundary characters the way an identifier is.
/// </remarks>
let private identifierRange (node: FplGenericNode) (text: string) : Range option =
    match symbolOccurrenceRange node with
    | Some range -> Some range
    | None ->
        let name = node.FplId
        let spanStart = int node.StartPos.Index
        let spanEnd = min text.Length (int node.EndPos.Index)
        if name = "" || spanStart < 0 || spanStart >= spanEnd then
            None
        else
            match findWholeWord (text.Substring(spanStart, spanEnd - spanStart)) name with
            | None -> None
            | Some offset ->
                let startIndex = spanStart + offset
                Some(Range(Start = toPosition text startIndex, End = toPosition text (startIndex + name.Length)))


/// <summary>
/// Returns the exact LSP range of a declaration's declared symbol token in the source text, using the
/// character offsets captured by the parser at declaration time (e.g. the <c>"⇒"</c> in <c>infix "⇒" 0</c>).
/// </summary>
/// <param name="declaration">Declaration whose symbol declaration site is located.</param>
/// <param name="text">Full source text of the file that contains the declaration.</param>
/// <returns>The range of the declared symbol, or <c>None</c> if the declaration has no symbolic notation.</returns>
/// <remarks>
/// Uses <c>Positions</c>' <c>Index</c> offsets rather than <c>Line</c>/<c>Column</c>: the parser's
/// <c>positions</c> combinator (see <c>Fpl1Parser.Basic</c>) already shifts the captured column back by one
/// to make diagnostics point at the start rather than the end of a token. Converting that same, already
/// shifted <c>Line</c>/<c>Column</c> through <c>rangeOfPositions</c> applied a second, unwanted shift, which
/// only became visible for multi-character symbols (it swallowed the opening quote and dropped the last
/// character of the symbol). <c>Index</c> is a plain character offset into the file and is never touched
/// by that column correction, so it is immune to the double-shift.
/// </remarks>
let private declaredSymbolRange (declaration: FplGenericNode) (text: string) : Range option =
    match declaration.ExpressionType.SymbolPositions with
    | None -> None
    | Some(startPos, endPos) ->
        let spanStart = int startPos.Index
        let spanEnd = int endPos.Index
        if spanStart < 0 || spanEnd > text.Length || spanStart > spanEnd then
            None
        else
            Some(Range(Start = toPosition text spanStart, End = toPosition text spanEnd))

    /// <summary>
/// Returns the range of an occurrence of a rename target: the symbol token for <c>Symbol</c> occurrences of
/// the declaration itself, the node's own <c>FplId</c> for every other node.
/// </summary>
/// <param name="target">The rename target, used to recognize the declaration's own symbol occurrence.</param>
/// <param name="node">Candidate occurrence node (the declaration itself, or one of its references).</param>
/// <param name="text">Full source text of the file that contains <paramref name="node"/>.</param>
let private occurrenceRange (target: RenameTarget) (node: FplGenericNode) (text: string) : Range option =
    match target with
    | Symbol declaration when obj.ReferenceEquals(node, declaration) -> declaredSymbolRange declaration text
    | _ -> identifierRange node text

/// <summary>
/// Returns the file path and the range of the identifier at the cursor, as shown by <c>textDocument/prepareRename</c>.
/// </summary>
/// <param name="sourceTextOf">Returns the source text that the symbol table was built from for a file path.</param>
/// <param name="cursorNode">Innermost symbol-table node containing the cursor.</param>
/// <returns>
/// <c>Result.Ok</c> with the file path and the identifier range, or <c>Result.Error</c> with a message for the client.
/// </returns>
/// <remarks>
/// The text must be the same text that the positions of the symbol table refer to. The language server passes the
/// editor buffer, not the file on disk, because unsaved edits change the positions.
/// </remarks>
let prepareRenameAt (sourceTextOf: string -> string) (cursorNode: FplGenericNode) (cursorLine: int64) (cursorColumn: int64) : Result<string * Range, string> =
    match declarationOf cursorNode cursorLine cursorColumn with
    | Result.Error message -> Result.Error message
    | Result.Ok target ->
        match target with
        | Symbol declaration when obj.ReferenceEquals(cursorNode, declaration) ->
            // the declaration site: cursorNode.FplId is still the PascalCase identifier, not the symbol,
            // because both share the same node; locate the symbol via its parser-captured position instead
            match declaredSymbolRange declaration (sourceTextOf declaration.FilePath) with
            | Some range -> Result.Ok(declaration.FilePath, range)
            | None -> Result.Error "The identifier range cannot be determined."
        | Symbol _ ->
            // a symbol usage: cursorNode.FplId is the symbol text, located as a whole word like any other occurrence
            match identifierRange cursorNode (sourceTextOf cursorNode.FilePath) with
            | Some range -> Result.Ok(cursorNode.FilePath, range)
            | None -> Result.Error "The identifier range cannot be determined."
        | Identifier _ ->
            let ownRange =
                if cursorNode.FplId = "" then
                    None
                else
                    identifierRange cursorNode (sourceTextOf cursorNode.FilePath)
            match ownRange with
            | Some range -> Result.Ok(cursorNode.FilePath, range)
            | None ->
                let target = cursorTargetNode cursorNode
                match identifierRange target (sourceTextOf target.FilePath) with
                | Some range -> Result.Ok(target.FilePath, range)
                | None -> Result.Error "The identifier range cannot be determined."

/// <summary>
/// Computes the edits that rename the declaration under the cursor and all nodes that refer to it.
/// </summary>
/// <param name="sourceTextOf">Returns the source text that the symbol table was built from for a file path.</param>
/// <param name="cursorNode">Innermost symbol-table node containing the cursor.</param>
/// <param name="cursorLine">1-based cursor line, used to disambiguate a click on the declaration's own
/// symbol token from a click on its PascalCase identifier, because both share the same node.</param>
/// <param name="cursorColumn">1-based cursor column, see <paramref name="cursorLine"/>.</param>
/// <param name="nodes">All flattened symbol-table nodes of the current evaluation, across all files.</param>
/// <param name="newName">The proposed new name.</param>
/// <returns>
/// <c>Result.Ok</c> with one <c>(filePath, range, newText)</c> entry per identifier occurrence, or <c>Result.Error</c>
/// with a message for the client.
/// </returns>
/// <remarks>
/// Each file's text is read once per call. The rename is rejected if any identifier cannot be located, so a partial
/// rename is never returned.
/// </remarks>
let renameEdits (sourceTextOf: string -> string) (cursorNode: FplGenericNode) (cursorLine: int64) (cursorColumn: int64) (nodes: seq<FplGenericNode>) (newName: string)
    : Result<(string * Range * string) list, string> =
    match declarationOf cursorNode cursorLine cursorColumn with
    | Result.Error message -> Result.Error message
    | Result.Ok target ->
        let declaration = declarationOfTarget target
        match validateRenameTarget target newName nodes with
        | Result.Error message -> Result.Error message
        | Result.Ok() ->
            let texts = Dictionary<string, string>()
            let readText (path: string) : string =
                match texts.TryGetValue path with
                | true, text -> text
                | _ ->
                    let text = sourceTextOf path
                    texts[path] <- text
                    text

            let references =
                findReferenceNodes cursorNode nodes
                |> List.filter (fun node -> node.FplId <> "")
                |> List.filter (fun node ->
                    match target with
                    | Identifier _ ->
                        // exclude symbolic-notation occurrences of the same declaration; they are
                        // renamed separately, through the symbol itself
                        obj.ReferenceEquals(node, declaration) || not (isSymbolOccurrence declaration node)
                    | Symbol _ ->
                        // keep only the declaration itself (for its symbol declaration site) and the
                        // symbolic-notation occurrences; identifier usages are a separate occurrence kind
                        obj.ReferenceEquals(node, declaration) || isSymbolOccurrence declaration node)

            let located =
                references
                |> List.map (fun node -> node, occurrenceRange target node (readText node.FilePath))

            match located |> List.tryFind (fun (_, range) -> range.IsNone) with
            | Some(node, _) ->
                Result.Error $"Cannot locate the identifier '{node.FplId}' in '{node.FilePath}'."
            | None ->
                let edits =
                    located
                    |> List.choose (fun (node, range) -> range |> Option.map (fun r -> node.FilePath, r, newName))
                    |> List.distinctBy (fun (path, r, _) ->
                        path, r.Start.Line, r.Start.Character, r.End.Line, r.End.Character)
                Result.Ok edits

/// <summary>
/// Validates a proposed name or symbol for the declaration that the cursor node resolves to, choosing
/// the name rules or the symbol alphabet/collision rules depending on whether the cursor
/// sits on the name or on a user-defined symbolic notation.
/// </summary>
/// <param name="cursorNode">Innermost symbol-table node containing the cursor.</param>
/// <param name="newName">The proposed new name or symbol.</param>
/// <param name="nodes">All flattened symbol-table nodes of the current evaluation, across all files.</param>
/// <returns><c>Result.Ok ()</c> if the new name/symbol is valid; otherwise <c>Result.Error</c> with the reason.</returns>
/// <remarks>
/// This performs the same validation that <c>renameEdits</c> runs before computing edits; it is exposed
/// separately so that validation can be unit-tested without requiring a full rename and its edit computation.
/// </remarks>
let validateRename (cursorNode: FplGenericNode) (cursorLine: int64) (cursorColumn: int64) (newName: string) (nodes: seq<FplGenericNode>) : Result<unit, string> =
    match declarationOf cursorNode cursorLine cursorColumn with
    | Result.Error message -> Result.Error message
    | Result.Ok target -> validateRenameTarget target newName nodes
