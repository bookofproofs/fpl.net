/// <summary>
/// Language server handlers for the textDocument/prepareRename and textDocument/rename requests of FPL files.
/// </summary>
/// <remarks>
/// The handlers only translate LSP requests into calls of <c>Fpl3LanguageServer.ServiceRename.RenameCore</c>.
/// Rejected requests are shown to the user as warnings, not as exceptions, so the client does not report an internal error.
/// </remarks>
module Fpl3LanguageServer.ServiceRename.RenameHandler

open System.IO
open System.Threading
open System.Threading.Tasks
open System.Collections.Generic
open OmniSharp.Extensions.LanguageServer.Protocol
open OmniSharp.Extensions.LanguageServer.Protocol.Client.Capabilities
open OmniSharp.Extensions.LanguageServer.Protocol.Document
open OmniSharp.Extensions.LanguageServer.Protocol.Models
open OmniSharp.Extensions.LanguageServer.Protocol.Server
open OmniSharp.Extensions.LanguageServer.Protocol.Window
open Microsoft.Extensions.DependencyInjection
open OmniSharp.Extensions.JsonRpc
open Fpl0Base.Errors.Diagnostics
open Fpl2Interpreter.SymbolTable.Storage.Heap
open Fpl3LanguageServer.Buffers.Logging
open Fpl3LanguageServer.Buffers.BuffMgr
open Fpl3LanguageServer.ServiceRename.RenameCore

/// <summary>
/// Normalizes a file path so that editor paths and symbol-table paths can be compared.
/// </summary>
/// <param name="path">File path to normalize.</param>
/// <returns>The full path with forward slashes and no trailing separator.</returns>
let private normalizePath (path: string) =
    Path.GetFullPath(path).Replace('\\', '/').TrimEnd('/')

/// <summary>
/// Converts the edits of <c>renameEdits</c> into an unversioned LSP workspace edit, with one entry per file.
/// </summary>
/// <param name="edits">Tuples of file path, range and new text.</param>
/// <returns>The workspace edit for the client.</returns>
let private toWorkspaceEdit (edits: (string * Range * string) list) : WorkspaceEdit =
    let changes = Dictionary<DocumentUri, IEnumerable<TextEdit>>()
    edits
    |> List.groupBy (fun (path, _, _) -> path)
    |> List.iter (fun (path, fileEdits) ->
        let textEdits =
            fileEdits
            |> List.map (fun (_, range, newText) -> TextEdit(Range = range, NewText = newText))
        changes[DocumentUri.FromFileSystemPath path] <- textEdits)
    WorkspaceEdit(Changes = changes)

/// <summary>
/// Returns the source text of a file from the editor buffer, falling back to the file on disk if the file is not open.
/// </summary>
/// <param name="bufferManager">The buffer manager that holds the text of open documents.</param>
/// <param name="path">File path of the document.</param>
/// <returns>The current text of the document as the symbol table sees it.</returns>
/// <remarks>
/// The buffer contains unsaved edits, which the interpreter parses. Using the same text keeps the symbol-table
/// positions and the identifier ranges consistent.
/// </remarks>
let private sourceTextOf (bufferManager: BufferManager) (path: string) : string =
    let castUri = (DocumentUri.FromFileSystemPath path).ToUri()
    let buffer = bufferManager.GetBuffer(PathEquivalentUri(castUri.AbsoluteUri))
    if isNull (box buffer) then File.ReadAllText path else buffer.ToString()

/// <summary>
/// Shows a rejection reason to the user as a warning notification, without raising an exception.
/// </summary>
/// <param name="languageServer">The language server whose window shows the message.</param>
/// <param name="message">The reason the request was rejected.</param>
/// <remarks>
/// Raising an exception makes the client report "Internal Error". A rejected rename is a normal outcome,
/// so the reason is shown as a notification and the request returns an empty result.
/// </remarks>
let private notifyRejection (languageServer: ILanguageServer) (message: string) : unit =
    languageServer.Window.ShowWarning(message)

/// <summary>
/// Language server handler for the textDocument/prepareRename and textDocument/rename requests of FPL files.
/// </summary>
/// <param name="languageServer">The language server instance used for logging and notifications.</param>
/// <remarks>
/// A single type implements both request interfaces, so the server builds one rename registration with prepare support.
/// The shared <c>ICapability&lt;RenameCapability&gt;</c> interface is implemented once, in its own block, because both
/// request interfaces inherit it. Each <c>Handle</c> member has an explicit return type, so the compiler checks every
/// branch against the interface type.
/// </remarks>
type RenameHandler(languageServer: ILanguageServer) =
    let logName = "RenameHandler: "

    let bufferManager = languageServer.Services.GetService<BufferManager>()

    /// <summary>
    /// Document selector that limits the registration to FPL source files.
    /// </summary>
    let documentSelector = DocumentSelector(DocumentFilter(Pattern = "**/*.fpl"))

    /// <summary>
    /// The client capability for rename, stored by <c>SetCapability</c>. The handler does not read it.
    /// </summary>
    let mutable capability = RenameCapability()

    interface ICapability<RenameCapability> with

        /// <summary>
        /// Stores the rename capability that the client reported during initialization.
        /// </summary>
        /// <param name="cap">The client's <c>RenameCapability</c>.</param>
        member _.SetCapability(cap: RenameCapability) =
            logMsg languageServer "client capability received" $"{logName}SetCapability"
            capability <- cap

    interface IPrepareRenameHandler with

        /// <summary>
        /// Returns the registration options for prepareRename requests.
        /// </summary>
        /// <returns>A <c>RenameRegistrationOptions</c> with the FPL document selector and prepare support enabled.</returns>
        member _.GetRegistrationOptions() =
            logMsg languageServer "registration options requested" $"{logName}PrepareRename GetRegistrationOptions"
            RenameRegistrationOptions(DocumentSelector = documentSelector, PrepareProvider = true)

        /// <summary>
        /// Returns the range of the identifier under the cursor. Rejected requests fail the request with the
        /// rejection reason, which the client shows as the rename error message.
        /// </summary>
        /// <param name="request">The request with the document URI and the 0-based cursor position.</param>
        /// <param name="cancellationToken">Cancellation token of the request.</param>
        /// <returns>A task that yields the range of the identifier to rename.</returns>
        /// <remarks>
        /// <c>prepareRename</c> has no "empty but valid" response: its contract requires a non-null range or an
        /// error. Returning <c>null</c> is rejected by the server's request pipeline with an
        /// <c>ArgumentNullException</c>, and raising a plain <c>System.Exception</c> (e.g. via <c>failwith</c>)
        /// is reported by the client as "Internal Error". <c>RpcErrorException</c> is the library's own error
        /// type for request-level rejections: the pipeline turns it into a normal JSON-RPC error response, which
        /// the client shows as the rename rejection message instead of a crash.
        /// </remarks>
        member _.Handle(request: PrepareRenameParams, cancellationToken: CancellationToken) : Task<RangeOrPlaceholderRange> =
            task {
                logMsg languageServer "Task<RangeOrPlaceholderRange>" $"{logName}PrepareRename Handle"

                while heap.IsEvaluating do
                    do! Task.Delay(10, cancellationToken)

                let cursorPath = normalizePath (request.TextDocument.Uri.GetFileSystemPath())
                let line = int64 request.Position.Line + 1L
                let column = int64 request.Position.Character + 1L
                logMsg languageServer $"{cursorPath} {line}:{column}" $"{logName}prepareRename request"

                match heap.SymbolTable.CursorNode cursorPath line column with
                | None ->
                    logMsg languageServer "no symbol-table node at the cursor" $"{logName}prepareRename"
                    return raise (RpcErrorException(0, null, "No identifier at the cursor position."))
                | Some cursorNode ->
                    logMsg languageServer $"{cursorNode.Name} '{cursorNode.FplId}'" $"{logName}prepareRename cursor node"
                    match prepareRenameAt (sourceTextOf bufferManager) cursorNode line column with
                    | Result.Error message ->
                        logMsg languageServer message $"{logName}prepareRename rejected"
                        return raise (RpcErrorException(0, null, message))
                    | Result.Ok(path, range) ->
                        if normalizePath path <> cursorPath then
                            logMsg languageServer $"declared in {path}" $"{logName}prepareRename rejected"
                            return raise (RpcErrorException(0, null, "The identifier is declared in another file. Rename it there."))
                        else
                            logMsg languageServer $"range {range.Start.Line}:{range.Start.Character}-{range.End.Line}:{range.End.Character}" $"{logName}prepareRename accepted"
                            return RangeOrPlaceholderRange(range)
            }

    interface IRenameHandler with

        /// <summary>
        /// Returns the registration options for rename requests.
        /// </summary>
        /// <returns>A <c>RenameRegistrationOptions</c> with the FPL document selector and prepare support enabled.</returns>
        member _.GetRegistrationOptions() =
            logMsg languageServer "registration options requested" $"{logName}Rename GetRegistrationOptions"
            RenameRegistrationOptions(DocumentSelector = documentSelector, PrepareProvider = true)

        /// <summary>
        /// Validates the new name and returns the edits that rename the declaration and all its references.
        /// Rejected requests show a warning and return an empty workspace edit.
        /// </summary>
        /// <param name="request">The request with the document URI, the cursor position and the new name.</param>
        /// <param name="cancellationToken">Cancellation token of the request.</param>
        /// <returns>A task that yields the workspace edit, which is empty if the request was rejected.</returns>
        member _.Handle(request: RenameParams, cancellationToken: CancellationToken) : Task<WorkspaceEdit> =
            task {
                logMsg languageServer "Task<WorkspaceEdit>" $"{logName}Rename Handle"

                while heap.IsEvaluating do
                    do! Task.Delay(10, cancellationToken)

                let cursorPath = normalizePath (request.TextDocument.Uri.GetFileSystemPath())
                let line = int64 request.Position.Line + 1L
                let column = int64 request.Position.Character + 1L
                logMsg languageServer $"{cursorPath} {line}:{column} new name '{request.NewName}'" $"{logName}rename request"

                match heap.SymbolTable.CursorNode cursorPath line column with
                | None ->
                    logMsg languageServer "no symbol-table node at the cursor" $"{logName}rename"
                    notifyRejection languageServer "No identifier at the cursor position."
                    return WorkspaceEdit()
                | Some cursorNode ->
                    logMsg languageServer $"{cursorNode.Name} '{cursorNode.FplId}'" $"{logName}rename cursor node"
                    match renameEdits (sourceTextOf bufferManager) cursorNode line column heap.SymbolTable.Nodes request.NewName with
                    | Result.Error message ->
                        logMsg languageServer message $"{logName}rename rejected"
                        notifyRejection languageServer message
                        return WorkspaceEdit()
                    | Result.Ok edits ->
                        let fileCount = edits |> List.map (fun (p, _, _) -> p) |> List.distinct |> List.length
                        logMsg languageServer $"{edits.Length} edit(s) in {fileCount} file(s)" $"{logName}rename accepted"
                        return toWorkspaceEdit edits
            }
