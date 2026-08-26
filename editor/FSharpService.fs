module Editor.FSharpService

open Rbt.Renderer
open FSharp.Compiler.Tokenization
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Text
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.EditorServices
open FSharp.Compiler.Symbols
open Wisp.Reactive

// ── Token types ──────────────────────────────────────────

type TokenKind = TKeyword | TString | TComment | TNumber | TOperator | TIdentifier | TPreprocessor | TDefault

type TokenSpan = { StartCol: int; EndCol: int; Kind: TokenKind }

// ── Syntax colors (VS Code dark inspired) ────────────────

module SyntaxColors =
    let keyword      = Color.rgb 86uy 156uy 214uy     // blue
    let string'      = Color.rgb 206uy 145uy 120uy    // warm brown
    let comment      = Color.rgb 106uy 153uy 85uy     // green
    let number       = Color.rgb 181uy 206uy 168uy    // light green
    let operator'    = Color.rgb 180uy 180uy 180uy    // gray
    let identifier   = Color.rgb 156uy 220uy 254uy    // light blue
    let preprocessor = Color.rgb 155uy 155uy 155uy    // gray
    let default'     = Color.rgb 212uy 212uy 212uy    // light text

let colorFor (kind: TokenKind) =
    match kind with
    | TKeyword -> SyntaxColors.keyword
    | TString -> SyntaxColors.string'
    | TComment -> SyntaxColors.comment
    | TNumber -> SyntaxColors.number
    | TOperator -> SyntaxColors.operator'
    | TIdentifier -> SyntaxColors.identifier
    | TPreprocessor -> SyntaxColors.preprocessor
    | TDefault -> SyntaxColors.default'

let private mapColorKind (kind: FSharpTokenColorKind) =
    match kind with
    | FSharpTokenColorKind.Keyword -> TKeyword
    | FSharpTokenColorKind.String -> TString
    | FSharpTokenColorKind.Comment -> TComment
    | FSharpTokenColorKind.Number -> TNumber
    | FSharpTokenColorKind.Operator -> TOperator
    | FSharpTokenColorKind.Identifier
    | FSharpTokenColorKind.UpperIdentifier -> TIdentifier
    | FSharpTokenColorKind.PreprocessorKeyword -> TPreprocessor
    | _ -> TDefault

// ── Line token cache ─────────────────────────────────────

type LineTokenCache = {
    mutable Tokens: TokenSpan[] array
    mutable LexStates: FSharpTokenizerLexState array
    mutable ValidUpTo: int
}

let createTokenCache () = {
    Tokens = Array.empty
    LexStates = Array.empty
    ValidUpTo = 0
}

let private tokenizeLine (tokenizer: FSharpSourceTokenizer) (lineText: string) (state: FSharpTokenizerLexState) =
    let lineTokenizer = tokenizer.CreateLineTokenizer(lineText)
    let spans = ResizeArray<TokenSpan>()
    let mutable lexState = state
    let mutable cont = true
    while cont do
        match lineTokenizer.ScanToken(lexState) with
        | Some tok, newState ->
            spans.Add({ StartCol = tok.LeftColumn; EndCol = tok.RightColumn + 1; Kind = mapColorKind tok.ColorClass })
            lexState <- newState
        | None, newState ->
            lexState <- newState
            cont <- false
    (spans.ToArray(), lexState)

let updateTokenCache (cache: LineTokenCache) (tokenizer: FSharpSourceTokenizer) (getLine: int -> string) (totalLines: int) (invalidFrom: int) =
    if cache.Tokens.Length <> totalLines then
        let newTokens = Array.zeroCreate totalLines
        let newStates = Array.zeroCreate totalLines
        let copyCount = min cache.Tokens.Length totalLines
        if copyCount > 0 then
            System.Array.Copy(cache.Tokens, newTokens, copyCount)
            System.Array.Copy(cache.LexStates, newStates, copyCount)
        cache.Tokens <- newTokens
        cache.LexStates <- newStates
        cache.ValidUpTo <- min cache.ValidUpTo totalLines

    if totalLines = 0 then () else

    let startLine =
        if invalidFrom >= 0 then min invalidFrom cache.ValidUpTo
        else cache.ValidUpTo
    let startLine = max 0 (min startLine (totalLines - 1))
    let mutable state = if startLine > 0 then cache.LexStates.[startLine - 1] else Unchecked.defaultof<FSharpTokenizerLexState>
    let mutable line = startLine
    let mutable changed = true
    while line < totalLines && changed do
        let lineText = getLine line
        let (spans, newState) = tokenizeLine tokenizer lineText state
        cache.Tokens.[line] <- spans
        let oldState = cache.LexStates.[line]
        cache.LexStates.[line] <- newState
        if line > startLine && newState = oldState && line >= cache.ValidUpTo then
            changed <- false
        else
            state <- newState
            line <- line + 1
    cache.ValidUpTo <- max cache.ValidUpTo line

// ── Inlay hints ─────────────────────────────────────────

type InlayHint = { Line: int; Col: int; Text: string }

// ── Background checker ───────────────────────────────────

type CheckerState = {
    Checker: FSharpChecker
    mutable Options: FSharpProjectOptions option
    mutable Version: int
    mutable TimerId: int option
    Diagnostics: Signal<FSharpDiagnostic array>
    mutable Results: FSharpCheckFileResults option
    mutable ParseResults: FSharpParseFileResults option
    mutable InlayHints: InlayHint array
}

let createCheckerState () = {
    Checker = FSharpChecker.Create()
    Options = None
    Version = 0
    TimerId = None
    Diagnostics = signal [||]
    Results = None
    ParseResults = None
    InlayHints = [||]
}

let private computeInlayHints (checkResults: FSharpCheckFileResults) (sourceLines: string array) : InlayHint array =
    try
        let allHints =
            checkResults.GetAllUsesOfAllSymbolsInFile()
            |> Seq.choose (fun su ->
                if not su.IsFromDefinition then None
                else
                match su.Symbol with
                | :? FSharpMemberOrFunctionOrValue as mfv
                    when (mfv.IsValue || mfv.IsFunction)
                      && not mfv.IsMember
                      && not mfv.IsMemberThisValue
                      && not mfv.IsConstructorThisValue
                      && mfv.DisplayName <> "_" ->
                    let line0 = su.Range.EndLine - 1
                    let col = su.Range.EndColumn
                    if line0 >= 0 && line0 < sourceLines.Length then
                        let lineText = sourceLines.[line0]
                        let rest = if col < lineText.Length then lineText.Substring(col).TrimStart() else ""
                        if rest.StartsWith(":") then None
                        else
                            try
                                let typeStr =
                                    mfv.FullType.Format(su.DisplayContext)
                                        .Replace("Microsoft.FSharp.Core.", "")
                                        .Replace("Microsoft.FSharp.Collections.", "")
                                        .Replace("System.Collections.Generic.", "")
                                        .Replace("System.", "")
                                let text =
                                    if typeStr.Length > 60 then ": " + typeStr.Substring(0, 57) + "..."
                                    else ": " + typeStr
                                Some { Line = line0; Col = col; Text = text }
                            with _ -> None
                    else None
                | _ -> None)
            |> Seq.sortBy (fun h -> h.Line, h.Col)
            |> Seq.toArray
        allHints
    with _ -> [||]

let scheduleCheck (state: CheckerState) (fileName: string) (sourceText: string) (version: int) =
    match state.TimerId with
    | Some id -> Editor.Shim.clearTimeout id; state.TimerId <- None
    | None -> ()
    state.Version <- version
    let timerId = Editor.Shim.setTimeout 500 (fun () ->
        state.TimerId <- None
        System.Threading.ThreadPool.QueueUserWorkItem(fun _ ->
            try
                let source = SourceText.ofString sourceText
                // Use .fsx extension for script-like options (includes standard refs)
                let scriptName =
                    if fileName.EndsWith(".fsx") then fileName
                    else System.IO.Path.ChangeExtension(fileName, ".fsx")
                let options =
                    match state.Options with
                    | Some opts -> opts
                    | None ->
                        let (opts, _) =
                            state.Checker.GetProjectOptionsFromScript(scriptName, source)
                            |> Async.RunSynchronously
                        state.Options <- Some opts
                        opts
                let (parseResults, checkAnswer) =
                    state.Checker.ParseAndCheckFileInProject(fileName, version, source, options)
                    |> Async.RunSynchronously
                match checkAnswer with
                | FSharpCheckFileAnswer.Succeeded results ->
                    state.ParseResults <- Some parseResults
                    state.Results <- Some results
                    state.Diagnostics.Value <- results.Diagnostics
                    let lines = sourceText.Split('\n')
                    state.InlayHints <- computeInlayHints results lines
                    Editor.Shim.requestRedraw()
                | FSharpCheckFileAnswer.Aborted -> ()
            with _ -> ()
        ) |> ignore)
    state.TimerId <- Some timerId

// ── Completion ───────────────────────────────────────────

type CompletionItem = { Name: string; Kind: string }

type CompletionState = {
    mutable IsOpen: bool
    mutable Items: CompletionItem array
    mutable Selected: int
    mutable AnchorCol: int
}

let createCompletionState () = {
    IsOpen = false
    Items = [||]
    Selected = 0
    AnchorCol = 0
}

let requestCompletions (checker: CheckerState) (fileName: string) (source: string) (line: int) (col: int) (lineText: string) (comp: CompletionState) =
    match checker.Results, checker.ParseResults with
    | Some checkResults, Some parseResults ->
        System.Threading.ThreadPool.QueueUserWorkItem(fun _ ->
            try
                let partialName = QuickParse.GetPartialLongNameEx(lineText, col - 1)
                let decls = checkResults.GetDeclarationListInfo(Some parseResults, line + 1, lineText, partialName)
                comp.Items <- decls.Items |> Array.map (fun d -> { Name = d.NameInList; Kind = d.Glyph.ToString() })
                comp.Selected <- 0
                comp.IsOpen <- comp.Items.Length > 0
                Editor.Shim.requestRedraw()
            with _ -> ()
        ) |> ignore
    | _ -> ()

// ── Tooltip ──────────────────────────────────────────────

type TooltipState = {
    mutable Visible: bool
    mutable Text: string
    mutable X: float; mutable Y: float
    mutable TimerId: int option
    mutable LastLine: int; mutable LastCol: int
}

let createTooltipState () = {
    Visible = false
    Text = ""
    X = 0.0; Y = 0.0
    TimerId = None
    LastLine = -1; LastCol = -1
}

let private extractTooltipText (tip: ToolTipText) : string =
    let (ToolTipText elements) = tip
    elements
    |> List.choose (fun el ->
        match el with
        | ToolTipElement.Group items ->
            items
            |> List.map (fun item ->
                item.MainDescription |> Array.map (fun t -> t.Text) |> String.concat "")
            |> String.concat "\n"
            |> Some
        | ToolTipElement.CompositionError msg -> Some msg
        | _ -> None)
    |> String.concat "\n"

let requestTooltip (checker: CheckerState) (tooltip: TooltipState) (fileName: string) (source: string) (line: int) (col: int) (lineText: string) =
    match tooltip.TimerId with
    | Some id -> Editor.Shim.clearTimeout id; tooltip.TimerId <- None
    | None -> ()
    tooltip.LastLine <- line
    tooltip.LastCol <- col
    let timerId = Editor.Shim.setTimeout 400 (fun () ->
        tooltip.TimerId <- None
        match checker.Results with
        | None -> ()
        | Some results ->
            System.Threading.ThreadPool.QueueUserWorkItem(fun _ ->
                try
                    match QuickParse.GetCompleteIdentifierIsland true lineText col with
                    | Some (name, _, _) ->
                        let names = name.Split('.') |> Array.toList
                        let tip = results.GetToolTip(line + 1, col, lineText, names, FSharpTokenTag.Identifier)
                        let text = extractTooltipText tip
                        if text.Length > 0 then
                            tooltip.Text <- text
                            tooltip.Visible <- true
                            Editor.Shim.requestRedraw()
                    | None -> ()
                with _ -> ()
            ) |> ignore)
    tooltip.TimerId <- Some timerId

// ── Language state bundle ────────────────────────────────

type LanguageState = {
    TokenCache: LineTokenCache
    Tokenizer: FSharpSourceTokenizer
    Checker: CheckerState
    Completion: CompletionState
    Tooltip: TooltipState
    mutable DocVersion: int
    mutable EditedLine: int
}

let createForFile (path: string) : LanguageState = {
    TokenCache = createTokenCache ()
    Tokenizer = FSharpSourceTokenizer([], Some path, None, None)
    Checker = createCheckerState ()
    Completion = createCompletionState ()
    Tooltip = createTooltipState ()
    DocVersion = 1
    EditedLine = -1
}
