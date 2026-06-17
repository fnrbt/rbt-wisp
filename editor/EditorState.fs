module Editor.EditorState

open Wisp.Reactive
open Editor.Rope

type CursorPos = { Line: int; Col: int }
type Selection = { Anchor: CursorPos; Focus: CursorPos }

type UndoEntry = {
    DocBefore: Rope
    SelBefore: Selection
    DocAfter: Rope
    SelAfter: Selection
}

type FindState = {
    FindText: Signal<string>
    ReplaceText: Signal<string>
    IsOpen: Signal<bool>
    ShowReplace: Signal<bool>
    Matches: Signal<(int * int) list>
    CurrentMatch: Signal<int>
    FindFocusId: int
    ReplaceFocusId: int
}

type TransformState = {
    IsOpen: Signal<bool>
    InputText: Signal<string>
    ErrorMsg: Signal<string option>
    FocusId: int
}

type EditorState = {
    Doc: Signal<Rope>
    Selection: Signal<Selection>
    ScrollX: Signal<float>
    ScrollY: Signal<float>
    FilePath: Signal<string option>
    Dirty: Signal<bool>
    Find: FindState
    Transform: TransformState
    mutable UndoStack: UndoEntry list
    mutable RedoStack: UndoEntry list
    mutable LastEditTime: float
    mutable Lang: FSharpService.LanguageState option
    mutable JumpBack: CursorPos list
    mutable JumpForward: CursorPos list
}

let collapsedCursor line col =
    let p = { Line = line; Col = col }
    { Anchor = p; Focus = p }

let selIsEmpty sel = sel.Anchor = sel.Focus

let selOrdered sel =
    let a = sel.Anchor
    let f = sel.Focus
    if a.Line < f.Line || (a.Line = f.Line && a.Col <= f.Col) then (a, f)
    else (f, a)

let createTransformState () = {
    IsOpen = signal false
    InputText = signal ""
    ErrorMsg = signal None
    FocusId = Wisp.Layout.Focus.newId()
}

let createFindState () = {
    FindText = signal ""
    ReplaceText = signal ""
    IsOpen = signal false
    ShowReplace = signal false
    Matches = signal []
    CurrentMatch = signal 0
    FindFocusId = Wisp.Layout.Focus.newId()
    ReplaceFocusId = Wisp.Layout.Focus.newId()
}

let create () = {
    Doc = signal Rope.empty
    Selection = signal (collapsedCursor 0 0)
    ScrollX = signal 0.0
    ScrollY = signal 0.0
    FilePath = signal None
    Dirty = signal false
    Find = createFindState()
    Transform = createTransformState()
    UndoStack = []
    RedoStack = []
    LastEditTime = 0.0
    Lang = None
    JumpBack = []
    JumpForward = []
}

// ── Coordinate conversions ──────────────────────────────

let cursorToOffset (doc: Rope) (pos: CursorPos) =
    let s = Rope.lineStartOffset pos.Line doc
    let e = Rope.lineEndOffset pos.Line doc
    min (s + pos.Col) e

let offsetToCursor (doc: Rope) (offset: int) =
    let line = Rope.lineOfOffset offset doc
    let lineStart = Rope.lineStartOffset line doc
    { Line = line; Col = offset - lineStart }

let clampCursor (doc: Rope) (pos: CursorPos) =
    let maxLine = Rope.totalLines doc - 1
    let line = max 0 (min pos.Line maxLine)
    let lineLen = (Rope.lineEndOffset line doc) - (Rope.lineStartOffset line doc)
    { Line = line; Col = max 0 (min pos.Col lineLen) }

// ── Undo / Redo ─────────────────────────────────────────

let pushUndo (state: EditorState) (docBefore: Rope) (selBefore: Selection) =
    let now = Editor.Shim.now()
    let docAfter = state.Doc.Peek()
    let selAfter = state.Selection.Peek()
    // Coalesce if < 1 second
    if now - state.LastEditTime < 1.0 && not state.UndoStack.IsEmpty then
        let top = state.UndoStack.Head
        let updated = { top with DocAfter = docAfter; SelAfter = selAfter }
        state.UndoStack <- updated :: state.UndoStack.Tail
    else
        let entry = { DocBefore = docBefore; SelBefore = selBefore
                      DocAfter = docAfter; SelAfter = selAfter }
        state.UndoStack <- entry :: state.UndoStack
        if state.UndoStack.Length > 200 then
            state.UndoStack <- List.take 200 state.UndoStack
    state.RedoStack <- []
    state.LastEditTime <- now
    match state.Lang with
    | Some lang ->
        lang.DocVersion <- lang.DocVersion + 1
        let curLine = state.Selection.Peek().Focus.Line
        lang.EditedLine <-
            if lang.EditedLine < 0 then curLine
            else min lang.EditedLine curLine
    | None -> ()

let undo (state: EditorState) =
    match state.UndoStack with
    | entry :: rest ->
        state.UndoStack <- rest
        state.RedoStack <- entry :: state.RedoStack
        state.Doc.Value <- entry.DocBefore
        state.Selection.Value <- entry.SelBefore
        state.Dirty.Value <- true
    | [] -> ()

let redo (state: EditorState) =
    match state.RedoStack with
    | entry :: rest ->
        state.RedoStack <- rest
        state.UndoStack <- entry :: state.UndoStack
        state.Doc.Value <- entry.DocAfter
        state.Selection.Value <- entry.SelAfter
        state.Dirty.Value <- true
    | [] -> ()

// ── File I/O ────────────────────────────────────────────

let openFile (state: EditorState) (path: string) =
    let text = System.IO.File.ReadAllText(path)
    state.Doc.Value <- Rope.ofString text
    state.Selection.Value <- collapsedCursor 0 0
    state.FilePath.Value <- Some path
    state.Dirty.Value <- false
    state.UndoStack <- []
    state.RedoStack <- []
    state.ScrollX.Value <- 0.0
    state.ScrollY.Value <- 0.0
    state.Lang <-
        if path.EndsWith(".fs") || path.EndsWith(".fsx") then
            Some (FSharpService.createForFile path)
        else None

let saveFile (state: EditorState) =
    match state.FilePath.Peek() with
    | Some path ->
        let text = Rope.toString (state.Doc.Peek())
        System.IO.File.WriteAllText(path, text)
        state.Dirty.Value <- false
    | None -> ()

// ── Jump stack ───────────────────────────────────────

let pushJump (state: EditorState) =
    let pos = state.Selection.Peek().Focus
    state.JumpBack <- pos :: (if state.JumpBack.Length >= 100
                              then List.take 99 state.JumpBack
                              else state.JumpBack)
    state.JumpForward <- []

let jumpBack (state: EditorState) =
    match state.JumpBack with
    | target :: rest ->
        let current = state.Selection.Peek().Focus
        state.JumpForward <- current :: state.JumpForward
        state.JumpBack <- rest
        state.Selection.Value <- collapsedCursor target.Line target.Col
    | [] -> ()

let jumpForward (state: EditorState) =
    match state.JumpForward with
    | target :: rest ->
        let current = state.Selection.Peek().Focus
        state.JumpBack <- current :: state.JumpBack
        state.JumpForward <- rest
        state.Selection.Value <- collapsedCursor target.Line target.Col
    | [] -> ()

// ── Find / Replace ─────────────────────────────────────

let findAll (needle: string) (doc: Rope) : (int * int) list =
    if needle.Length = 0 then []
    else
        let text = Rope.toString doc
        let needleLower = needle.ToLowerInvariant()
        let textLower = text.ToLowerInvariant()
        let results = ResizeArray<int * int>()
        let mutable i = 0
        while i <= textLower.Length - needleLower.Length do
            let idx = textLower.IndexOf(needleLower, i, System.StringComparison.Ordinal)
            if idx < 0 then i <- textLower.Length
            else
                results.Add((idx, needle.Length))
                i <- idx + 1
        results |> Seq.toList

let recomputeMatches (state: EditorState) =
    let needle = state.Find.FindText.Peek()
    let doc = state.Doc.Peek()
    let matches = findAll needle doc
    state.Find.Matches.Value <- matches
    let cur = state.Find.CurrentMatch.Peek()
    if matches.IsEmpty then
        state.Find.CurrentMatch.Value <- 0
    elif cur >= matches.Length then
        state.Find.CurrentMatch.Value <- 0

let goToMatch (state: EditorState) (idx: int) =
    let matches = state.Find.Matches.Peek()
    if not matches.IsEmpty then
        pushJump state
        let idx = ((idx % matches.Length) + matches.Length) % matches.Length
        state.Find.CurrentMatch.Value <- idx
        let (offset, len) = matches.[idx]
        let doc = state.Doc.Peek()
        let startPos = offsetToCursor doc offset
        let endPos = offsetToCursor doc (offset + len)
        state.Selection.Value <- { Anchor = startPos; Focus = endPos }

let findNext (state: EditorState) =
    let matches = state.Find.Matches.Peek()
    if not matches.IsEmpty then
        let cur = state.Find.CurrentMatch.Peek()
        goToMatch state (cur + 1)

let findPrev (state: EditorState) =
    let matches = state.Find.Matches.Peek()
    if not matches.IsEmpty then
        let cur = state.Find.CurrentMatch.Peek()
        goToMatch state (cur - 1)

let replaceCurrent (state: EditorState) =
    let matches = state.Find.Matches.Peek()
    let cur = state.Find.CurrentMatch.Peek()
    if not matches.IsEmpty && cur < matches.Length then
        let (offset, len) = matches.[cur]
        let doc = state.Doc.Peek()
        let replaceText = state.Find.ReplaceText.Peek()
        let docBefore = doc
        let selBefore = state.Selection.Peek()
        let newDoc = Rope.delete offset len doc |> Rope.insert offset replaceText
        state.Doc.Value <- newDoc
        pushUndo state docBefore selBefore
        state.Dirty.Value <- true
        recomputeMatches state
        // Stay at same index to land on the next match
        goToMatch state (state.Find.CurrentMatch.Peek())

let replaceAll (state: EditorState) =
    let matches = state.Find.Matches.Peek()
    if not matches.IsEmpty then
        let doc = state.Doc.Peek()
        let replaceText = state.Find.ReplaceText.Peek()
        let docBefore = doc
        let selBefore = state.Selection.Peek()
        // Process matches in reverse order so offsets stay valid
        let mutable newDoc = doc
        for (offset, len) in List.rev matches do
            newDoc <- Rope.delete offset len newDoc |> Rope.insert offset replaceText
        state.Doc.Value <- newDoc
        state.LastEditTime <- 0.0  // Force new undo group
        pushUndo state docBefore selBefore
        state.Dirty.Value <- true
        recomputeMatches state

// ── Text Transform ────────────────────────────────────

let runTextTransform (state: EditorState) (script: string) =
    let docBefore = state.Doc.Peek()
    let selBefore = state.Selection.Peek()
    try
        let ops = Editor.TextTransform.parse script
        let ctx = Editor.TextTransform.Ctx.create docBefore
        let ctx' = Editor.TextTransform.run ops ctx
        let newDoc = ctx'.Doc
        if newDoc <> docBefore then
            state.Doc.Value <- newDoc
            let primary = List.head ctx'.Cursors
            let anchor = offsetToCursor newDoc (Editor.TextTransform.Cursor.lo primary)
            let focus = offsetToCursor newDoc (Editor.TextTransform.Cursor.hi primary)
            state.Selection.Value <- { Anchor = anchor; Focus = focus }
            state.LastEditTime <- 0.0
            pushUndo state docBefore selBefore
            state.Dirty.Value <- true
        state.Transform.ErrorMsg.Value <- None
    with ex ->
        state.Transform.ErrorMsg.Value <- Some ex.Message

// ── Syntactic navigation ─────────────────────────────

/// Navigate to next/prev syntax element. direction: +1 = next, -1 = prev.
/// If extend=true, extends selection; otherwise collapses cursor.
let goToSyntax (state: EditorState) (selector: FSharpSyntax.SyntaxElement)
               (direction: int) (extend: bool) =
    let doc = state.Doc.Peek()
    let source = Rope.toString doc
    let sel = state.Selection.Peek()
    let offset = cursorToOffset doc sel.Focus
    let targetOpt =
        if direction > 0 then FSharpSyntax.nextSyntax selector source offset
        else FSharpSyntax.prevSyntax selector source offset
    match targetOpt with
    | Some (s, _e) ->
        let pos = offsetToCursor doc s
        if not extend then pushJump state
        if extend then
            state.Selection.Value <- { sel with Focus = pos }
        else
            state.Selection.Value <- collapsedCursor pos.Line pos.Col
    | None -> ()

/// Select the enclosing syntax element
let selectEnclosingSyntax (state: EditorState) (selector: FSharpSyntax.SyntaxElement) =
    let doc = state.Doc.Peek()
    let source = Rope.toString doc
    let sel = state.Selection.Peek()
    let offset = cursorToOffset doc sel.Focus
    match FSharpSyntax.enclosingSyntax selector source offset with
    | Some (s, e) ->
        let anchor = offsetToCursor doc s
        let focus = offsetToCursor doc e
        state.Selection.Value <- { Anchor = anchor; Focus = focus }
    | None -> ()

// ── Go to definition ─────────────────────────────────

let goToDefinition (state: EditorState) =
    match state.Lang with
    | Some lang ->
        match lang.Checker.Results, lang.Checker.ParseResults with
        | Some checkResults, Some _parseResults ->
            let doc = state.Doc.Peek()
            let sel = state.Selection.Peek()
            let pos = sel.Focus
            let lineText = Rope.lineText pos.Line doc
            match FSharp.Compiler.EditorServices.QuickParse.GetCompleteIdentifierIsland
                      true lineText pos.Col with
            | Some (name, _, _) ->
                let names = name.Split('.') |> Array.toList
                let result = checkResults.GetDeclarationLocation(
                                 pos.Line + 1, pos.Col, lineText, names)
                match result with
                | FSharp.Compiler.EditorServices.FindDeclResult.DeclFound range ->
                    let targetLine = range.StartLine - 1
                    let targetCol = range.StartColumn
                    pushJump state
                    state.Selection.Value <- collapsedCursor targetLine targetCol
                | _ -> ()
            | None -> ()
        | _ -> ()
    | None -> ()
