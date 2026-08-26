module Editor.EditorView

// Ported from the Composit original to Wisp. The editing logic + the text/gutter rendering (which
// emit Renderer `Cmd`s) translate almost verbatim; the chrome (menu bar, toolbar, find/transform
// bars, status bar) is rebuilt on the shared atrium theme. The code surface stays dark so the F#
// syntax palette (tuned for a dark background) reads regardless of the chrome theme.

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Editor.Rope
open Editor.EditorState
open Editor.FSharpService
open FSharp.Compiler.Diagnostics

module Ui = Wisp.Atrium

/// A translated key (the host builds these from keycodes via KeyMap before calling `handleKey`).
type KeyEvent = { Key: string; Shift: bool; Ctrl: bool; Alt: bool }

/// Menu open-index + last viewport height, shared with the host's key handler.
let menuOpenSig : Signal<int> = signal -1
let mutable viewportH = 600.0

/// In-process clipboard (the shared Platform exposes no system selection).
module private Clip = let mutable text = ""

// Solid (non-blinking) caret — avoids wiring an animation timer into the view.
let private caretVisible = true
let private resetCaret () = ()

// ── colours: dark code surface; chrome uses the atrium palette (Ui.P) ──
module Colors =
    let editorBg    = Color.rgb 30uy 33uy 40uy
    let gutterBg    = Color.rgb 26uy 29uy 36uy
    let gutterText  = Color.rgb 104uy 110uy 126uy
    let gutterCur   = Color.rgb 200uy 206uy 220uy
    let gutterSep   = Color.rgb 56uy 60uy 72uy
    let text        = Color.rgb 210uy 214uy 224uy
    let currentLine = Color.rgb 40uy 44uy 55uy
    let selectionBg = Color.rgba 78uy 116uy 188uy 96uy
    let caret       = Color.rgb 122uy 172uy 250uy
    let matchBg     = Color.rgb 92uy 72uy 22uy
    let matchCurBg  = Color.rgb 176uy 124uy 0uy
    let hint        = Color.rgb 112uy 112uy 120uy
    let popupBg     = Color.rgb 37uy 37uy 40uy
    let popupSel    = Color.rgb 16uy 72uy 122uy
    let popupText   = Color.rgb 222uy 222uy 226uy
    let errorText   = Color.rgb 232uy 96uy 96uy

// ── constants / metrics ─────────────────────────────────
let private fontSize = 14.0
let private gutterPadding = 12.0
let private tabWidth = 4

let private monoFont = Text.loadFontFile "/usr/share/fonts/truetype/liberation/LiberationMono-Regular.ttf"
let private f () = monoFont
let private lh () = Text.lineHeight (f ()) fontSize
let private asc () = Text.ascender (f ()) fontSize
let inline private px' (v: float) : float<px> = LanguagePrimitives.FloatWithMeasure v

let private measureText (text: string) =
    if text.Length = 0 then 0.0 else Text.measureWidth (f ()) fontSize text

let private expandTabs (s: string) =
    let mutable needsExpand = false
    for c in s do if c = '\t' || c > '~' then needsExpand <- true
    if not needsExpand then s
    else
        let sb = System.Text.StringBuilder(s.Length)
        for c in s do
            if c = '\t' then
                let spaces = tabWidth - (sb.Length % tabWidth)
                for _ in 1 .. spaces do sb.Append(' ') |> ignore
            elif c >= '─' && c <= '╿' then sb.Append('-') |> ignore
            elif c >= '▀' && c <= '▟' then sb.Append(' ') |> ignore
            else sb.Append(c) |> ignore
        sb.ToString()

let private mapOrigToExpanded (origLine: string) (origCol: int) =
    let mutable expanded = 0
    let limit = min origCol origLine.Length
    for i in 0 .. limit - 1 do
        if origLine.[i] = '\t' then expanded <- expanded + (tabWidth - (expanded % tabWidth))
        else expanded <- expanded + 1
    expanded

/// Column at pixel x within an (already tab-expanded) line.
let private charIndexAtX (lineStr: string) (x: float) : int =
    let mutable i = 0
    let mutable prevW = 0.0
    let mutable result = lineStr.Length
    let mutable found = false
    while not found && i < lineStr.Length do
        let w = measureText (lineStr.Substring(0, i + 1))
        if x < (prevW + w) / 2.0 then result <- i; found <- true
        prevW <- w
        i <- i + 1
    result

// ── word boundaries ─────────────────────────────────────
let private isWordChar (c: char) = System.Char.IsLetterOrDigit(c) || c = '_'
let private prevWordBoundary (text: string) pos =
    let mutable p = pos
    while p > 0 && not (isWordChar text.[p-1]) do p <- p - 1
    while p > 0 && isWordChar text.[p-1] do p <- p - 1
    p
let private nextWordBoundary (text: string) pos =
    let mutable p = pos
    while p < text.Length && not (isWordChar text.[p]) do p <- p + 1
    while p < text.Length && isWordChar text.[p] do p <- p + 1
    p

// ── cursor / selection ──────────────────────────────────
let private moveCursor (state: EditorState) pos =
    let clamped = clampCursor (state.Doc.Peek()) pos
    state.Selection.Value <- collapsedCursor clamped.Line clamped.Col
    resetCaret ()

let private extendSelection (state: EditorState) focusPos =
    let sel = state.Selection.Peek()
    let clamped = clampCursor (state.Doc.Peek()) focusPos
    state.Selection.Value <- { sel with Focus = clamped }
    resetCaret ()

let private ensureCursorVisible (state: EditorState) (viewportH: float) =
    let sel = state.Selection.Peek()
    let lineH = lh ()
    let cursorY = float sel.Focus.Line * lineH
    let scrollY = state.ScrollY.Peek()
    if cursorY < scrollY then state.ScrollY.Value <- cursorY
    elif cursorY + lineH > scrollY + viewportH then state.ScrollY.Value <- cursorY + lineH - viewportH

let private deleteSelection (state: EditorState) =
    let doc = state.Doc.Peek()
    let sel = state.Selection.Peek()
    if selIsEmpty sel then false
    else
        let (lo, hi) = selOrdered sel
        let startOff = cursorToOffset doc lo
        let endOff = cursorToOffset doc hi
        let docBefore, selBefore = doc, sel
        state.Doc.Value <- Rope.delete startOff (endOff - startOff) doc
        state.Selection.Value <- collapsedCursor lo.Line lo.Col
        pushUndo state docBefore selBefore
        state.Dirty.Value <- true
        true

let private insertText (state: EditorState) (text: string) =
    let doc = state.Doc.Peek()
    let sel = state.Selection.Peek()
    let docBefore, selBefore = doc, sel
    let doc', insertPos =
        if selIsEmpty sel then (doc, sel.Focus)
        else
            let (lo, hi) = selOrdered sel
            let startOff = cursorToOffset doc lo
            let endOff = cursorToOffset doc hi
            (Rope.delete startOff (endOff - startOff) doc, lo)
    let offset = cursorToOffset doc' insertPos
    let newDoc = Rope.insert offset text doc'
    state.Doc.Value <- newDoc
    let newPos = offsetToCursor newDoc (offset + text.Length)
    state.Selection.Value <- collapsedCursor newPos.Line newPos.Col
    pushUndo state docBefore selBefore
    state.Dirty.Value <- true

let private selectedText (state: EditorState) =
    let doc = state.Doc.Peek()
    let sel = state.Selection.Peek()
    if selIsEmpty sel then ""
    else
        let (lo, hi) = selOrdered sel
        let startOff = cursorToOffset doc lo
        let endOff = cursorToOffset doc hi
        Rope.substring startOff (endOff - startOff) doc

// ── focus helpers for the find/replace/transform fields ──
let private findOnKey (state: EditorState) (key: string) (shift: bool) : bool =
    match key with
    | "Enter" -> (if shift then findPrev state else findNext state); true
    | "Escape" -> state.Find.IsOpen.Value <- false; Focus.blur (); true
    | _ -> false
let private replaceOnKey (state: EditorState) (key: string) (_shift: bool) : bool =
    match key with "Escape" -> state.Find.IsOpen.Value <- false; Focus.blur (); true | _ -> false
let private transformOnKey (state: EditorState) (key: string) (_shift: bool) : bool =
    match key with
    | "Enter" -> runTextTransform state (state.Transform.InputText.Peek()); true
    | "Escape" -> state.Transform.IsOpen.Value <- false; Focus.blur (); true
    | _ -> false
let private focusFind (state: EditorState) = Focus.focus state.Find.FindFocusId state.Find.FindText (findOnKey state)
let private focusTransform (state: EditorState) = Focus.focus state.Transform.FocusId state.Transform.InputText (transformOnKey state)

// ── keyboard handler (public — the host calls it) ───────
let handleKey (state: EditorState) (viewportH: float) (ev: KeyEvent) : bool =
    let doc = state.Doc.Peek()
    let sel = state.Selection.Peek()
    let pos = sel.Focus
    let hasSel = not (selIsEmpty sel)
    let maxLine = Rope.totalLines doc - 1

    let completionHandled =
        match state.Lang with
        | Some lang when lang.Completion.IsOpen ->
            match ev.Key with
            | "ArrowDown" -> lang.Completion.Selected <- min (lang.Completion.Items.Length - 1) (lang.Completion.Selected + 1); true
            | "ArrowUp" -> lang.Completion.Selected <- max 0 (lang.Completion.Selected - 1); true
            | "Enter" | "Tab" when lang.Completion.Items.Length > 0 ->
                let item = lang.Completion.Items.[lang.Completion.Selected]
                let anchorCol = lang.Completion.AnchorCol
                let curCol = pos.Col
                if curCol >= anchorCol then
                    let lineStart = Rope.lineStartOffset pos.Line doc
                    let startOff = lineStart + anchorCol
                    let endOff = lineStart + curCol
                    let docBefore, selBefore = doc, sel
                    let newDoc = Rope.delete startOff (endOff - startOff) doc |> Rope.insert startOff item.Name
                    state.Doc.Value <- newDoc
                    state.Selection.Value <- collapsedCursor pos.Line (anchorCol + item.Name.Length)
                    pushUndo state docBefore selBefore
                    state.Dirty.Value <- true
                lang.Completion.IsOpen <- false
                true
            | "Escape" -> lang.Completion.IsOpen <- false; true
            | _ -> lang.Completion.IsOpen <- false; false
        | _ -> false

    if completionHandled then ensureCursorVisible state viewportH; true
    else

    let handled =
        match ev.Key with
        | "s" when ev.Ctrl -> saveFile state; true
        | "f" when ev.Ctrl ->
            state.Find.IsOpen.Value <- true; state.Find.ShowReplace.Value <- false
            recomputeMatches state; focusFind state; true
        | "h" when ev.Ctrl ->
            state.Find.IsOpen.Value <- true; state.Find.ShowReplace.Value <- true
            recomputeMatches state; focusFind state; true
        | "e" when ev.Ctrl -> state.Transform.IsOpen.Value <- true; focusTransform state; true
        | "Escape" when state.Transform.IsOpen.Peek() -> state.Transform.IsOpen.Value <- false; Focus.blur (); true
        | "Escape" when state.Find.IsOpen.Peek() -> state.Find.IsOpen.Value <- false; Focus.blur (); true
        | "F3" when ev.Shift -> (if state.Find.IsOpen.Peek() then findPrev state); true
        | "F3" -> (if state.Find.IsOpen.Peek() then findNext state); true

        | "z" when ev.Ctrl && ev.Shift -> redo state; true
        | "z" when ev.Ctrl -> undo state; true

        | "F12" -> goToDefinition state; true
        | "-" when ev.Ctrl && ev.Shift -> jumpForward state; true
        | "-" when ev.Ctrl -> jumpBack state; true

        | "a" when ev.Ctrl ->
            let lastCol = (Rope.lineEndOffset maxLine doc) - (Rope.lineStartOffset maxLine doc)
            state.Selection.Value <- { Anchor = { Line = 0; Col = 0 }; Focus = { Line = maxLine; Col = lastCol } }
            resetCaret (); true

        | "c" when ev.Ctrl -> (if hasSel then Clip.text <- selectedText state); true
        | "x" when ev.Ctrl -> (if hasSel then (Clip.text <- selectedText state; deleteSelection state |> ignore)); true
        | "v" when ev.Ctrl -> (if Clip.text.Length > 0 then insertText state Clip.text); true

        | "Home" when ev.Ctrl && ev.Shift -> extendSelection state { Line = 0; Col = 0 }; true
        | "End" when ev.Ctrl && ev.Shift ->
            let lastCol = (Rope.lineEndOffset maxLine doc) - (Rope.lineStartOffset maxLine doc)
            extendSelection state { Line = maxLine; Col = lastCol }; true
        | "Home" when ev.Ctrl -> moveCursor state { Line = 0; Col = 0 }; true
        | "End" when ev.Ctrl ->
            let lastCol = (Rope.lineEndOffset maxLine doc) - (Rope.lineStartOffset maxLine doc)
            moveCursor state { Line = maxLine; Col = lastCol }; true

        | "ArrowLeft" when ev.Ctrl && ev.Shift ->
            let text = Rope.toString doc
            extendSelection state (offsetToCursor doc (prevWordBoundary text (cursorToOffset doc pos))); true
        | "ArrowRight" when ev.Ctrl && ev.Shift ->
            let text = Rope.toString doc
            extendSelection state (offsetToCursor doc (nextWordBoundary text (cursorToOffset doc pos))); true
        | "ArrowLeft" when ev.Ctrl ->
            let text = Rope.toString doc
            moveCursor state (offsetToCursor doc (prevWordBoundary text (cursorToOffset doc pos))); true
        | "ArrowRight" when ev.Ctrl ->
            let text = Rope.toString doc
            moveCursor state (offsetToCursor doc (nextWordBoundary text (cursorToOffset doc pos))); true

        | "ArrowLeft" when ev.Shift ->
            if pos.Col > 0 then extendSelection state { pos with Col = pos.Col - 1 }
            elif pos.Line > 0 then
                let prevLineLen = (Rope.lineEndOffset (pos.Line - 1) doc) - (Rope.lineStartOffset (pos.Line - 1) doc)
                extendSelection state { Line = pos.Line - 1; Col = prevLineLen }
            true
        | "ArrowRight" when ev.Shift ->
            let lineLen = (Rope.lineEndOffset pos.Line doc) - (Rope.lineStartOffset pos.Line doc)
            if pos.Col < lineLen then extendSelection state { pos with Col = pos.Col + 1 }
            elif pos.Line < maxLine then extendSelection state { Line = pos.Line + 1; Col = 0 }
            true
        | "ArrowUp" when ev.Shift -> (if pos.Line > 0 then extendSelection state { Line = pos.Line - 1; Col = pos.Col }); true
        | "ArrowDown" when ev.Shift -> (if pos.Line < maxLine then extendSelection state { Line = pos.Line + 1; Col = pos.Col }); true
        | "Home" when ev.Shift -> extendSelection state { pos with Col = 0 }; true
        | "End" when ev.Shift ->
            let lineLen = (Rope.lineEndOffset pos.Line doc) - (Rope.lineStartOffset pos.Line doc)
            extendSelection state { pos with Col = lineLen }; true
        | "PageUp" when ev.Shift ->
            let pageLines = max 1 (int (viewportH / lh ()) - 1)
            extendSelection state { Line = max 0 (pos.Line - pageLines); Col = pos.Col }; true
        | "PageDown" when ev.Shift ->
            let pageLines = max 1 (int (viewportH / lh ()) - 1)
            extendSelection state { Line = min maxLine (pos.Line + pageLines); Col = pos.Col }; true

        | "ArrowDown" when ev.Alt && ev.Shift -> goToSyntax state FSharpSyntax.SLetBinding 1 true; true
        | "ArrowUp" when ev.Alt && ev.Shift -> goToSyntax state FSharpSyntax.SLetBinding (-1) true; true
        | "ArrowDown" when ev.Alt -> goToSyntax state FSharpSyntax.SLetBinding 1 false; true
        | "ArrowUp" when ev.Alt -> goToSyntax state FSharpSyntax.SLetBinding (-1) false; true

        | "ArrowLeft" ->
            if hasSel then moveCursor state (fst (selOrdered sel))
            elif pos.Col > 0 then moveCursor state { pos with Col = pos.Col - 1 }
            elif pos.Line > 0 then
                let prevLineLen = (Rope.lineEndOffset (pos.Line - 1) doc) - (Rope.lineStartOffset (pos.Line - 1) doc)
                moveCursor state { Line = pos.Line - 1; Col = prevLineLen }
            true
        | "ArrowRight" ->
            if hasSel then moveCursor state (snd (selOrdered sel))
            else
                let lineLen = (Rope.lineEndOffset pos.Line doc) - (Rope.lineStartOffset pos.Line doc)
                if pos.Col < lineLen then moveCursor state { pos with Col = pos.Col + 1 }
                elif pos.Line < maxLine then moveCursor state { Line = pos.Line + 1; Col = 0 }
            true
        | "ArrowUp" ->
            if hasSel then moveCursor state (fst (selOrdered sel))
            elif pos.Line > 0 then moveCursor state { Line = pos.Line - 1; Col = pos.Col }
            true
        | "ArrowDown" ->
            if hasSel then moveCursor state (snd (selOrdered sel))
            elif pos.Line < maxLine then moveCursor state { Line = pos.Line + 1; Col = pos.Col }
            true
        | "Home" -> moveCursor state { pos with Col = 0 }; true
        | "End" ->
            let lineLen = (Rope.lineEndOffset pos.Line doc) - (Rope.lineStartOffset pos.Line doc)
            moveCursor state { pos with Col = lineLen }; true
        | "PageUp" ->
            let pageLines = max 1 (int (viewportH / lh ()) - 1)
            moveCursor state { Line = max 0 (pos.Line - pageLines); Col = pos.Col }; true
        | "PageDown" ->
            let pageLines = max 1 (int (viewportH / lh ()) - 1)
            moveCursor state { Line = min maxLine (pos.Line + pageLines); Col = pos.Col }; true

        | "Enter" -> insertText state "\n"; true
        | "Tab" -> insertText state "    "; true
        | "Backspace" when ev.Ctrl ->
            if hasSel then deleteSelection state |> ignore
            else
                let offset = cursorToOffset doc pos
                if offset > 0 then
                    let text = Rope.toString doc
                    let wp = prevWordBoundary text offset
                    let docBefore, selBefore = doc, sel
                    let newDoc = Rope.delete wp (offset - wp) doc
                    state.Doc.Value <- newDoc
                    let np = offsetToCursor newDoc wp
                    state.Selection.Value <- collapsedCursor np.Line np.Col
                    pushUndo state docBefore selBefore
                    state.Dirty.Value <- true
            true
        | "Backspace" ->
            if hasSel then deleteSelection state |> ignore
            else
                let offset = cursorToOffset doc pos
                if offset > 0 then
                    let docBefore, selBefore = doc, sel
                    let newDoc = Rope.delete (offset - 1) 1 doc
                    state.Doc.Value <- newDoc
                    let np = offsetToCursor newDoc (offset - 1)
                    state.Selection.Value <- collapsedCursor np.Line np.Col
                    pushUndo state docBefore selBefore
                    state.Dirty.Value <- true
            true
        | "Delete" when ev.Ctrl ->
            if hasSel then deleteSelection state |> ignore
            else
                let offset = cursorToOffset doc pos
                if offset < Rope.length doc then
                    let text = Rope.toString doc
                    let we = nextWordBoundary text offset
                    let docBefore, selBefore = doc, sel
                    state.Doc.Value <- Rope.delete offset (we - offset) doc
                    pushUndo state docBefore selBefore
                    state.Dirty.Value <- true
            true
        | "Delete" ->
            if hasSel then deleteSelection state |> ignore
            else
                let offset = cursorToOffset doc pos
                if offset < Rope.length doc then
                    let docBefore, selBefore = doc, sel
                    state.Doc.Value <- Rope.delete offset 1 doc
                    pushUndo state docBefore selBefore
                    state.Dirty.Value <- true
            true

        | " " when ev.Ctrl ->
            (match state.Lang with
             | Some lang ->
                 let lineText = Rope.lineText pos.Line doc
                 let source = Rope.toString doc
                 let fileName = state.FilePath.Peek() |> Option.defaultValue "script.fsx"
                 lang.Completion.AnchorCol <- pos.Col
                 FSharpService.requestCompletions lang.Checker fileName source pos.Line pos.Col lineText lang.Completion
             | None -> ())
            true

        | k when k.Length = 1 && not ev.Ctrl && not ev.Alt ->
            insertText state k
            if k = "." then
                match state.Lang with
                | Some lang ->
                    let newPos = state.Selection.Peek().Focus
                    let newDoc = state.Doc.Peek()
                    let lineText = Rope.lineText newPos.Line newDoc
                    let source = Rope.toString newDoc
                    let fileName = state.FilePath.Peek() |> Option.defaultValue "script.fsx"
                    lang.Completion.AnchorCol <- newPos.Col
                    FSharpService.requestCompletions lang.Checker fileName source newPos.Line newPos.Col lineText lang.Completion
                | None -> ()
            true

        | _ -> false

    if handled then ensureCursorVisible state viewportH
    handled

// ── mouse ───────────────────────────────────────────────
let mutable private dragging = false

let private posAtXY (state: EditorState) (x: float) (y: float) =
    let doc = state.Doc.Peek()
    let lineH = lh ()
    let scrollY = state.ScrollY.Peek()
    let line = max 0 (min (int ((y + scrollY) / lineH)) (Rope.totalLines doc - 1))
    let lineStr = expandTabs (Rope.lineText line doc)
    { Line = line; Col = charIndexAtX lineStr x }

let private handlePointer (state: EditorState) (kind: PointerKind) (x: float) (y: float) =
    match kind with
    | Down ->
        let pos = posAtXY state x y
        state.Selection.Value <- collapsedCursor pos.Line pos.Col
        resetCaret ()
        dragging <- true
        match state.Lang with Some lang -> lang.Tooltip.Visible <- false | None -> ()
    | Move ->
        if dragging then
            let pos = posAtXY state x y
            let sel = state.Selection.Peek()
            state.Selection.Value <- { sel with Focus = pos }
        else
            match state.Lang with
            | Some lang ->
                let pos = posAtXY state x y
                if pos.Line <> lang.Tooltip.LastLine || pos.Col <> lang.Tooltip.LastCol then
                    lang.Tooltip.Visible <- false
                    let doc = state.Doc.Peek()
                    let lineText = Rope.lineText pos.Line doc
                    let source = Rope.toString doc
                    let fileName = state.FilePath.Peek() |> Option.defaultValue "script.fsx"
                    lang.Tooltip.X <- x; lang.Tooltip.Y <- y
                    FSharpService.requestTooltip lang.Checker lang.Tooltip fileName source pos.Line pos.Col lineText
            | None -> ()
    | Up -> dragging <- false

// ── gutter ──────────────────────────────────────────────
let private gutterWidth (doc: Rope) =
    let digits = max 2 (int (log10 (float (Rope.totalLines doc))) + 1)
    float digits * measureText "0" + gutterPadding * 2.0

let private drawGutter (state: EditorState) (gutterWidth: float) (w: float) (h: float) : Cmd list =
    let doc = state.Doc.Peek()
    let scrollY = state.ScrollY.Peek()
    let lineH = lh ()
    let ascVal = asc ()
    let totalLns = Rope.totalLines doc
    let startLine = max 0 (int (scrollY / lineH))
    let endLine = min totalLns (startLine + int (h / lineH) + 2)
    let curLine = state.Selection.Peek().Focus.Line
    let cmds = ResizeArray<Cmd>()
    for i in startLine .. endLine - 1 do
        let y = float i * lineH - scrollY
        let numStr = string (i + 1)
        let textX = gutterWidth - measureText numStr - gutterPadding / 2.0
        let color = if i = curLine then Colors.gutterCur else Colors.gutterText
        cmds.Add(DrawGlyphs(vec2 textX (y + ascVal), Text.layout (f ()) fontSize numStr, Solid color))
    cmds.Add(FillRect(rect (gutterWidth - 1.0) 0.0 1.0 h, Colors.gutterSep))
    cmds |> Seq.toList

// ── editor canvas ───────────────────────────────────────
let private drawEditor (state: EditorState) (w: float) (h: float) : Cmd list =
    let doc = state.Doc.Peek()
    let sel = state.Selection.Peek()
    let scrollY = state.ScrollY.Peek()
    let lineH = lh ()
    let ascVal = asc ()
    let totalLns = Rope.totalLines doc
    let startLine = max 0 (int (scrollY / lineH))
    let endLine = min totalLns (startLine + int (h / lineH) + 2)
    let curLine = sel.Focus.Line
    let langOpt = state.Lang

    match langOpt with
    | Some lang ->
        FSharpService.updateTokenCache lang.TokenCache lang.Tokenizer (fun i -> Rope.lineText i doc) totalLns lang.EditedLine
        lang.EditedLine <- -1
        if lang.DocVersion <> lang.Checker.Version then
            let source = Rope.toString doc
            let fileName = state.FilePath.Peek() |> Option.defaultValue "script.fsx"
            FSharpService.scheduleCheck lang.Checker fileName source lang.DocVersion
    | None -> ()

    let cmds = ResizeArray<Cmd>()

    if curLine >= startLine && curLine < endLine then
        cmds.Add(FillRect(rect 0.0 (float curLine * lineH - scrollY) w lineH, Colors.currentLine))

    if not (selIsEmpty sel) then
        let (lo, hi) = selOrdered sel
        for i in lo.Line .. hi.Line do
            if i >= startLine && i < endLine then
                let y = float i * lineH - scrollY
                let lineStr = expandTabs (Rope.lineText i doc)
                let startCol = if i = lo.Line then lo.Col else 0
                let endCol = if i = hi.Line then hi.Col else lineStr.Length
                let x0 = if startCol = 0 then 0.0 else measureText (lineStr.Substring(0, min startCol lineStr.Length))
                let x1 = if endCol = 0 then 0.0 else measureText (lineStr.Substring(0, min endCol lineStr.Length))
                let selW = if i <> hi.Line && endCol = lineStr.Length then max (x1 - x0) (x1 - x0 + measureText " ") else x1 - x0
                if selW > 0.0 then cmds.Add(FillRect(rect x0 y selW lineH, Colors.selectionBg))

    if state.Find.IsOpen.Peek() then
        let matches = state.Find.Matches.Peek()
        let curIdx = state.Find.CurrentMatch.Peek()
        for mi in 0 .. matches.Length - 1 do
            let (offset, len) = matches.[mi]
            let mStart = offsetToCursor doc offset
            let mEnd = offsetToCursor doc (offset + len)
            for i in mStart.Line .. mEnd.Line do
                if i >= startLine && i < endLine then
                    let y = float i * lineH - scrollY
                    let lineStr = expandTabs (Rope.lineText i doc)
                    let sc = if i = mStart.Line then mStart.Col else 0
                    let ec = if i = mEnd.Line then mEnd.Col else lineStr.Length
                    let x0 = if sc = 0 then 0.0 else measureText (lineStr.Substring(0, min sc lineStr.Length))
                    let x1 = if ec = 0 then 0.0 else measureText (lineStr.Substring(0, min ec lineStr.Length))
                    if x1 - x0 > 0.0 then
                        cmds.Add(FillRect(rect x0 y (x1 - x0) lineH, (if mi = curIdx then Colors.matchCurBg else Colors.matchBg)))

    for i in startLine .. endLine - 1 do
        let y = float i * lineH - scrollY
        let origLine = Rope.lineText i doc
        let lineStr = expandTabs origLine
        if lineStr.Length > 0 then
            match langOpt with
            | Some lang when lang.TokenCache.Tokens.Length > i && lang.TokenCache.Tokens.[i] <> null && lang.TokenCache.Tokens.[i].Length > 0 ->
                let spans = lang.TokenCache.Tokens.[i]
                let lineHints = lang.Checker.InlayHints |> Array.filter (fun h -> h.Line = i)
                if lineHints.Length = 0 then
                    for span in spans do
                        let sc = min (mapOrigToExpanded origLine span.StartCol) lineStr.Length
                        let ec = min (mapOrigToExpanded origLine span.EndCol) lineStr.Length
                        if ec > sc then
                            let xOffset = if sc = 0 then 0.0 else measureText (lineStr.Substring(0, sc))
                            cmds.Add(DrawGlyphs(vec2 xOffset (y + ascVal), Text.layout (f ()) fontSize (lineStr.Substring(sc, ec - sc)), Solid (FSharpService.colorFor span.Kind)))
                else
                    let hintWidths = lineHints |> Array.map (fun h -> measureText h.Text)
                    let extraAtOrBefore (origCol: int) =
                        let mutable extra = 0.0
                        for hi in 0 .. lineHints.Length - 1 do if lineHints.[hi].Col <= origCol then extra <- extra + hintWidths.[hi]
                        extra
                    let extraBefore (origCol: int) =
                        let mutable extra = 0.0
                        for hi in 0 .. lineHints.Length - 1 do if lineHints.[hi].Col < origCol then extra <- extra + hintWidths.[hi]
                        extra
                    for span in spans do
                        let sc = min (mapOrigToExpanded origLine span.StartCol) lineStr.Length
                        let ec = min (mapOrigToExpanded origLine span.EndCol) lineStr.Length
                        if ec > sc then
                            let xBase = if sc = 0 then 0.0 else measureText (lineStr.Substring(0, sc))
                            cmds.Add(DrawGlyphs(vec2 (xBase + extraAtOrBefore span.StartCol) (y + ascVal), Text.layout (f ()) fontSize (lineStr.Substring(sc, ec - sc)), Solid (FSharpService.colorFor span.Kind)))
                    for hi in 0 .. lineHints.Length - 1 do
                        let hint = lineHints.[hi]
                        let ec = min (mapOrigToExpanded origLine hint.Col) lineStr.Length
                        let xBase = if ec = 0 then 0.0 else measureText (lineStr.Substring(0, ec))
                        cmds.Add(DrawGlyphs(vec2 (xBase + extraBefore hint.Col) (y + ascVal), Text.layout (f ()) fontSize hint.Text, Solid Colors.hint))
            | _ ->
                cmds.Add(DrawGlyphs(vec2 0.0 (y + ascVal), Text.layout (f ()) fontSize lineStr, Solid Colors.text))

    match langOpt with
    | Some lang ->
        for diag in lang.Checker.Diagnostics.Peek() do
            let startLine0 = diag.Range.StartLine - 1
            let endLine0 = diag.Range.EndLine - 1
            for i in startLine0 .. endLine0 do
                if i >= startLine && i < endLine then
                    let origLine = Rope.lineText i doc
                    let lineStr = expandTabs origLine
                    let sc = min (mapOrigToExpanded origLine (if i = startLine0 then diag.Range.StartColumn else 0)) lineStr.Length
                    let ec = max sc (min (mapOrigToExpanded origLine (if i = endLine0 then diag.Range.EndColumn else lineStr.Length)) lineStr.Length)
                    let x0 = if sc = 0 then 0.0 else measureText (lineStr.Substring(0, sc))
                    let x1 = if ec = 0 then x0 else measureText (lineStr.Substring(0, ec))
                    if x1 > x0 then
                        let baseY = float i * lineH - scrollY + lineH - 2.0
                        let squiggleColor = match diag.Severity with FSharpDiagnosticSeverity.Error -> Color.rgb 255uy 80uy 80uy | _ -> Color.rgb 220uy 200uy 60uy
                        let segs = ResizeArray<PathSeg>()
                        segs.Add(MoveTo(vec2 x0 baseY))
                        let mutable x = x0
                        let mutable up = true
                        while x < x1 do
                            let nextX = min (x + 2.0) x1
                            segs.Add(LineTo(vec2 nextX (baseY + (if up then -1.5 else 1.5))))
                            up <- not up; x <- nextX
                        cmds.Add(StrokePath(Seq.toList segs, { Width = px' 1.0; Cap = Butt; Join = Miter; Paint = Solid squiggleColor; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }))
    | None -> ()

    if caretVisible then
        let lineStr = expandTabs (Rope.lineText curLine doc)
        let caretX = if sel.Focus.Col = 0 then 0.0 else measureText (lineStr.Substring(0, min sel.Focus.Col lineStr.Length))
        cmds.Add(FillRect(rect caretX (float curLine * lineH - scrollY) 1.5 lineH, Colors.caret))

    match langOpt with
    | Some lang when lang.Completion.IsOpen && lang.Completion.Items.Length > 0 ->
        let lineStr = expandTabs (Rope.lineText curLine doc)
        let popupX = if sel.Focus.Col = 0 then 0.0 else measureText (lineStr.Substring(0, min lang.Completion.AnchorCol lineStr.Length))
        let popupY = float curLine * lineH - scrollY + lineH
        let maxItems = min 10 lang.Completion.Items.Length
        let itemH = lineH
        cmds.Add(FillRoundedRect(rect popupX popupY 250.0 (float maxItems * itemH), px' 4.0, Colors.popupBg))
        for idx in 0 .. maxItems - 1 do
            let itemY = popupY + float idx * itemH
            if idx = lang.Completion.Selected then cmds.Add(FillRect(rect popupX itemY 250.0 itemH, Colors.popupSel))
            cmds.Add(DrawGlyphs(vec2 (popupX + 8.0) (itemY + ascVal), Text.layout (f ()) fontSize lang.Completion.Items.[idx].Name, Solid Colors.popupText))
    | _ -> ()

    match langOpt with
    | Some lang when lang.Tooltip.Visible && lang.Tooltip.Text.Length > 0 ->
        let tipX = lang.Tooltip.X
        let tipY = lang.Tooltip.Y - 20.0
        let tipW = min 400.0 (measureText lang.Tooltip.Text + 16.0)
        cmds.Add(FillRoundedRect(rect tipX tipY tipW (lineH + 8.0), px' 4.0, Colors.popupBg))
        cmds.Add(DrawGlyphs(vec2 (tipX + 8.0) (tipY + 4.0 + ascVal), Text.layout (f ()) fontSize lang.Tooltip.Text, Solid Colors.popupText))
    | _ -> ()

    cmds |> Seq.toList

// ── chrome (atrium) ─────────────────────────────────────
let private fileLabel (state: EditorState) () =
    let fp = state.FilePath.Value
    let dirty = state.Dirty.Value
    (match fp with Some p -> System.IO.Path.GetFileName p | None -> "Untitled") + (if dirty then " *" else "")

let private buildMenus (state: EditorState) : Ui.Menu list =
    let hasSel () = not (selIsEmpty (state.Selection.Peek()))
    [ { Title = "File"; Items = [ Ui.menuItemShortcut "Save" "Ctrl+S" (fun () -> saveFile state) ] }
      { Title = "Edit"
        Items =
          [ Ui.menuItemShortcut "Undo" "Ctrl+Z" (fun () -> undo state)
            Ui.menuItemShortcut "Redo" "Ctrl+Shift+Z" (fun () -> redo state)
            Ui.menuSep
            Ui.menuItemShortcut "Cut" "Ctrl+X" (fun () -> if hasSel () then (Clip.text <- selectedText state; deleteSelection state |> ignore))
            Ui.menuItemShortcut "Copy" "Ctrl+C" (fun () -> if hasSel () then Clip.text <- selectedText state)
            Ui.menuItemShortcut "Paste" "Ctrl+V" (fun () -> if Clip.text.Length > 0 then insertText state Clip.text)
            Ui.menuSep
            Ui.menuItemShortcut "Find" "Ctrl+F" (fun () -> state.Find.IsOpen.Value <- true; state.Find.ShowReplace.Value <- false; recomputeMatches state; focusFind state)
            Ui.menuItemShortcut "Replace" "Ctrl+H" (fun () -> state.Find.IsOpen.Value <- true; state.Find.ShowReplace.Value <- true; recomputeMatches state; focusFind state)
            Ui.menuItemShortcut "Transform" "Ctrl+E" (fun () -> state.Transform.IsOpen.Value <- true; focusTransform state)
            Ui.menuSep
            Ui.menuItemShortcut "Select All" "Ctrl+A" (fun () ->
                let doc = state.Doc.Peek()
                let ml = Rope.totalLines doc - 1
                let lc = (Rope.lineEndOffset ml doc) - (Rope.lineStartOffset ml doc)
                state.Selection.Value <- { Anchor = { Line = 0; Col = 0 }; Focus = { Line = ml; Col = lc } }; resetCaret ()) ] } ]

let private toolbar (state: EditorState) : Element =
    heightBox 36.0
        (padXY Ui.pad 0.0
            (rowA MStart CCenter Ui.gap
                [ textf 13.0 Ui.P.text false (fileLabel state)
                  expanded 1 (Ui.blank ())
                  Ui.btn "Undo" (fun () -> undo state)
                  Ui.btn "Redo" (fun () -> redo state)
                  Ui.btn "Find" (fun () -> state.Find.IsOpen.Value <- true; state.Find.ShowReplace.Value <- false; recomputeMatches state; focusFind state)
                  Ui.btn "Transform" (fun () -> state.Transform.IsOpen.Value <- true; focusTransform state)
                  Ui.btnPrimary "Save" (fun () -> saveFile state) ]))

let private fieldBox (w: float) (child: Element) : Element =
    sizedBox w 27.0 (Ui.well (padXY 8.0 5.0 child))

let private findBar (state: EditorState) : Element =
    let fs = state.Find
    padXY Ui.pad 6.0
        (columnA MStart CStretch 5.0
            [ rowA MStart CCenter 6.0
                [ fieldBox 240.0 (Wisp.Widgets.textInputId fs.FindFocusId fs.FindText "Find" (findOnKey state))
                  Ui.iconBtn Ui.Glyph.up (fun () -> findPrev state)
                  Ui.iconBtn Ui.Glyph.down (fun () -> findNext state)
                  sizedBox 92.0 16.0 (textf 11.5 Ui.P.dim false (fun () ->
                      let m = fs.Matches.Value
                      let cur = fs.CurrentMatch.Value
                      if m.IsEmpty then "No results" else sprintf "%d of %d" (cur + 1) m.Length))
                  expanded 1 (Ui.blank ())
                  Ui.btnSm "Close" (fun () -> fs.IsOpen.Value <- false; Focus.blur ()) ]
              dyn (fun () -> fs.ShowReplace.Value)
                  (fun () ->
                      if fs.ShowReplace.Peek() then
                          rowA MStart CCenter 6.0
                              [ fieldBox 240.0 (Wisp.Widgets.textInputId fs.ReplaceFocusId fs.ReplaceText "Replace" (replaceOnKey state))
                                Ui.btnSm "Replace" (fun () -> replaceCurrent state)
                                Ui.btnSm "Replace All" (fun () -> replaceAll state) ]
                      else Ui.blank ()) ])

let private transformBar (state: EditorState) : Element =
    let ts = state.Transform
    padXY Ui.pad 6.0
        (columnA MStart CStretch 5.0
            [ rowA MStart CCenter 6.0
                [ Ui.labelDim "Transform"
                  expanded 1 (Ui.well (padXY 8.0 5.0 (Wisp.Widgets.textInputId ts.FocusId ts.InputText "e.g.  upper  /  sort  /  s/foo/bar/" (transformOnKey state))))
                  Ui.btnSm "Run" (fun () -> runTextTransform state (ts.InputText.Peek()))
                  Ui.btnSm "Close" (fun () -> ts.IsOpen.Value <- false; Focus.blur ()) ]
              dyn (fun () -> ts.ErrorMsg.Value.IsSome)
                  (fun () -> match ts.ErrorMsg.Peek() with Some m -> text 11.5 Colors.errorText m | None -> Ui.blank ()) ])

let private statusBar (state: EditorState) : Element =
    heightBox 24.0
        (padXY Ui.pad 0.0
            (rowA MStart CCenter Ui.pad
                [ textf 12.0 Ui.P.dim false (fun () -> let p = state.Selection.Value.Focus in sprintf "Ln %d, Col %d" (p.Line + 1) (p.Col + 1))
                  expanded 1 (Ui.blank ())
                  (match state.Lang with
                   | Some lang ->
                       textf 12.0 Colors.errorText false (fun () ->
                           let d = lang.Checker.Diagnostics.Value
                           let e = d |> Array.filter (fun x -> x.Severity = FSharpDiagnosticSeverity.Error) |> Array.length
                           let w = d |> Array.filter (fun x -> x.Severity = FSharpDiagnosticSeverity.Warning) |> Array.length
                           if e > 0 || w > 0 then sprintf "%d errors · %d warnings   " e w else "")
                   | None -> Ui.blank ())
                  textf 12.0 Ui.P.dim false (fileLabel state) ]))

// ── editor area (gutter + dark code surface) ────────────
let private editorArea (state: EditorState) : Element =
    let gw = gutterWidth (state.Doc.Peek())
    let code =
        pointerRegion (fun kind lx ly -> handlePointer state kind lx ly)
            (canvasFill (fun x y w h ->
                viewportH <- h
                FillRect(rect x y w h, Colors.editorBg)
                :: [ Group(Matrix3x2.translate x y, 1.0, drawEditor state w h) ]))
    code.OnScroll <- Some(fun dy ->
        let contentH = float (Rope.totalLines (state.Doc.Peek())) * lh ()
        let maxScroll = max 0.0 (contentH - viewportH)
        state.ScrollY.Value <- max 0.0 (min maxScroll (state.ScrollY.Peek() - dy)))
    rowA MStart CStretch 0.0
        [ fixedWidth gw
            (canvasFill (fun x y w h -> FillRect(rect x y w h, Colors.gutterBg) :: [ Group(Matrix3x2.translate x y, 1.0, drawGutter state gw w h) ]))
          expanded 1 code ]

// ── main view ───────────────────────────────────────────
let view (state: EditorState) : Element =
    // Recompute find matches when the query or doc changes while the find bar is open.
    effect (fun () ->
        state.Find.FindText.Value |> ignore
        state.Doc.Value |> ignore
        if state.Find.IsOpen.Peek() then recomputeMatches state) |> ignore
    stack [
        Ui.windowSurface
            (columnA MStart CStretch 0.0
                [ Ui.frostPane 190 (Ui.menuBar menuOpenSig (buildMenus state))
                  Ui.divider ()
                  Ui.frostPane 182 (toolbar state)
                  Ui.divider ()
                  dyn (fun () -> state.Find.IsOpen.Value) (fun () -> if state.Find.IsOpen.Peek() then Ui.frostPane 196 (findBar state) else Ui.blank ())
                  dyn (fun () -> state.Transform.IsOpen.Value) (fun () -> if state.Transform.IsOpen.Peek() then Ui.frostPane 196 (transformBar state) else Ui.blank ())
                  expanded 1 (editorArea state)
                  Ui.divider ()
                  Ui.frostPane 196 (statusBar state) ])
        Ui.menuOverlay menuOpenSig (buildMenus state)
    ]
