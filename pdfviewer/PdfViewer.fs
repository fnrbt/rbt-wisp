module PdfViewer

// A PDF viewer, ported from the Composit.Ui original to Wisp — translating idioms rather than
// transliterating: Composit's per-frame `dynamic` rebuild becomes Wisp fine-grained reactivity
// (`dyn` for structure, `textf`/`backgroundf` for properties, ephemeral overlays drawn in `canvasAt`
// paint reading signals); `scrollWith` → `scrollArea`; the pulldown → a Wisp hover-follow menu bar;
// `Focus`/`KeyHandler`/`TextInput` → Wisp's focus + `textInputId`. The UI-agnostic page render core
// comes from Rbt.Pdf.Render.

open System
open Rbt.Pdf
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Widgets
open Rbt.Pdf.Render.Render

// Skin the viewer with the shared atrium chrome (same theme system as the image editor; switch with
// WISP_THEME=graphite). `Ui.*` = `Wisp.Atrium.*`.
module Ui = Wisp.Atrium

let inline private px' (v: float) : float<px> = LanguagePrimitives.FloatWithMeasure v
let private stroke (w: float) (color: Color) : StrokeStyle =
    { Width = px' w; Cap = Round; Join = RoundJoin; Paint = Solid color; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }

// ── colours (chrome from the active theme; page + highlight colours are functional) ──
module Colors =
    let toolbarText   = Ui.P.text
    let dimText       = Ui.P.dim
    let pageBg        = Color.rgb 255uy 255uy 255uy          // PDF pages are white
    let canvasBg      = Ui.P.canvasBg                        // theme viewport backdrop
    let pageShadow    = Ui.ca 16 26 44 70
    let selection     = Ui.ca 96 142 232 120                 // accent-family text selection
    let searchHi      = Color.rgba 255uy 213uy 79uy 120uy
    let searchCurrent = Color.rgba 255uy 150uy 0uy 150uy
    let linkUnderline = Ui.ca 96 142 232 110
    let thumbBorder   = Ui.P.accent

// ── page render cache (pure) ────────────────────────────
type PageRenderCache() =
    let cache = System.Collections.Generic.Dictionary<int * float, Cmd list * float * float * CharBox[]>()
    member _.Get(doc, pageNum, scale) =
        let key = (pageNum, scale)
        match cache.TryGetValue key with
        | true, r -> Some r
        | _ -> match renderPage (RenderOptions.native ()) doc pageNum scale with Some r -> cache.[key] <- r; Some r | None -> None

// ── text lines (space heuristics) — pure ────────────────
type TextLine = { Chars: CharBox[]; Y: float; Height: float }

let buildTextLines (charBoxes: CharBox[]) : TextLine[] =
    if charBoxes.Length = 0 then [||]
    else
        let sorted = charBoxes |> Array.sortBy (fun cb -> cb.Y)
        let lines = ResizeArray<ResizeArray<CharBox>>()
        let mutable cur = ResizeArray<CharBox>()
        let mutable lineY = sorted.[0].Y
        let mutable lineH = sorted.[0].H
        cur.Add sorted.[0]
        for i in 1 .. sorted.Length - 1 do
            let cb = sorted.[i]
            if abs (cb.Y - lineY) < lineH * 0.5 then cur.Add cb; lineH <- max lineH cb.H
            else lines.Add cur; cur <- ResizeArray<CharBox>(); cur.Add cb; lineY <- cb.Y; lineH <- cb.H
        lines.Add cur
        lines.ToArray()
        |> Array.map (fun lineChars ->
            let sorted = lineChars.ToArray() |> Array.sortBy (fun cb -> cb.X)
            let result = ResizeArray<CharBox>()
            let avgW = if sorted.Length > 0 then (sorted |> Array.sumBy (fun cb -> cb.W)) / float sorted.Length else 1.0
            for i in 0 .. sorted.Length - 1 do
                if i > 0 then
                    let prev = sorted.[i - 1]
                    let gap = sorted.[i].X - (prev.X + prev.W)
                    if gap > avgW * 0.3 then result.Add { Char = " "; X = prev.X + prev.W; Y = prev.Y; W = gap; H = prev.H }
                result.Add sorted.[i]
            let chars = result.ToArray()
            let y = if chars.Length > 0 then chars.[0].Y else 0.0
            let h = if chars.Length > 0 then chars |> Array.map (fun c -> c.H) |> Array.max else 0.0
            { Chars = chars; Y = y; Height = h })

// ── state ───────────────────────────────────────────────
type SearchMatch = { Page: int; LineIdx: int; StartChar: int; EndChar: int }
type SearchState =
    { Active: Signal<bool>; Query: Signal<string>; Matches: Signal<SearchMatch[]>; CurrentMatchIdx: Signal<int>; FocusId: int }

type ViewerState =
    { Doc: PdfDocument
      CurrentPage: Signal<int>
      TotalPages: int
      Scale: Signal<float>
      Outline: Outline.OutlineItem list
      ShowToc: Signal<bool>
      ViewportWidth: Signal<float>
      ViewportHeight: Signal<float>
      RenderCache: PageRenderCache
      TextLines: Signal<TextLine[]>
      SelectionStart: Signal<(int * int) option>
      SelectionEnd: Signal<(int * int) option>
      SelectedText: Signal<string>
      Selecting: Signal<bool>
      DragAnchor: Signal<(float * float) option>
      Search: SearchState
      EditingPage: Signal<bool>
      EditPageText: Signal<string>
      PageJumpFocusId: int
      ContinuousMode: Signal<bool>
      ScrollY: Signal<float>
      ScrollX: Signal<float>
      ShowThumbnails: Signal<bool>
      MenuOpen: Signal<int> }

let private getPageWidth (doc: PdfDocument) (pageNum: int) =
    match Pdf.getPage doc pageNum with
    | Some pageRef ->
        match PageOps.getMediaBox doc (Pdf.deref doc pageRef) with Some (x0, _, x1, _) -> x1 - x0 | None -> 612.0
    | None -> 612.0

let private getPageHeight (doc: PdfDocument) (pageNum: int) =
    match Pdf.getPage doc pageNum with
    | Some pageRef ->
        match PageOps.getMediaBox doc (Pdf.deref doc pageRef) with Some (_, y0, _, y1) -> y1 - y0 | None -> 792.0
    | None -> 792.0

let createState (doc: PdfDocument) : ViewerState =
    { Doc = doc
      CurrentPage = signal 1
      TotalPages = Pdf.numPages doc
      Scale = signal 1.0
      Outline = Outline.extract doc
      ShowToc = signal false
      ViewportWidth = signal 800.0
      ViewportHeight = signal 600.0
      RenderCache = PageRenderCache()
      TextLines = signal [||]
      SelectionStart = signal None
      SelectionEnd = signal None
      SelectedText = signal ""
      Selecting = signal false
      DragAnchor = signal None
      Search = { Active = signal false; Query = signal ""; Matches = signal [||]; CurrentMatchIdx = signal -1; FocusId = Focus.newId () }
      EditingPage = signal false
      EditPageText = signal ""
      PageJumpFocusId = Focus.newId ()
      ContinuousMode = signal false
      ScrollY = signal 0.0
      ScrollX = signal 0.0
      ShowThumbnails = signal false
      MenuOpen = signal -1 }

// ── selection helpers (pure) ────────────────────────────
let private findNearestChar (lines: TextLine[]) (x: float) (y: float) : (int * int) option =
    if lines.Length = 0 then None
    else
        let mutable bestLine = 0
        let mutable bestDist = infinity
        for li in 0 .. lines.Length - 1 do
            let mid = lines.[li].Y + lines.[li].Height / 2.0
            let d = abs (y - mid)
            if d < bestDist then bestDist <- d; bestLine <- li
        let line = lines.[bestLine]
        if line.Chars.Length = 0 then None
        else
            let mutable bestChar = 0
            let mutable bestDx = infinity
            for ci in 0 .. line.Chars.Length - 1 do
                let cb = line.Chars.[ci]
                let d = abs (x - (cb.X + cb.W / 2.0))
                if d < bestDx then bestDx <- d; bestChar <- ci
            Some (bestLine, bestChar)

let private computeSelectedText (lines: TextLine[]) (s: int * int) (e: int * int) : string =
    let (sl, sc) = s
    let (el, ec) = e
    let startLine, startChar, endLine, endChar =
        if sl < el || (sl = el && sc <= ec) then sl, sc, el, ec else el, ec, sl, sc
    let sb = System.Text.StringBuilder()
    for li in startLine .. endLine do
        if li >= 0 && li < lines.Length then
            let line = lines.[li]
            let cStart = if li = startLine then startChar else 0
            let cEnd = if li = endLine then endChar else line.Chars.Length - 1
            for ci in cStart .. cEnd do
                if ci >= 0 && ci < line.Chars.Length then sb.Append line.Chars.[ci].Char |> ignore
            if li < endLine then sb.Append '\n' |> ignore
    sb.ToString()

let private isSelected (sl: int) (sc: int) (el: int) (ec: int) (li: int) (ci: int) : bool =
    let startLine, startChar, endLine, endChar =
        if sl < el || (sl = el && sc <= ec) then sl, sc, el, ec else el, ec, sl, sc
    if li < startLine || li > endLine then false
    elif li = startLine && li = endLine then ci >= startChar && ci <= endChar
    elif li = startLine then ci >= startChar
    elif li = endLine then ci <= endChar
    else true

// ── inline icons (local coords via canvasAt) ────────────
let private arrowLeftIcon c = canvasAt 12.0 12.0 (fun () -> [ StrokePath([ MoveTo(vec2 8.0 2.0); LineTo(vec2 3.0 6.0); LineTo(vec2 8.0 10.0) ], stroke 1.6 c) ])
let private arrowRightIcon c = canvasAt 12.0 12.0 (fun () -> [ StrokePath([ MoveTo(vec2 4.0 2.0); LineTo(vec2 9.0 6.0); LineTo(vec2 4.0 10.0) ], stroke 1.6 c) ])
let private zoomInIcon c = canvasAt 14.0 14.0 (fun () -> [ StrokePath([ MoveTo(vec2 7.0 3.0); LineTo(vec2 7.0 11.0) ], stroke 1.6 c); StrokePath([ MoveTo(vec2 3.0 7.0); LineTo(vec2 11.0 7.0) ], stroke 1.6 c) ])
let private zoomOutIcon c = canvasAt 14.0 14.0 (fun () -> [ StrokePath([ MoveTo(vec2 3.0 7.0); LineTo(vec2 11.0 7.0) ], stroke 1.6 c) ])
let private fitWidthIcon c =
    canvasAt 14.0 14.0 (fun () ->
        [ StrokePath([ MoveTo(vec2 1.0 7.0); LineTo(vec2 13.0 7.0) ], stroke 1.4 c)
          StrokePath([ MoveTo(vec2 1.0 7.0); LineTo(vec2 5.0 4.0) ], stroke 1.4 c)
          StrokePath([ MoveTo(vec2 1.0 7.0); LineTo(vec2 5.0 10.0) ], stroke 1.4 c)
          StrokePath([ MoveTo(vec2 13.0 7.0); LineTo(vec2 9.0 4.0) ], stroke 1.4 c)
          StrokePath([ MoveTo(vec2 13.0 7.0); LineTo(vec2 9.0 10.0) ], stroke 1.4 c) ])
let private fitPageIcon c =
    canvasAt 14.0 14.0 (fun () ->
        [ StrokePath([ MoveTo(vec2 2.0 2.0); LineTo(vec2 12.0 2.0); LineTo(vec2 12.0 12.0); LineTo(vec2 2.0 12.0); Close ], stroke 1.2 c) ])
let private continuousIcon c =
    canvasAt 14.0 14.0 (fun () ->
        [ StrokePath([ MoveTo(vec2 3.0 1.0); LineTo(vec2 11.0 1.0); LineTo(vec2 11.0 6.0); LineTo(vec2 3.0 6.0); Close ], stroke 1.2 c)
          StrokePath([ MoveTo(vec2 3.0 8.0); LineTo(vec2 11.0 8.0); LineTo(vec2 11.0 13.0); LineTo(vec2 3.0 13.0); Close ], stroke 1.2 c) ])

// ── toolbar button (themed hover highlight over the frosted bar) ──
let private toolBtn (icon: Element) (onClick: unit -> unit) : Element =
    let hov = signal false
    hoverable (fun h -> hov.Value <- h)
        (clickable onClick
            (Ui.surfaceBox (fun x y w h -> if hov.Peek() then [ FillRoundedRect(rect x y w h, Ui.radius * 1.0<px>, Ui.P.sel) ] else [])
                (padXY 7.0 5.0 icon)))

// ── helpers ─────────────────────────────────────────────
let private clearSelection (state: ViewerState) =
    batch (fun () ->
        state.SelectionStart.Value <- None
        state.SelectionEnd.Value <- None
        state.SelectedText.Value <- "")

let private goToPage (state: ViewerState) (page: int) =
    if page >= 1 && page <= state.TotalPages then
        batch (fun () ->
            clearSelection state
            state.CurrentPage.Value <- page
            if state.ContinuousMode.Peek() then
                let mutable yOff = 0.0
                let scale = state.Scale.Peek()
                for p in 1 .. page - 1 do yOff <- yOff + getPageHeight state.Doc p * scale + 12.0
                state.ScrollY.Value <- yOff
            else
                state.ScrollX.Value <- 0.0; state.ScrollY.Value <- 0.0)

let private fitToWidth (state: ViewerState) () =
    let newScale = state.ViewportWidth.Peek() / getPageWidth state.Doc (state.CurrentPage.Peek())
    if newScale > 0.1 then clearSelection state; state.Scale.Value <- newScale; state.ScrollX.Value <- 0.0; state.ScrollY.Value <- 0.0

let private fitToPage (state: ViewerState) () =
    let pageW = getPageWidth state.Doc (state.CurrentPage.Peek())
    let pageH = getPageHeight state.Doc (state.CurrentPage.Peek())
    let scale = min (state.ViewportWidth.Peek() / pageW) (state.ViewportHeight.Peek() / pageH)
    if scale > 0.1 then clearSelection state; state.Scale.Value <- scale; state.ScrollX.Value <- 0.0; state.ScrollY.Value <- 0.0

let private zoomBy (state: ViewerState) (d: float) =
    let s = state.Scale.Peek()
    let ns = max 0.25 (min 4.0 (s + d))
    if ns <> s then clearSelection state; state.Scale.Value <- ns

// ── search logic ────────────────────────────────────────
let private findMatchesOnPage (pageNum: int) (query: string) (lines: TextLine[]) : SearchMatch[] =
    if query.Length = 0 then [||]
    else
        let ql = query.ToLowerInvariant()
        [| for li in 0 .. lines.Length - 1 do
            let lineLower = System.String.Concat(lines.[li].Chars |> Array.map (fun cb -> cb.Char)).ToLowerInvariant()
            let mutable pos = 0
            let mutable idx = lineLower.IndexOf(ql, pos)
            while idx >= 0 do
                yield { Page = pageNum; LineIdx = li; StartChar = idx; EndChar = idx + query.Length - 1 }
                pos <- idx + 1
                idx <- if pos < lineLower.Length then lineLower.IndexOf(ql, pos) else -1 |]

let private getPageTextLines (state: ViewerState) (pageNum: int) : TextLine[] =
    match state.RenderCache.Get(state.Doc, pageNum, state.Scale.Peek()) with
    | Some (_, _, _, charBoxes) -> buildTextLines charBoxes
    | None -> [||]

let private searchCurrentPage (state: ViewerState) =
    let query = state.Search.Query.Peek()
    if query.Length = 0 then state.Search.Matches.Value <- [||]; state.Search.CurrentMatchIdx.Value <- -1
    else
        let matches = findMatchesOnPage (state.CurrentPage.Peek()) query (getPageTextLines state (state.CurrentPage.Peek()))
        state.Search.Matches.Value <- matches
        state.Search.CurrentMatchIdx.Value <- if matches.Length > 0 then 0 else -1

let private searchFrom (state: ViewerState) (dir: int) (startPage: int) (selectIdx: SearchMatch[] -> int) : bool =
    let query = state.Search.Query.Peek()
    let mutable found = false
    let mutable p = startPage
    while not found && p >= 1 && p <= state.TotalPages do
        let pm = findMatchesOnPage p query (getPageTextLines state p)
        if pm.Length > 0 then
            goToPage state p
            state.Search.Matches.Value <- pm
            state.Search.CurrentMatchIdx.Value <- selectIdx pm
            found <- true
        p <- p + dir
    found

let private searchNext (state: ViewerState) =
    if state.Search.Query.Peek().Length > 0 then
        let matches = state.Search.Matches.Peek()
        let idx = state.Search.CurrentMatchIdx.Peek()
        if matches.Length > 0 && idx < matches.Length - 1 then state.Search.CurrentMatchIdx.Value <- idx + 1
        else
            let cur = state.CurrentPage.Peek()
            if not (searchFrom state 1 (cur + 1) (fun _ -> 0)) then searchFrom state 1 1 (fun _ -> 0) |> ignore

let private searchPrev (state: ViewerState) =
    if state.Search.Query.Peek().Length > 0 then
        let matches = state.Search.Matches.Peek()
        let idx = state.Search.CurrentMatchIdx.Peek()
        if matches.Length > 0 && idx > 0 then state.Search.CurrentMatchIdx.Value <- idx - 1
        else
            let cur = state.CurrentPage.Peek()
            if not (searchFrom state -1 (cur - 1) (fun pm -> pm.Length - 1)) then searchFrom state -1 state.TotalPages (fun pm -> pm.Length - 1) |> ignore

let private closeSearch (state: ViewerState) =
    batch (fun () ->
        state.Search.Active.Value <- false
        state.Search.Query.Value <- ""
        state.Search.Matches.Value <- [||]
        state.Search.CurrentMatchIdx.Value <- -1)
    Focus.blur ()

let private openSearch (state: ViewerState) =
    state.Search.Active.Value <- true
    Focus.focus state.Search.FocusId state.Search.Query (fun key shift ->
        match key with
        | "Enter" -> (if shift then searchPrev state else searchNext state); true
        | "Escape" -> closeSearch state; true
        | _ -> false)

// ── search bar ──────────────────────────────────────────
let private searchBar (state: ViewerState) : Element =
    show (fun () -> state.Search.Active.Value) (fun () ->
        Ui.frostPane 198
            (padXY 12.0 6.0
                (rowA MStart CCenter 8.0 [
                    Icon.search 14.0 Colors.dimText
                    fixedWidth 220.0
                        (textInputId state.Search.FocusId state.Search.Query "Search..." (fun key shift ->
                            match key with
                            | "Enter" -> (if shift then searchPrev state else searchNext state); true
                            | "Escape" -> closeSearch state; true
                            | _ -> false))
                    textf 11.0 Colors.dimText false (fun () ->
                        let m = state.Search.Matches.Value
                        let idx = state.Search.CurrentMatchIdx.Value
                        if m.Length > 0 then sprintf "%d/%d" (idx + 1) m.Length else "0/0")
                    toolBtn (Icon.chevronUp 12.0 Colors.toolbarText) (fun () -> searchPrev state)
                    toolBtn (Icon.chevronDown 12.0 Colors.toolbarText) (fun () -> searchNext state)
                    toolBtn (Icon.close 12.0 Colors.toolbarText) (fun () -> closeSearch state)
                ])))

// ── menus (Wisp hover-follow menu bar) ──────────────────
let private buildMenus (state: ViewerState) : Ui.Menu list =
    [ { Title = "View"
        Items =
          [ Ui.menuItemShortcut "Zoom In" "+" (fun () -> zoomBy state 0.25)
            Ui.menuItemShortcut "Zoom Out" "-" (fun () -> zoomBy state -0.25)
            Ui.menuItemShortcut "Fit Width" "0" (fitToWidth state)
            Ui.menuItem "Fit Page" (fitToPage state)
            Ui.menuSep
            Ui.menuItemChecked "Continuous" (fun () -> state.ContinuousMode.Peek()) (fun () -> state.ContinuousMode.Value <- not (state.ContinuousMode.Peek()))
            Ui.menuItemChecked "Thumbnails" (fun () -> state.ShowThumbnails.Peek()) (fun () -> state.ShowThumbnails.Value <- not (state.ShowThumbnails.Peek()))
            Ui.menuItemChecked "Contents" (fun () -> state.ShowToc.Peek()) (fun () -> state.ShowToc.Value <- not (state.ShowToc.Peek())) ] }
      { Title = "Go"
        Items =
          [ Ui.menuItemShortcut "Previous Page" "Left" (fun () -> goToPage state (state.CurrentPage.Peek() - 1))
            Ui.menuItemShortcut "Next Page" "Right" (fun () -> goToPage state (state.CurrentPage.Peek() + 1))
            Ui.menuSep
            Ui.menuItemShortcut "Find" "Ctrl+F" (fun () -> openSearch state) ] }]

// ── toolbar ─────────────────────────────────────────────
let private toolbar (state: ViewerState) (filename: string) : Element =
    heightBox 40.0
        (padXY 12.0 0.0
            (rowA MSpaceBetween CCenter 0.0 [
                    text 12.0 Colors.dimText filename
                    rowA MCenter CCenter 8.0 [
                        toolBtn (arrowLeftIcon Colors.toolbarText) (fun () -> goToPage state (state.CurrentPage.Peek() - 1))
                        dyn (fun () -> state.EditingPage.Value) (fun () ->
                            if state.EditingPage.Peek() then
                                fixedWidth 52.0
                                    (textInputId state.PageJumpFocusId state.EditPageText "" (fun key _ ->
                                        match key with
                                        | "Enter" -> (match Int32.TryParse(state.EditPageText.Peek()) with true, pg -> goToPage state pg | _ -> ()); state.EditingPage.Value <- false; true
                                        | "Escape" -> state.EditingPage.Value <- false; true
                                        | k when k.Length = 1 && k >= "0" && k <= "9" -> false
                                        | k when k.Length = 1 -> true
                                        | _ -> false))
                            else
                                clickable (fun () ->
                                    state.EditPageText.Value <- string (state.CurrentPage.Peek())
                                    state.EditingPage.Value <- true
                                    Focus.focus state.PageJumpFocusId state.EditPageText (fun _ _ -> false))
                                    (textf 12.0 Colors.toolbarText false (fun () -> sprintf "Page %d / %d" state.CurrentPage.Value state.TotalPages)))
                        toolBtn (arrowRightIcon Colors.toolbarText) (fun () -> goToPage state (state.CurrentPage.Peek() + 1))
                    ]
                    rowA MEnd CCenter 8.0 [
                        toolBtn (Icon.search 14.0 Colors.toolbarText) (fun () -> if state.Search.Active.Peek() then closeSearch state else openSearch state)
                        toolBtn (continuousIcon Colors.toolbarText) (fun () -> state.ContinuousMode.Value <- not (state.ContinuousMode.Peek()))
                        toolBtn (Icon.grid 14.0 Colors.toolbarText) (fun () -> state.ShowThumbnails.Value <- not (state.ShowThumbnails.Peek()))
                        toolBtn (zoomOutIcon Colors.toolbarText) (fun () -> zoomBy state -0.25)
                        toolBtn (fitWidthIcon Colors.toolbarText) (fitToWidth state)
                        toolBtn (fitPageIcon Colors.toolbarText) (fitToPage state)
                        textf 12.0 Colors.toolbarText false (fun () -> sprintf "%d%%" (int (state.Scale.Value * 100.0)))
                        toolBtn (zoomInIcon Colors.toolbarText) (fun () -> zoomBy state 0.25)
                    ]
                ]))

// ── ToC sidebar ─────────────────────────────────────────
let rec private tocItem (state: ViewerState) (item: Outline.OutlineItem) (depth: int) : Element =
    let indent = float depth * 16.0
    let self =
        clickable (fun () -> match item.Page with Some p -> goToPage state p | None -> ())
            (padXY (8.0 + indent) 4.0
                (textf 11.0 Colors.toolbarText false (fun () ->
                    // active colour can't change the (already-styled) text reactively here; keep title.
                    item.Title)))
    column (self :: (item.Children |> List.map (fun c -> tocItem state c (depth + 1))))

let private tocSidebar (state: ViewerState) : Element =
    show (fun () -> state.ShowToc.Value && state.Outline.Length > 0) (fun () ->
        fixedWidth 220.0
            (Ui.frostPane 156
                (Ui.fillBox (fun _ _ _ _ -> [])
                    (scrollView (signal 0.0)
                        (padXY 0.0 8.0 (columnA MStart CStretch 0.0 [ Ui.sectionLabel "  Contents"; column (state.Outline |> List.map (fun item -> tocItem state item 0)) ]))))))

// ── links ───────────────────────────────────────────────
let private extractPageLinks (state: ViewerState) (pageNum: int) (scale: float) (rawPageH: float) =
    match Pdf.getPage state.Doc pageNum with
    | Some pageRef ->
        match Pdf.dictGet state.Doc "Annots" (Pdf.deref state.Doc pageRef) with
        | Some (PdfArray annots) ->
            [ for annot in annots do
                let a = Pdf.deref state.Doc annot
                match Pdf.dictGet state.Doc "Subtype" a with
                | Some (PdfName "Link") ->
                    match Pdf.dictGet state.Doc "Rect" a with
                    | Some (PdfArray [ rx0; ry0; rx1; ry1 ]) ->
                        let asFloat = function PdfInt n -> float n | PdfReal f -> f | _ -> 0.0
                        let x0, y0, x1, y1 = asFloat rx0, asFloat ry0, asFloat rx1, asFloat ry1
                        let action =
                            match Pdf.dictGet state.Doc "A" a with
                            | Some act ->
                                let actObj = Pdf.deref state.Doc act
                                match Pdf.dictGet state.Doc "S" actObj with
                                | Some (PdfName "URI") -> (match Pdf.dictGet state.Doc "URI" actObj with Some (PdfString d) -> Some(System.Text.Encoding.UTF8.GetString d) | _ -> None)
                                | Some (PdfName "GoTo") -> (match Pdf.dictGet state.Doc "D" actObj with Some dest -> Outline.resolveDestPage state.Doc dest |> Option.map (sprintf "goto:%d") | None -> None)
                                | _ -> None
                            | None -> (match Pdf.dictGet state.Doc "Dest" a with Some dest -> Outline.resolveDestPage state.Doc dest |> Option.map (sprintf "goto:%d") | None -> None)
                        match action with Some act -> yield (x0 * scale, (rawPageH - y1) * scale, (x1 - x0) * scale, (y1 - y0) * scale, act) | None -> ()
                    | _ -> ()
                | _ -> () ]
        | _ -> []
    | None -> []

let private linkOverlays (state: ViewerState) (pageNum: int) (scale: float) (rawPageH: float) : Element list =
    extractPageLinks state pageNum scale rawPageH
    |> List.map (fun (sx, sy, sw, sh, action) ->
        offset sx sy
            (pointerRegion (fun kind _ _ ->
                match kind with
                | Up ->
                    if action.StartsWith "goto:" then (match Int32.TryParse(action.Substring 5) with true, pg -> goToPage state pg | _ -> ())
                    else printfn "URL: %s" action
                | _ -> ())
                (canvasAt sw sh (fun () -> [ FillRect(rect 0.0 (sh - 1.0) sw 1.0, Colors.linkUnderline) ]))))

// ── single-page view ────────────────────────────────────
let private pageWidget (state: ViewerState) : Element =
    dyn (fun () -> (state.CurrentPage.Value, state.Scale.Value)) (fun () ->
        let pageNum = state.CurrentPage.Peek()
        let scale = state.Scale.Peek()
        match state.RenderCache.Get(state.Doc, pageNum, scale) with
        | Some (cmds, w, h, charBoxes) ->
            state.TextLines.Value <- buildTextLines charBoxes
            let rawPageH = getPageHeight state.Doc pageNum
            let pointer (kind: PointerKind) (px: float) (py: float) =
                match kind with
                | Down -> state.DragAnchor.Value <- Some(px, py); state.Selecting.Value <- false; clearSelection state
                | Move ->
                    match state.DragAnchor.Peek() with
                    | Some (ax, ay) ->
                        let tl = state.TextLines.Peek()
                        if not (state.Selecting.Peek()) && sqrt ((px - ax) ** 2.0 + (py - ay) ** 2.0) > 3.0 then
                            match findNearestChar tl ax ay with Some pos -> state.SelectionStart.Value <- Some pos; state.Selecting.Value <- true | None -> ()
                        if state.Selecting.Peek() then
                            match findNearestChar tl px py with
                            | Some pos ->
                                state.SelectionEnd.Value <- Some pos
                                match state.SelectionStart.Peek() with Some s -> state.SelectedText.Value <- computeSelectedText tl s pos | None -> ()
                            | None -> ()
                    | None -> ()
                | Up -> state.DragAnchor.Value <- None; state.Selecting.Value <- false
            pointerRegion pointer
                (stack
                    ([ offset 3.0 3.0 (canvasAt w h (fun () -> [ FillRect(rect 0.0 0.0 w h, Colors.pageShadow) ]))
                       canvasAt w h (fun () ->
                           let tl = state.TextLines.Peek()
                           let selCmds =
                               match state.SelectionStart.Peek(), state.SelectionEnd.Peek() with
                               | Some (sl, sc), Some (el, ec) ->
                                   [ for li in 0 .. tl.Length - 1 do
                                       for ci in 0 .. tl.[li].Chars.Length - 1 do
                                           if isSelected sl sc el ec li ci then
                                               let cb = tl.[li].Chars.[ci]
                                               yield FillRect(rect cb.X cb.Y cb.W cb.H, Colors.selection) ]
                               | _ -> []
                           let searchCmds =
                               let matches = state.Search.Matches.Peek()
                               let curIdx = state.Search.CurrentMatchIdx.Peek()
                               [ for mi in 0 .. matches.Length - 1 do
                                   let m = matches.[mi]
                                   if m.Page = pageNum && m.LineIdx >= 0 && m.LineIdx < tl.Length then
                                       let line = tl.[m.LineIdx]
                                       let color = if mi = curIdx then Colors.searchCurrent else Colors.searchHi
                                       for ci in m.StartChar .. min m.EndChar (line.Chars.Length - 1) do
                                           if ci >= 0 && ci < line.Chars.Length then
                                               let cb = line.Chars.[ci]
                                               yield FillRect(rect cb.X cb.Y cb.W cb.H, color) ]
                           (FillRect(rect 0.0 0.0 w h, Colors.pageBg) :: cmds) @ selCmds @ searchCmds) ]
                     @ linkOverlays state pageNum scale rawPageH))
        | None -> center (text 14.0 Colors.toolbarText "Page not found"))

// ── continuous view ─────────────────────────────────────
let private continuousPageWidget (state: ViewerState) : Element =
    dyn (fun () -> (state.Scale.Value, state.ScrollY.Value)) (fun () ->
        let scale = state.Scale.Peek()
        let gap = 12.0
        let positions = Array.zeroCreate (state.TotalPages + 1)
        let mutable totalH = 0.0
        for p in 1 .. state.TotalPages do
            positions.[p] <- totalH
            totalH <- totalH + getPageHeight state.Doc p * scale + gap
        let vpH = state.ViewportHeight.Peek()
        let scrollY = state.ScrollY.Peek()
        let mutable firstVisible = 1
        let mutable lastVisible = state.TotalPages
        for p in 1 .. state.TotalPages do
            let pageH = getPageHeight state.Doc p * scale
            if positions.[p] + pageH < scrollY - pageH then firstVisible <- p + 1
            if positions.[p] > scrollY + vpH + pageH && lastVisible >= p then lastVisible <- p - 1
        firstVisible <- max 1 (firstVisible - 1)
        lastVisible <- min state.TotalPages (lastVisible + 1)
        let viewMid = scrollY + vpH / 2.0
        let mutable curPage = 1
        for p in 1 .. state.TotalPages do
            if viewMid >= positions.[p] && viewMid < positions.[p] + getPageHeight state.Doc p * scale + gap then curPage <- p
        if curPage <> state.CurrentPage.Peek() then state.CurrentPage.Value <- curPage
        let maxW = [ for p in 1 .. state.TotalPages -> getPageWidth state.Doc p * scale ] |> List.fold max 0.0
        let pages =
            [ for p in firstVisible .. lastVisible do
                let y = positions.[p]
                let pageW = getPageWidth state.Doc p * scale
                let xOff = (maxW - pageW) / 2.0
                match state.RenderCache.Get(state.Doc, p, scale) with
                | Some (cmds, w, h, _) ->
                    yield offset xOff y
                            (stack
                                ([ offset 3.0 3.0 (canvasAt w h (fun () -> [ FillRect(rect 0.0 0.0 w h, Colors.pageShadow) ]))
                                   canvasAt w h (fun () -> FillRect(rect 0.0 0.0 w h, Colors.pageBg) :: cmds) ]
                                 @ linkOverlays state p scale (getPageHeight state.Doc p)))
                | None ->
                    let ph = getPageHeight state.Doc p * scale
                    yield offset xOff y (canvasAt pageW ph (fun () -> [ FillRect(rect 0.0 0.0 pageW ph, Colors.pageBg) ])) ]
        sizedBox maxW totalH (stack pages))

// ── thumbnail sidebar ───────────────────────────────────
let private thumbnailSidebar (state: ViewerState) : Element =
    let thumb (p: int) : Element =
        let inner =
            match state.RenderCache.Get(state.Doc, p, 0.15) with
            | Some (cmds, w, h, _) -> canvasAt w h (fun () -> FillRect(rect 0.0 0.0 w h, Colors.pageBg) :: cmds)
            | None ->
                let tw = getPageWidth state.Doc p * 0.15
                let th = getPageHeight state.Doc p * 0.15
                canvasAt tw th (fun () -> [ FillRect(rect 0.0 0.0 tw th, Colors.pageBg) ])
        clickable (fun () -> goToPage state p)
            (backgroundf (fun () -> if state.CurrentPage.Peek() = p then Colors.thumbBorder else Ui.ca 0 0 0 0)
                (padXY 3.0 3.0 inner))
    show (fun () -> state.ShowThumbnails.Value) (fun () ->
        fixedWidth 140.0
            (Ui.frostPane 150
                (Ui.fillBox (fun _ _ _ _ -> [])
                    (scrollView (signal 0.0)
                        (padXY 8.0 8.0
                            (forEachCol 8.0 CStart (fun () -> [ for p in 1 .. state.TotalPages -> p ]) id thumb))))))

// ── keyboard (global, via Host.keyHandler) ──────────────
let keyHandler (state: ViewerState) (kc: int) (shift: bool) (ctrl: bool) (_alt: bool) =
    match kc with
    | 9 ->                                                    // Escape
        if state.MenuOpen.Peek() >= 0 then state.MenuOpen.Value <- -1
        elif state.Search.Active.Peek() then closeSearch state
    | 21 -> zoomBy state 0.25         // '=' / '+'
    | 20 -> zoomBy state -0.25        // '-'
    | 19 -> fitToWidth state ()       // '0'
    | 113 -> goToPage state (state.CurrentPage.Peek() - 1)   // ArrowLeft
    | 114 -> goToPage state (state.CurrentPage.Peek() + 1)   // ArrowRight
    | 41 when ctrl -> openSearch state                       // Ctrl+F
    | 54 when ctrl -> let t = state.SelectedText.Peek() in (if t.Length > 0 then printfn "%s" t)   // Ctrl+C
    | _ -> ()

// ── main view ───────────────────────────────────────────
let viewWithState (state: ViewerState) (filename: string) : Element =
    let menus = buildMenus state
    // re-search when the query or page changes while the search bar is open
    effect (fun () ->
        state.Search.Query.Value |> ignore
        state.CurrentPage.Value |> ignore
        if state.Search.Active.Peek() then searchCurrentPage state) |> ignore
    stack [
        Ui.windowSurface
            (columnA MStart CStretch 0.0 [
                Ui.frostPane 190 (Ui.menuBar state.MenuOpen menus)
                Ui.divider ()
                Ui.frostPane 182 (toolbar state filename)
                Ui.divider ()
                searchBar state
                expanded 1
                    (rowA MStart CStretch 0.0 [
                        tocSidebar state
                        thumbnailSidebar state
                        expanded 1
                            (onResize (fun w h -> state.ViewportWidth.Value <- w; state.ViewportHeight.Value <- h)
                                (background Colors.canvasBg
                                    (dyn (fun () -> state.ContinuousMode.Value) (fun () ->
                                        if state.ContinuousMode.Peek() then scrollArea state.ScrollX state.ScrollY (continuousPageWidget state)
                                        else scrollArea state.ScrollX state.ScrollY (pageWidget state)))))
                    ])
            ])
        Ui.menuOverlay state.MenuOpen menus
    ]

let view (doc: PdfDocument) (filename: string) : Element =
    let state = createState doc
    Wisp.Host.keyHandler.Value <- keyHandler state
    viewWithState state filename
