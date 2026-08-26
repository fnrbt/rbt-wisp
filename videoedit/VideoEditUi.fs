module VideoEdit.EditorUi

// The video editor UI, rebuilt on Wisp + the atrium theme (not a port — the layout is reworked).
// Old: chat at 40% with the timeline crammed into the right 60%. New: a conventional NLE shell —
// a fixed chat rail + a large preview on top, a FULL-WIDTH timeline below, and a status bar. The
// preview screen and timeline track-well stay dark (media surfaces); the chrome is atrium glass.

open System
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open VideoEdit
open VideoEdit.TimelineView

module Ui = Wisp.Atrium

type Msg = { Role: string; Body: string; Diff: string option }

/// Everything the view binds to. Created by the host (which also drives the playback timer).
type VState =
    { Cfg: RenderConfig
      Clip: Clip
      Total: float
      Geom: Frame
      DocPath: string
      SourceLines: string[]
      TlRoot: TItem
      BackendName: string
      Pw: int
      Ph: int
      RenderFrame: float -> Framebuffer
      ResPresets: (string * (int * int))[]
      FpsPresets: (string * int)[]
      QualPresets: (string * (int * string))[]
      DoRender: VState -> unit
      mutable TogglePlay: unit -> unit
      // reactive state
      Collapsed: Signal<Set<string>>
      Playhead: Signal<float>
      Playing: Signal<bool>
      Zoom: Signal<float>
      Pan: Signal<float>
      Tab: Signal<int>
      Input: Signal<string>
      Messages: RefSignal<Msg list>
      ChatScroll: Signal<float>
      SrcScroll: Signal<float>
      Dialog: Signal<bool>
      DRes: Signal<int>
      DFps: Signal<int>
      DQual: Signal<int>
      RenderMsg: Signal<string>
      Rendering: Signal<bool>
      MenuOpen: Signal<int>
      // scratch for timeline hit-testing / drag (no repaint needed)
      mutable LastTimelineW: float
      Dragging: Signal<int>
      DragLastX: Signal<float> }

let private sendChat (state: VState) =
    let t = state.Input.Peek().Trim()
    if t <> "" then
        state.Messages.Value <-
            state.Messages.Peek()
            @ [ { Role = "you"; Body = t; Diff = None }
                { Role = "assistant"; Body = "(AI isn't connected yet — this is the editor shell.)"; Diff = None } ]
        state.Input.Value <- ""

// ── dark media-surface colours (the preview + timeline well) ──
module C =
    let screen   = Color.rgb 14uy 14uy 16uy
    let well     = Color.rgb 24uy 26uy 30uy
    let rulerBg  = Color.rgb 30uy 32uy 37uy
    let tick     = Color.rgb 120uy 126uy 136uy
    let rowText  = Color.rgb 210uy 214uy 222uy
    let rowDim   = Color.rgb 138uy 144uy 154uy
    let lane     = Color.rgb 30uy 33uy 38uy
    let playhead = Color.rgb 236uy 237uy 241uy
    let diffText = Color.rgb 150uy 162uy 176uy
    let srcText  = Color.rgb 198uy 202uy 210uy
    let kind (k: TKind) : Color =
        match k with
        | KFootage -> Color.rgb 78uy 104uy 150uy
        | KGraphic -> Color.rgb 150uy 120uy 88uy
        | KAudio   -> Color.rgb 80uy 150uy 138uy
        | KBg      -> Color.rgb 92uy 96uy 108uy
        | KSection -> Color.rgb 132uy 110uy 150uy
        | KSeq | KLayer -> Color.rgba 150uy 158uy 172uy 150uy
        | _ -> Color.rgb 96uy 100uy 110uy

let private fMono = Text.loadFontFile "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
let private monoText size col x y (s: string) = DrawGlyphs(vec2 x y, Text.layout fMono size s, Solid col)
let private fmt (t: float) = let s = int t in sprintf "%d:%02d" (s / 60) (s % 60)

// ── timeline geometry (shared by draw + hit-test) ──
let private gutterW = 184.0
let private transportH = 32.0
let private rulerH = 20.0
let private rowH = 24.0
let private rowsTop = transportH + rulerH
let private fitZoom (state: VState) (w: float) = if state.Total > 0.0 then (w - gutterW) / state.Total * 0.97 else 100.0
let private xOfT (state: VState) (t: float) = gutterW + (t - state.Pan.Peek()) * state.Zoom.Peek()
let private tOfX (state: VState) (x: float) = state.Pan.Peek() + (x - gutterW) / state.Zoom.Peek()
let private playBtn = (6.0, 6.0, 20.0, 20.0)   // x,y,w,h within the transport strip

// ── timeline drawing (local coords; the canvas wraps it in a translate) ──
let private drawTimeline (state: VState) (w: float) (h: float) : Cmd list =
    if state.Zoom.Peek() <= 0.0 then state.Zoom.Value <- fitZoom state w
    let zoom = state.Zoom.Peek()
    let pan = state.Pan.Peek()
    let playhead = state.Playhead.Peek()
    let collapsed = state.Collapsed.Peek()
    let rows = TimelineView.flatten collapsed state.TlRoot
    let trackClip = rectPath (rect gutterW rowsTop (w - gutterW) (h - rowsTop))
    let cmds = ResizeArray<Cmd>()

    // well + lanes background
    cmds.Add(FillRect(rect 0.0 0.0 w h, C.well))
    // transport strip (atrium control bar)
    cmds.AddRange(Ui.face Ui.theme Ui.Panel 0.0 0.0 w transportH 0.0)
    let (pbx, pby, pbw, pbh) = playBtn
    cmds.AddRange(Ui.face Ui.theme Ui.Control pbx pby pbw pbh Ui.radius)
    let gx, gy = pbx + 6.0, pby + 5.0
    if state.Playing.Peek() then
        cmds.Add(FillRect(rect gx gy 3.0 10.0, Ui.P.text)); cmds.Add(FillRect(rect (gx + 5.0) gy 3.0 10.0, Ui.P.text))
    else
        cmds.Add(FillTri(vec2 gx gy, vec2 gx (gy + 10.0), vec2 (gx + 9.0) (gy + 5.0), Ui.P.text))
    cmds.Add(monoText 11.5 Ui.P.text (pbx + pbw + 12.0) (pby + 14.0) (sprintf "%s / %s" (fmt playhead) (fmt state.Total)))
    cmds.Add(monoText 11.0 Ui.P.mute (w - 120.0) (pby + 14.0) (sprintf "%s · %d×%d" state.BackendName state.Pw state.Ph))

    // ruler
    cmds.Add(FillRect(rect gutterW transportH (w - gutterW) rulerH, C.rulerBg))
    cmds.Add(monoText 10.0 C.rowDim 10.0 (transportH + 14.0) "TIMELINE")
    let interval = [ 0.5; 1.0; 2.0; 5.0; 10.0; 15.0; 30.0; 60.0 ] |> List.tryFind (fun s -> s * zoom >= 80.0) |> Option.defaultValue 120.0
    let t0 = floor (pan / interval) * interval
    let rulerCmds =
        [ for k in 0 .. 200 do
            let t = t0 + float k * interval
            let x = xOfT state t
            if x >= gutterW && x <= w && t >= 0.0 then
                yield FillRect(rect x transportH 1.0 rulerH, Color.rgba 255uy 255uy 255uy 18uy)
                yield monoText 10.0 C.tick (x + 5.0) (transportH + 14.0) (fmt t) ]
    cmds.Add(Cmd.Clip(rectPath (rect gutterW transportH (w - gutterW) rulerH), NonZero, rulerCmds))

    // rows (gutter tree + track bars)
    let rowCmds =
        [ for i, row in List.indexed rows do
            let y = rowsTop + float i * rowH
            if y + rowH <= h && y >= rowsTop then
                let it = row.Item
                // lane stripe
                if i % 2 = 1 then yield FillRect(rect gutterW y (w - gutterW) rowH, C.lane)
                // disclosure triangle + label (gutter)
                let indentX = 10.0 + float row.Depth * 13.0
                let cy = y + rowH / 2.0
                if row.HasChildren then
                    if Set.contains row.Path collapsed then yield FillTri(vec2 indentX (cy - 4.0), vec2 indentX (cy + 4.0), vec2 (indentX + 6.0) cy, C.rowDim)
                    else yield FillTri(vec2 (indentX - 1.0) (cy - 2.0), vec2 (indentX + 7.0) (cy - 2.0), vec2 (indentX + 3.0) (cy + 4.0), C.rowDim)
                let labCol = match it.Kind with KSeq | KLayer -> C.rowDim | _ -> C.rowText
                yield monoText 11.5 labCol (indentX + 14.0) (y + rowH - 7.0) it.Label
                // clip bar (track), clipped to the track area
                let bx = xOfT state (float it.Start)
                let bw = max 2.0 (float it.Dur * zoom)
                let bar =
                    match it.Kind with
                    | KSeq | KLayer ->
                        [ StrokeRoundedRect(rect bx (y + 4.0) bw (rowH - 8.0), 3.0<px>, { Width = 1.0<px>; Cap = Butt; Join = Miter; Paint = Solid(C.kind it.Kind); DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }) ]
                    | _ ->
                        [ FillRoundedRect(rect bx (y + 3.0) bw (rowH - 6.0), 3.0<px>, C.kind it.Kind)
                          FillRect(rect (bx + 1.0) (y + 3.0) (max 0.0 (bw - 2.0)) 1.0, Color.rgba 255uy 255uy 255uy 26uy) ]
                        @ (if bw > 46.0 then [ monoText 11.0 (Color.rgb 224uy 228uy 234uy) (bx + 8.0) (y + rowH - 7.0) it.Label ] else [])
                yield Cmd.Clip(trackClip, NonZero, bar) ]
    cmds.Add(AntiAlias(4, rowCmds))

    // playhead
    let phx = xOfT state playhead
    if phx >= gutterW && phx <= w then
        cmds.Add(Cmd.Clip(rectPath (rect gutterW transportH (w - gutterW) (h - transportH)), NonZero, [ FillRect(rect (phx - 1.0) transportH 2.0 (h - transportH), C.playhead) ]))
    // gutter separator
    cmds.Add(FillRect(rect gutterW 0.0 1.0 h, Color.rgba 0uy 0uy 0uy 90uy))
    List.ofSeq cmds

let private timeline (state: VState) : Element =
    let el =
        pointerRegion (fun kind lx ly ->
            let w = state.LastTimelineW
            match kind with
            | Down ->
                let (pbx, pby, pbw, pbh) = playBtn
                if lx >= pbx && lx <= pbx + pbw && ly >= pby && ly <= pby + pbh then
                    state.TogglePlay ()
                elif lx < gutterW && ly >= rowsTop then
                    let i = int ((ly - rowsTop) / rowH)
                    let rows = TimelineView.flatten (state.Collapsed.Peek()) state.TlRoot
                    if i >= 0 && i < rows.Length && rows.[i].HasChildren then
                        let p = rows.[i].Path
                        state.Collapsed.Value <- (if Set.contains p (state.Collapsed.Peek()) then Set.remove p (state.Collapsed.Peek()) else Set.add p (state.Collapsed.Peek()))
                elif lx >= gutterW then
                    state.Dragging.Value <- (if ly < rowsTop then 1 else 2)   // 1 = pan (ruler), 2 = scrub
                    state.DragLastX.Value <- lx
                    if ly >= rowsTop then state.Playhead.Value <- max 0.0 (min (state.Total - 0.001) (tOfX state lx))
            | Move ->
                match state.Dragging.Peek() with
                | 1 -> state.Pan.Value <- max 0.0 (state.Pan.Peek() - (lx - state.DragLastX.Peek()) / state.Zoom.Peek()); state.DragLastX.Value <- lx
                | 2 -> state.Playhead.Value <- max 0.0 (min (state.Total - 0.001) (tOfX state lx))
                | _ -> ()
            | Up -> state.Dragging.Value <- 0)
            (canvasFill (fun x y w h ->
                state.LastTimelineW <- w
                [ Group(Matrix3x2.translate x y, 1.0, drawTimeline state w h) ]))
    el.OnScroll <- Some(fun dy ->
        if state.Zoom.Peek() <= 0.0 then state.Zoom.Value <- fitZoom state state.LastTimelineW
        // anchor at the left visible edge (Wisp's scroll callback carries no cursor x)
        let tAt = state.Pan.Peek()
        state.Zoom.Value <- max 2.0 (min 8000.0 (state.Zoom.Peek() * (1.1 ** (if dy > 0.0 then 1.0 else -1.0))))
        state.Pan.Value <- max 0.0 tAt)
    el

// ── preview (dark screen + the rendered video frame, letterboxed) ──
let private preview (state: VState) : Element =
    canvasFill (fun x y w h ->
        let bg = [ FillRect(rect x y w h, C.screen) ]
        if state.Tab.Peek() = 0 then
            let fb = state.RenderFrame (state.Playhead.Value)
            let scale = min (w / float state.Pw) (h / float state.Ph)
            let dw, dh = float state.Pw * scale, float state.Ph * scale
            let dx, dy = x + (w - dw) / 2.0, y + (h - dh) / 2.0
            bg @ [ DrawImage(fb, rect 0.0 0.0 (float state.Pw) (float state.Ph), rect dx dy dw dh, true) ]
        else bg)

let private sourceView (state: VState) : Element =
    let el =
        canvasFill (fun x y w h ->
            let lineH = 16.0
            let scroll = state.SrcScroll.Value
            let lines =
                [ let mutable yy = y + 18.0 - scroll
                  for ln in state.SourceLines do
                      if yy > y - lineH && yy < y + h then yield monoText 12.0 C.srcText (x + 16.0) yy (ln.TrimEnd())
                      yy <- yy + lineH ]
            FillRect(rect x y w h, C.well) :: [ Cmd.Clip(rectPath (rect x y w h), NonZero, [ AntiAlias(4, lines) ]) ])
    el.OnScroll <- Some(fun dy -> state.SrcScroll.Value <- max 0.0 (state.SrcScroll.Peek() - dy))
    el

// ── preview pane: tab bar + content ──
let private tabBtn (state: VState) (i: int) (label: string) : Element =
    clickable (fun () -> state.Tab.Value <- i)
        (Ui.surfaceBox
            (fun x y w h ->
                if state.Tab.Peek() = i then Ui.face Ui.theme Ui.Control x y w h Ui.radius
                else [])
            (padXY 14.0 5.0 (textf 12.5 (if state.Tab.Peek() = i then Ui.P.text else Ui.P.dim) false (fun () -> label))))

let private previewPane (state: VState) : Element =
    columnA MStart CStretch 0.0
        [ heightBox 32.0 (padXY 8.0 4.0 (rowA MStart CCenter 4.0
            [ dyn (fun () -> state.Tab.Value) (fun () -> tabBtn state 0 "Preview")
              dyn (fun () -> state.Tab.Value) (fun () -> tabBtn state 1 "Source")
              expanded 1 (Ui.blank ())
              textf 11.5 Ui.P.mute false (fun () -> IO.Path.GetFileName state.DocPath) ]))
          Ui.divider ()
          expanded 1 (dyn (fun () -> state.Tab.Value) (fun () -> if state.Tab.Peek() = 0 then preview state else sourceView state)) ]

// ── chat rail ──
let private chatBubble (state: VState) (m: Msg) : Element =
    let isYou = m.Role = "you"
    columnA MStart CStretch 4.0
        [ text 11.0 (if isYou then Ui.P.accent else Ui.P.mute) (if isYou then "You" else "Assistant")
          (if isYou then Ui.surfaceBox (fun x y w h -> Ui.accentCmds x y w h Ui.radius) (padXY 9.0 6.0 (Ui.wrapText 12.5 Ui.P.accentText m.Body))
           else Ui.surfaceBox (fun x y w h -> Ui.controlCmds x y w h Ui.radius) (padXY 9.0 6.0 (Ui.wrapText 12.5 Ui.P.text m.Body)))
          (match m.Diff with
           | Some d -> Ui.well (padXY 9.0 7.0 (Ui.wrapText 11.0 C.diffText d))
           | None -> Ui.blank ()) ]

let private chatRail (state: VState) : Element =
    widthBox 320.0
        (columnA MStart CStretch 0.0
            [ heightBox 32.0 (padXY Ui.pad 0.0 (rowA MStart CCenter 7.0
                [ Ui.statusDot (fun () -> Ui.P.ok); text 12.5 Ui.P.text "Assistant"; expanded 1 (Ui.blank ()); text 11.0 Ui.P.mute "editor" ]))
              Ui.divider ()
              expanded 1 (padding Ui.pad (scrollView state.ChatScroll
                (forEachCol Ui.gap CStretch
                    (fun () -> state.Messages.Value |> List.indexed)
                    (fun (i, _) -> i)
                    (fun (_, m) -> chatBubble state m))))
              Ui.divider ()
              padding Ui.pad (rowA MStart CCenter 6.0
                [ expanded 1 (Ui.textField state.Input "Tell the editor what to change…" (fun () -> sendChat state))
                  Ui.iconBtn Ui.Glyph.send (fun () -> sendChat state) ]) ])

// ── menus ──
let private buildMenus (state: VState) : Ui.Menu list =
    [ { Title = "Render"; Items = [ Ui.menuItemShortcut "Render…" "Ctrl+R" (fun () -> state.Dialog.Value <- true) ] }
      { Title = "View"
        Items =
          [ Ui.menuItemChecked "Preview" (fun () -> state.Tab.Peek() = 0) (fun () -> state.Tab.Value <- 0)
            Ui.menuItemChecked "Source" (fun () -> state.Tab.Peek() = 1) (fun () -> state.Tab.Value <- 1)
            Ui.menuSep
            Ui.menuItem "Fit timeline" (fun () -> state.Zoom.Value <- 0.0; state.Pan.Value <- 0.0)
            Ui.menuItem "Go to start" (fun () -> state.Playhead.Value <- 0.0) ] } ]

// ── render dialog ──
let private dialogRow (label: string) (opts: string[]) (sel: Signal<int>) : Element =
    heightBox 28.0
        (rowA MStart CCenter Ui.gap
            [ sizedBox 96.0 18.0 (Ui.labelDim label)
              Ui.segmented (List.ofArray opts) (fun () -> sel.Peek()) (fun i -> sel.Value <- i) ])

let private renderDialog (state: VState) : Element =
    let outp = "out/" + IO.Path.GetFileNameWithoutExtension state.DocPath + ".mp4"
    Wisp.Widgets.modal (fun () -> state.Dialog.Value <- false)
        (fixedWidth 460.0
            (Ui.surfaceBox (fun x y w h -> Ui.modalCmds x y w h 8.0)
                (padding 20.0
                    (columnA MStart CStretch 14.0
                        [ textBold 15.0 Ui.P.text "Render"
                          Ui.divider ()
                          dialogRow "Resolution" (state.ResPresets |> Array.map fst) state.DRes
                          dialogRow "Frame rate" (state.FpsPresets |> Array.map fst) state.DFps
                          dialogRow "Quality" (state.QualPresets |> Array.map fst) state.DQual
                          rowA MStart CCenter Ui.gap [ sizedBox 96.0 18.0 (Ui.labelDim "Output"); textf 11.5 Ui.P.text false (fun () -> outp) ]
                          textf 11.5 (Ui.P.accent) false (fun () -> state.RenderMsg.Value)
                          rowA MEnd CCenter Ui.gap
                              [ Ui.btn "Cancel" (fun () -> state.Dialog.Value <- false)
                                Ui.btnPrimary "Render" (fun () -> state.DoRender state) ] ]))))

// ── status bar ──
let private statusBar (state: VState) : Element =
    heightBox 24.0
        (padXY Ui.pad 0.0
            (rowA MStart CCenter Ui.pad
                [ textf 12.0 Ui.P.dim false (fun () -> IO.Path.GetFileName state.DocPath)
                  textf 12.0 Ui.P.dim false (fun () -> sprintf "%s · %d×%d · %dfps" state.BackendName state.Pw state.Ph state.Cfg.Fps)
                  expanded 1 (Ui.blank ())
                  textf 12.0 Ui.P.dim false (fun () -> sprintf "%s / %s" (fmt (state.Playhead.Value)) (fmt state.Total)) ]))

// ── root ──
let view (state: VState) : Element =
    stack
        [ Ui.windowSurface
            (columnA MStart CStretch 0.0
                [ Ui.surfaceBox (fun x y w h -> Ui.face Ui.theme Ui.Panel x y w h 0.0) (Ui.menuBar state.MenuOpen (buildMenus state))
                  Ui.divider ()
                  expanded 3
                      (rowA MStart CStretch 0.0
                          [ Ui.surfaceBox (fun x y w h -> Ui.face Ui.theme Ui.Panel x y w h 0.0) (chatRail state)
                            Ui.vdivider ()
                            expanded 1 (previewPane state) ])
                  Ui.divider ()
                  heightBox 280.0 (timeline state)
                  Ui.divider ()
                  Ui.surfaceBox (fun x y w h -> Ui.face Ui.theme Ui.Panel x y w h 0.0) (statusBar state) ])
          Ui.menuOverlay state.MenuOpen (buildMenus state)
          show (fun () -> state.Dialog.Value) (fun () -> renderDialog state) ]
