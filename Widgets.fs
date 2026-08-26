module Wisp.Widgets

// Base widgets, built on Wisp.Layout. Grown as the editor needs them.

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Theme

let label (s: string) : Element = text FontSize.body Palette.text s
let labelDim (s: string) : Element = text FontSize.body Palette.textDim s
let title (s: string) : Element = textBold FontSize.lg Palette.text s

/// Reactive label bound to a thunk.
let labelf (f: unit -> string) : Element = textf FontSize.body Palette.text false f

/// A button with a pressed-state: `normal`/`down` background; the click fires on release.
let pressable (normal: Color) (down: Color) (radius: float) (onClick: unit -> unit) (child: Element) : Element =
    let pressed = signal false
    pointerRegion
        (fun k _ _ ->
            match k with
            | Down -> pressed.Value <- true
            | Up -> (if pressed.Peek() then onClick ()); pressed.Value <- false
            | Move -> ())
        (roundedBackgroundf radius (fun () -> if pressed.Value then down else normal) child)

let button (lbl: string) (onClick: unit -> unit) : Element =
    pressable Palette.accent Palette.accentDown Radius.md onClick
        (padding Spacing.md (text FontSize.body Palette.accentText lbl))

let buttonf (label: unit -> string) (onClick: unit -> unit) : Element =
    pressable Palette.accent Palette.accentDown Radius.md onClick
        (padding Spacing.md (textf FontSize.body Palette.accentText false label))

/// A panel surface with internal padding.
let panel (child: Element) : Element =
    background Palette.surface (padding Spacing.lg child)

let divider () : Element = hrule 1.0 Palette.border

// ── icons (stroked, in local coords via canvasAt) ───────
module Icon =
    let private stk (w: float) (color: Color) : StrokeStyle =
        { Width = w * 1.0<px>; Cap = Round; Join = RoundJoin; Paint = Solid color; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }
    let private poly pts w color = StrokePath(pts, stk w color)
    let close sz color = canvasAt sz sz (fun () -> let m = sz * 0.28 in [ poly [ MoveTo(vec2 m m); LineTo(vec2 (sz - m) (sz - m)) ] 1.3 color; poly [ MoveTo(vec2 (sz - m) m); LineTo(vec2 m (sz - m)) ] 1.3 color ])
    let check sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.2) (sz * 0.5)); LineTo(vec2 (sz * 0.42) (sz * 0.72)); LineTo(vec2 (sz * 0.8) (sz * 0.28)) ] 1.6 color ])
    let chevronDown sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.25) (sz * 0.35)); LineTo(vec2 (sz * 0.5) (sz * 0.65)); LineTo(vec2 (sz * 0.75) (sz * 0.35)) ] 1.4 color ])
    let chevronUp sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.25) (sz * 0.65)); LineTo(vec2 (sz * 0.5) (sz * 0.35)); LineTo(vec2 (sz * 0.75) (sz * 0.65)) ] 1.4 color ])
    let arrowLeft sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.6) (sz * 0.2)); LineTo(vec2 (sz * 0.28) (sz * 0.5)); LineTo(vec2 (sz * 0.6) (sz * 0.8)) ] 1.6 color ])
    let arrowRight sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.4) (sz * 0.2)); LineTo(vec2 (sz * 0.72) (sz * 0.5)); LineTo(vec2 (sz * 0.4) (sz * 0.8)) ] 1.6 color ])
    let plus sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.5) (sz * 0.22)); LineTo(vec2 (sz * 0.5) (sz * 0.78)) ] 1.6 color; poly [ MoveTo(vec2 (sz * 0.22) (sz * 0.5)); LineTo(vec2 (sz * 0.78) (sz * 0.5)) ] 1.6 color ])
    let minus sz color = canvasAt sz sz (fun () -> [ poly [ MoveTo(vec2 (sz * 0.22) (sz * 0.5)); LineTo(vec2 (sz * 0.78) (sz * 0.5)) ] 1.6 color ])
    let hamburger sz color = canvasAt sz sz (fun () -> let m = sz * 0.22 in let w = sz - 2.0 * m in [ FillRoundedRect(rect m (sz * 0.28) w (sz * 0.08), 1.0<px>, color); FillRoundedRect(rect m (sz * 0.46) w (sz * 0.08), 1.0<px>, color); FillRoundedRect(rect m (sz * 0.64) w (sz * 0.08), 1.0<px>, color) ])
    let grid sz color = canvasAt sz sz (fun () -> let m = sz * 0.22 in let s = (sz - 2.0 * m - sz * 0.08) / 2.0 in let g = sz * 0.08 in [ FillRoundedRect(rect m m s s, 1.0<px>, color); FillRoundedRect(rect (m + s + g) m s s, 1.0<px>, color); FillRoundedRect(rect m (m + s + g) s s, 1.0<px>, color); FillRoundedRect(rect (m + s + g) (m + s + g) s s, 1.0<px>, color) ])
    let search sz color =
        canvasAt sz sz (fun () ->
            let cx, cy, r = sz * 0.42, sz * 0.42, sz * 0.24
            [ StrokePath([ MoveTo(vec2 (cx + r) cy); ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, true, true, vec2 (cx - r) cy); ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, true, true, vec2 (cx + r) cy) ], stk 1.4 color)
              poly [ MoveTo(vec2 (cx + r * 0.7) (cy + r * 0.7)); LineTo(vec2 (sz * 0.78) (sz * 0.78)) ] 1.6 color ])

/// A 16px checkbox bound to a thunk; click calls `onToggle`.
let checkbox (get: unit -> bool) (onToggle: unit -> unit) : Element =
    clickable onToggle
        (canvas 16.0 16.0 (fun x y _ _ ->
            let on = get ()
            let bg = if on then Palette.accent else Palette.surfaceHigh
            [ FillRoundedRect(rect x y 16.0 16.0, 3.0<px>, bg) ]
            @ (if on then
                   [ Line(vec2 (x + 3.5) (y + 8.5), vec2 (x + 6.5) (y + 11.5), Palette.accentText, 2.0<px>)
                     Line(vec2 (x + 6.5) (y + 11.5), vec2 (x + 12.5) (y + 4.5), Palette.accentText, 2.0<px>) ]
               else [])))

/// A horizontal value slider in [lo,hi]; drag updates via `onChange`.
let valueSlider (width: float) (lo: float) (hi: float) (get: unit -> float) (onChange: float -> unit) : Element =
    let knob = 6.0
    let setFrom lx = let t = max 0.0 (min 1.0 ((lx - knob) / (width - 2.0 * knob))) in onChange (lo + t * (hi - lo))
    pointerRegion
        (fun kind lx _ -> match kind with Down | Move -> setFrom lx | Up -> ())
        (canvas width 18.0 (fun x y w h ->
            let v = get ()
            let t = if hi <= lo then 0.0 else max 0.0 (min 1.0 ((v - lo) / (hi - lo)))
            let cy = y + h / 2.0
            let kx = x + knob + t * (w - 2.0 * knob)
            [ FillRoundedRect(rect x (cy - 2.0) w 4.0, 2.0<px>, Palette.surfaceHigh)
              FillRoundedRect(rect x (cy - 2.0) (kx - x) 4.0, 2.0<px>, Palette.accent)
              FillCircle(vec2 kx cy, knob * 1.0<px>, Palette.text) ]))

/// A 36px square tool/toggle button labelled with a short glyph; highlights when `active`.
let toolButton (glyph: string) (active: unit -> bool) (onClick: unit -> unit) : Element =
    clickable onClick
        (canvas 36.0 36.0 (fun x y _ _ ->
            let on = active ()
            let bg = if on then Palette.accent else Palette.surfaceHigh
            let fg = if on then Palette.accentText else Palette.textDim
            let f = Font.bold ()
            let tw = Text.measureWidth f 15.0 glyph
            [ FillRoundedRect(rect x y 36.0 36.0, Radius.md * 1.0<px>, bg)
              DrawGlyphs(vec2 (x + (36.0 - tw) / 2.0) (y + 24.0), Text.layout f 15.0 glyph, Solid fg) ]))

/// A compact value chip that cycles through options on click (poor-man's dropdown).
let selectCycle (get: unit -> string) (onClick: unit -> unit) : Element =
    clickable onClick
        (roundedBackground Radius.sm Palette.surfaceHigh
            (padding Spacing.sm (textf FontSize.sm Palette.text false get)))

/// A single-line text input bound to a string signal, with a key handler (key name + shift →
/// handled). Click to focus; the host routes keys here, falling back to default editing when the
/// handler returns false. Shows a caret while focused.
let textInputId (id: int) (value: Signal<string>) (placeholder: string) (onKey: string -> bool -> bool) : Element =
    let display () =
        let v = value.Value
        let focused = Focus.isFocused id
        if v = "" && not focused then placeholder
        elif focused then v + "|"
        else v
    clickable (fun () -> Focus.focus id value onKey)
        (roundedBackground Radius.sm Palette.surfaceHigh
            (padding Spacing.md (textf FontSize.body Palette.text false display)))

let textInputK (value: Signal<string>) (placeholder: string) (onKey: string -> bool -> bool) : Element =
    textInputId (Focus.newId ()) value placeholder onKey

/// A text input whose Enter submits.
let textInput (value: Signal<string>) (placeholder: string) (onSubmit: unit -> unit) : Element =
    textInputK value placeholder (fun k _ -> if k = "Enter" then onSubmit (); true else false)

// ── menu bar (hover-follow pulldowns) ────────────────────
type MenuItem = { Label: string; Action: unit -> unit; Checked: (unit -> bool) option; Shortcut: string option }
let menuItem (label: string) (action: unit -> unit) = { Label = label; Action = action; Checked = None; Shortcut = None }
let menuItemShortcut (label: string) (shortcut: string) (action: unit -> unit) = { Label = label; Action = action; Checked = None; Shortcut = Some shortcut }
let menuItemChecked (label: string) (isChecked: unit -> bool) (action: unit -> unit) = { Label = label; Action = action; Checked = Some isChecked; Shortcut = None }
let menuSep = { Label = "-"; Action = ignore; Checked = None; Shortcut = None }
type Menu = { Title: string; Items: MenuItem list }
type MenuBarState = { Menus: Menu list; Open: Signal<int>; Widths: float[]; Xoffs: float[]; BarH: float }

let createMenuBar (barH: float) (openSig: Signal<int>) (menus: Menu list) : MenuBarState =
    let font = Font.bold ()
    let widths = menus |> List.map (fun m -> Text.measureWidth font FontSize.body m.Title + 2.0 * Spacing.lg) |> List.toArray
    let xoffs = Array.zeroCreate widths.Length
    let mutable acc = 0.0
    for i in 0 .. widths.Length - 1 do xoffs.[i] <- acc; acc <- acc + widths.[i]
    { Menus = menus; Open = openSig; Widths = widths; Xoffs = xoffs; BarH = barH }

/// The clickable/hover-follow top-level menu titles (place at the top of the window).
let menuBarTriggers (st: MenuBarState) : Element =
    heightBox st.BarH
        (filledBox Palette.surfaceHigh
            (rowA MStart CStretch 0.0
                [ for i in 0 .. st.Menus.Length - 1 ->
                    let m = st.Menus.[i]
                    let hov = signal false
                    hoverable (fun entered -> hov.Value <- entered; if entered && st.Open.Peek() >= 0 then st.Open.Value <- i)
                        (clickable (fun () -> st.Open.Value <- (if st.Open.Peek() = i then -1 else i))
                            (backgroundf (fun () -> if st.Open.Peek() = i then Palette.surface elif hov.Value then Palette.surfaceHover else Palette.surfaceHigh)
                                (sizedBox st.Widths.[i] st.BarH (center (text FontSize.body Palette.text m.Title))))) ]))

let private menuDropdown (st: MenuBarState) (m: Menu) : Element =
    // fixedWidth so the panel doesn't stretch to the full-window overlay, and right-aligned
    // shortcuts have a width to align to.
    let renderItem (it: MenuItem) : Element =
        if it.Label = "-" then padXY 0.0 Spacing.xs (hrule 1.0 Palette.border)
        else
            let hov = signal false
            let lead = (match it.Checked with Some f when f () -> Icon.check 14.0 Palette.accent | _ -> sizedBox 14.0 14.0 empty)
            let trail = (match it.Shortcut with Some s -> text FontSize.sm Palette.textDim s | None -> empty)
            hoverable (fun e -> hov.Value <- e)
                (clickable (fun () -> it.Action (); st.Open.Value <- -1)
                    (backgroundf (fun () -> if hov.Value then Palette.surfaceHover else Palette.surfaceHigh)
                        (padXY Spacing.md 6.0
                            (rowA MStart CCenter Spacing.md [ lead; expanded 1 (text FontSize.body Palette.text it.Label); trail ]))))
    fixedWidth 230.0
        (roundedBackground Radius.md Palette.surfaceHigh
            (padding Spacing.xs (columnA MStart CStretch 1.0 (m.Items |> List.map renderItem))))

/// The open dropdown, as a top-level overlay (place in the root stack so it can paint over content).
let menuBarOverlay (st: MenuBarState) : Element =
    dyn (fun () -> st.Open.Value)
        (fun () ->
            let i = st.Open.Peek()
            if i < 0 then empty
            else
                stack [
                    // full-window invisible catcher: any click outside the dropdown (incl. empty
                    // menu-bar space) closes. Hover-follow still works (no hover handler here).
                    pointerRegion (fun k _ _ -> match k with Down -> st.Open.Value <- -1 | _ -> ()) (fill (Color.rgba 0uy 0uy 0uy 0uy))
                    offset st.Xoffs.[i] st.BarH (menuDropdown st st.Menus.[i])
                ])

/// A modal: full-screen scrim (click outside to close) with a centred card on top.
let modal (onClose: unit -> unit) (card: Element) : Element =
    stack [
        pointerRegion (fun kind _ _ -> match kind with Down -> onClose () | _ -> ()) (fill (Color.rgba 0uy 0uy 0uy 150uy))
        center (pointerRegion (fun _ _ _ -> ()) card)
    ]

/// A histogram strip; `bins` returns 256 normalized bar heights in 0..1.
let histogram (w: float) (h: float) (bins: unit -> float[]) : Element =
    canvas w h (fun x y ww hh ->
        let b = bins ()
        let n = max 1 b.Length
        [ FillRect(rect x y ww hh, Palette.bg) ]
        @ [ for i in 0 .. b.Length - 1 ->
              let bh = max 0.0 (min 1.0 b.[i]) * hh
              FillRect(rect (x + float i / float n * ww) (y + hh - bh) (ww / float n + 1.0) bh, Palette.textDim) ])

/// A draggable curve editor over points in [0,255]². Click a handle to drag it; click empty space
/// to add a point. The bound signal drives an adjustment's `:points` param.
let curveEditor (size: float) (points: Signal<(float * float) list>) : Element =
    let dragging = ref -1
    let clamp v = max 0.0 (min 255.0 v)
    let toData lx ly = clamp (lx / size * 255.0), clamp ((1.0 - ly / size) * 255.0)
    let toPx (dx, dy) = dx / 255.0 * size, (1.0 - dy / 255.0) * size
    pointerRegion
        (fun kind lx ly ->
            let dx, dy = toData lx ly
            match kind with
            | Down ->
                let pts = points.Peek()
                let idx, dist2 =
                    pts |> List.mapi (fun i (px, py) -> let hx, hy = toPx (px, py) in i, (hx - lx) ** 2.0 + (hy - ly) ** 2.0)
                        |> List.sortBy snd |> List.head
                if dist2 < 196.0 then dragging.Value <- idx
                else
                    let np = (pts @ [ dx, dy ]) |> List.sortBy fst
                    points.Value <- np
                    dragging.Value <- List.findIndex (fun (x, _) -> x = dx && true) np
            | Move ->
                if dragging.Value >= 0 then
                    points.Value <- (points.Peek() |> List.mapi (fun i p -> if i = dragging.Value then (dx, dy) else p))
            | Up ->
                dragging.Value <- -1
                points.Value <- (points.Peek() |> List.sortBy fst))
        (canvas size size (fun x y w h ->
            let pts = points.Peek() |> List.sortBy fst
            let bg = [ FillRect(rect x y w h, Palette.bg) ]
            let grid =
                [ for i in 1 .. 3 do
                    let gx = x + float i / 4.0 * w
                    let gy = y + float i / 4.0 * h
                    yield Line(vec2 gx y, vec2 gx (y + h), Palette.border, 1.0<px>)
                    yield Line(vec2 x gy, vec2 (x + w) gy, Palette.border, 1.0<px>) ]
            let px = pts |> List.map (fun (dx, dy) -> let hx, hy = toPx (dx, dy) in vec2 (x + hx) (y + hy))
            let curve = px |> List.pairwise |> List.map (fun (a, b) -> Line(a, b, Palette.accent, 2.0<px>))
            let handles = px |> List.map (fun p -> FillCircle(p, 5.0<px>, Palette.text))
            bg @ grid @ curve @ handles))
