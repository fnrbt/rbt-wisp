module Wisp.Widgets

// Base widgets, built on Wisp.Layout. Grown as the editor needs them.

open Renderer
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

/// A panel surface with internal padding.
let panel (child: Element) : Element =
    background Palette.surface (padding Spacing.lg child)

let divider () : Element = hrule 1.0 Palette.border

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

/// A single-line text input bound to a string signal. Click to focus; the host routes character
/// keys / backspace / Enter (submit) to it. Shows a caret while focused.
let textInput (value: Signal<string>) (placeholder: string) (onSubmit: unit -> unit) : Element =
    let id = Focus.newId ()
    let display () =
        let v = value.Value
        let focused = Focus.isFocused id
        if v = "" && not focused then placeholder
        elif focused then v + "|"
        else v
    let color () = if value.Value = "" && not (Focus.isFocused id) then Palette.textDim else Palette.text
    clickable (fun () -> Focus.focus id value onSubmit)
        (roundedBackground Radius.sm Palette.surfaceHigh
            (padding Spacing.md (textf FontSize.body (color ()) false display)))

// ── menu bar (hover-follow pulldowns) ────────────────────
type MenuItem = { Label: string; Action: unit -> unit }
let menuSep = { Label = "-"; Action = ignore }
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
    // CStart (not CStretch) so the panel sizes to its content width, not the full-window overlay.
    roundedBackground Radius.md Palette.surfaceHigh
        (padding Spacing.xs
            (columnA MStart CStart 1.0
                [ for it in m.Items ->
                    if it.Label = "-" then hrule 1.0 Palette.border
                    else
                        let hov = signal false
                        hoverable (fun e -> hov.Value <- e)
                            (clickable (fun () -> it.Action (); st.Open.Value <- -1)
                                (backgroundf (fun () -> if hov.Value then Palette.surfaceHover else Palette.surfaceHigh)
                                    (padding Spacing.md (sizedBox 150.0 18.0 (text FontSize.body Palette.text it.Label))))) ]))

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
