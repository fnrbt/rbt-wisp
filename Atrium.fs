module Wisp.Atrium

// The shared atrium chrome — the `Theme` record, the `Chrome`/`face` surface painter, the `atrium`
// and `graphite` palettes, the ground wash (GL ShaderFill + LinearGradient fallback) and per-panel
// frost, plus the widgets built on `face` (buttons, slider, checkbox, segmented, toggle, text field,
// menu bar, glyphs…). Originally lifted from wisp/themes/Themes.fs; now the single home both the
// image editor and the PDF viewer skin themselves with. Theme is chosen at launch via WISP_THEME
// (or IMGEDIT_THEME); switching is API-level (components run once, so the palette is captured at build).

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout

// ── chrome family (verbatim) ─────────────────────────────
type Chrome = Flat | Hairline | Soft | Subtle | Bevel | BevelSoft | Etch | Frost

type Theme =
    { Name: string; Blurb: string; Chrome: Chrome
      Bg: Color; Panel: Color; Card: Color; Control: Color; Track: Color; Border: Color; Lt: Color; Dk: Color
      Text: Color; Dim: Color; Mute: Color; Accent: Color; AccentText: Color; Sel: Color; SelText: Color
      Radius: float; PanelRadius: float; BorderW: float; Sheen: bool; TopHi: bool
      Font: float; RowH: float; Pad: float; Gap: float
      // editor-surface tokens (the canvas backdrop + the ground wash poles), so a theme is complete
      CanvasBg: Color; WashBase: Color; WashG1: Color; WashG2: Color }

// ── colour helpers (verbatim) ────────────────────────────
let c r g b : Color = Color.rgb (byte r) (byte g) (byte b)
let ca r g b a : Color = Color.rgba (byte r) (byte g) (byte b) (byte a)
let private rgbF (col: Color) : float32 * float32 * float32 =
    float32 col.R / 255.0f, float32 col.G / 255.0f, float32 col.B / 255.0f
let private mix (a: Color) (b: Color) (t: float) : Color =
    let f (x: byte) (y: byte) = byte (max 0.0 (min 255.0 (float x + (float y - float x) * t)))
    Color.rgba (f a.R b.R) (f a.G b.G) (f a.B b.B) (f a.A b.A)
let private withA (col: Color) (a: int) : Color = { col with A = byte a }
let private lighten col t = mix col (Color.rgb 255uy 255uy 255uy) t
let private darken col t = mix col (Color.rgb 0uy 0uy 0uy) t

// ── geometry helpers (verbatim) ──────────────────────────
let private rpath x y w h : PathSeg list =
    [ MoveTo(vec2 x y); LineTo(vec2 (x + w) y); LineTo(vec2 (x + w) (y + h)); LineTo(vec2 x (y + h)); Close ]
let private strokeS (col: Color) (w: float) : StrokeStyle =
    { Width = w * 1.0<px>; Cap = Round; Join = RoundJoin; Paint = Solid col; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }
let private frame (col: Color) (bw: float) x y w h : Cmd list =
    [ FillRect(rect x y w bw, col); FillRect(rect x (y + h - bw) w bw, col)
      FillRect(rect x y bw h, col); FillRect(rect (x + w - bw) y bw h, col) ]
let private roundRect x y w h r : PathSeg list =
    let r = max 0.0 (min r (min (w / 2.0) (h / 2.0)))
    if r < 0.5 then rpath x y w h
    else
        [ MoveTo(vec2 (x + r) y); LineTo(vec2 (x + w - r) y)
          ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, false, true, vec2 (x + w) (y + r))
          LineTo(vec2 (x + w) (y + h - r))
          ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, false, true, vec2 (x + w - r) (y + h))
          LineTo(vec2 (x + r) (y + h))
          ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, false, true, vec2 x (y + h - r))
          LineTo(vec2 x (y + r))
          ArcTo(r * 1.0<px>, r * 1.0<px>, 0.0, false, true, vec2 (x + r) y); Close ]
let private gradRR x y w h r (top: Color) (bot: Color) : Cmd =
    FillPath(roundRect x y w h r, LinearGradient(vec2 x y, vec2 x (y + h),
                                                 [ { Offset = 0.0; StopColor = top }; { Offset = 1.0; StopColor = bot } ], Pad), NonZero)

// ── the surface painter — verbatim from Themes.fs ────────
type Kind = Panel | Card | Control | Accent | Well | Track | SelRow
let private faceColor (t: Theme) (k: Kind) =
    match k with
    | Panel -> t.Panel | Card -> t.Card | Control -> t.Control
    | Accent -> t.Accent | Well -> t.Track | Track -> t.Track | SelRow -> t.Sel

let face (t: Theme) (k: Kind) (x: float) (y: float) (w: float) (h: float) (r: float) : Cmd list =
    let fill = faceColor t k
    let sunken = (k = Well || k = Track)
    let sheenFill xx yy ww hh =
        if t.Sheen && not sunken && (k = Panel || k = Control || k = Accent || k = Card) then
            let top = lighten fill 0.10
            let bot = darken fill 0.06
            [ FillPath(rpath xx yy ww hh, LinearGradient(vec2 xx yy, vec2 xx (yy + hh),
                                                          [ { Offset = 0.0; StopColor = top }; { Offset = 1.0; StopColor = bot } ], Pad), NonZero) ]
        else [ FillRect(rect xx yy ww hh, fill) ]
    match t.Chrome with
    | Flat ->
        [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill) ]
        @ (if sunken then [ StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS (darken fill 0.25) 1.0) ] else [])
    | Hairline ->
        [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
          StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS t.Border t.BorderW) ]
    | Soft ->
        let shadowCmds =
            match k with
            | Panel | Card -> [ BoxShadow(rect x (y + 2.0) w h, 0.0, 1.0, 9, 0.0<px>, withA Color.black 46, false, Some(r * 1.0<px>)) ]
            | Control | Accent -> [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 3, 0.0<px>, withA Color.black 32, false, Some(r * 1.0<px>)) ]
            | _ -> []
        let border = match k with Accent -> darken t.Accent 0.18 | _ -> t.Border
        let topHi =
            if t.TopHi && (k = Control || k = Accent || k = Card) then
                let hl = if k = Accent then lighten fill 0.18 else lighten fill 0.07
                [ FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA hl 150) ]
            else []
        shadowCmds
        @ [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
            StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS border 1.0) ]
        @ topHi
    | Subtle ->
        let inset = rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0)
        let border = match k with Accent -> darken t.Accent 0.22 | _ -> t.Border
        match k with
        | Panel | Card ->
            [ BoxShadow(rect x (y + 2.0) w h, 0.0, 1.0, 9, 0.0<px>, withA Color.black 44, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (lighten fill 0.10) 120) ]
        | Control | Accent ->
            let topL = if k = Accent then 0.12 else 0.07
            let botD = if k = Accent then 0.07 else 0.06
            let hi = if k = Accent then 0.26 else 0.18
            [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 2, 0.0<px>, withA Color.black 30, false, Some(r * 1.0<px>))
              gradRR x y w h r (lighten fill topL) (darken fill botD)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.5) (w - 2.0 * r) 1.0, withA (lighten fill hi) 165)
              FillRect(rect (x + r) (y + h - 2.0) (w - 2.0 * r) 1.0, withA (darken fill 0.12) 90) ]
        | Well | Track ->
            [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (darken fill 0.18) 120) ]
        | SelRow -> [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill) ]
    | Bevel ->
        let lt, dk = if sunken then t.Dk, t.Lt else t.Lt, t.Dk
        sheenFill x y w h
        @ [ FillRect(rect x y w t.BorderW, lt); FillRect(rect x y t.BorderW h, lt)
            FillRect(rect x (y + h - t.BorderW) w t.BorderW, dk); FillRect(rect (x + w - t.BorderW) y t.BorderW h, dk) ]
    | BevelSoft ->
        let lt, dk = if sunken then t.Dk, t.Lt else t.Lt, t.Dk
        sheenFill x y w h
        @ frame t.Border 1.0 x y w h
        @ [ FillRect(rect (x + 1.0) (y + 1.0) (w - 2.0) 1.0, lt); FillRect(rect (x + 1.0) (y + 1.0) 1.0 (h - 2.0), lt)
            FillRect(rect (x + 1.0) (y + h - 2.0) (w - 2.0) 1.0, dk); FillRect(rect (x + w - 2.0) (y + 1.0) 1.0 (h - 2.0), dk) ]
    | Etch | Frost ->
        // (editor doesn't use these; fall back to a flat fill + hairline)
        [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
          StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS t.Border 1.0) ]

// ── the atrium theme (platinum bevel · blue glass) ───────
let atrium =
    { Name = "Atrium"; Blurb = "platinum bevel · blue glass"; Chrome = BevelSoft
      Bg = c 224 230 240; Panel = c 244 248 252; Card = ca 244 247 252 172; Control = ca 250 252 255 150
      Track = ca 255 255 255 70; Border = ca 150 162 184 150; Lt = ca 255 255 255 200; Dk = ca 150 160 180 150
      Text = c 26 32 44; Dim = c 92 102 122; Mute = c 140 150 168
      Accent = ca 60 100 168 236; AccentText = c 248 250 254; Sel = ca 150 184 236 120; SelText = c 18 44 86
      Radius = 3.0; PanelRadius = 4.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 31.0; Pad = 16.0; Gap = 12.0
      CanvasBg = c 150 162 182; WashBase = c 208 222 242; WashG1 = c 92 148 235; WashG2 = c 107 184 189 }

// ── graphite (ink bevel · cobalt glass) — a dark companion theme, same BevelSoft family ──
let graphite =
    { Name = "Graphite"; Blurb = "ink bevel · cobalt glass"; Chrome = BevelSoft
      Bg = c 24 28 36; Panel = c 44 50 64; Card = ca 52 59 74 176; Control = ca 64 72 90 168
      Track = ca 0 0 0 70; Border = ca 122 134 158 96; Lt = ca 255 255 255 46; Dk = ca 0 0 0 120
      Text = c 226 231 240; Dim = c 150 160 178; Mute = c 108 118 138
      Accent = ca 86 142 234 240; AccentText = c 246 250 255; Sel = ca 92 142 232 78; SelText = c 224 236 252
      Radius = 3.0; PanelRadius = 4.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 31.0; Pad = 16.0; Gap = 12.0
      CanvasBg = c 28 32 40; WashBase = c 28 36 52; WashG1 = c 52 92 168; WashG2 = c 40 96 110 }

/// Theme registry (selectable by name) and the active theme — chosen at launch via the
/// `IMGEDIT_THEME` env var. Switching is API-level (resolved once): components run once, so the
/// palette is captured at build; a live switch would mean a rebuild, which we don't need yet.
let themes : (string * Theme) list = [ "atrium", atrium; "graphite", graphite ]
let theme =
    let env v = try System.Environment.GetEnvironmentVariable v with _ -> null
    match (match env "WISP_THEME" with null | "" -> env "IMGEDIT_THEME" | v -> v) with
    | null | "" -> atrium
    | name -> themes |> List.tryPick (fun (n, th) -> if n = name then Some th else None) |> Option.defaultValue atrium

let private t = theme
// Tighter, consistent spacing for the (denser) editor than the spacious sample inspector.
let pad = 12.0     // section / bar inner padding
let gap = 8.0      // gap between a section's label and its content, and between controls
let rowGap = 2.0   // gap between list rows
let radius = t.Radius

/// Palette accessors the editor view reads directly.
module P =
    let text = t.Text
    let dim = t.Dim
    let mute = t.Mute
    let accent = t.Accent
    let accentText = t.AccentText
    let sel = t.Sel
    let border = t.Border
    let canvasBg = t.CanvasBg            // viewport backdrop (theme-defined)
    let ok = c 76 176 118               // tool-call success
    let warn = c 224 150 64             // tool-call warning

// ── element wrappers ─────────────────────────────────────
let private mkBox (fillParent: bool) (paint: float -> float -> float -> float -> Cmd list) (child: Element) : Element =
    let e = Element()
    child.Parent <- Some e
    e.Children.Add child
    e.LayoutFn <-
        fun e cns ->
            if fillParent then
                child.Layout(BoxConstraints.loose cns.MaxW cns.MaxH); child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = cns.MaxW; H = cns.MaxH }
            else child.Layout cns; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size
    e.PaintFn <- fun e x y -> paint x y e.Size.W e.Size.H @ child.Paint(x, y)
    e
let surfaceBox paint child = mkBox false paint child
let fillBox paint child = mkBox true paint child

/// The atrium ground wash as a real GL ShaderFill (corner-glow), matching the sample's `washCorner`.
/// GL-only — a no-op on raster, which is why a LinearGradient is painted under it as a fallback.
// Backdrop wash variants (set WASH=0..3). All are GL ShaderFills; the per-panel frost samples them.
let washVariant = try (match System.Environment.GetEnvironmentVariable "WASH" with null | "" -> 2 | s -> int s) with _ -> 2

let private washShaderCmds x y w h : Cmd list =
    let wf, hf = float32 w, float32 h
    match washVariant with
    | 1 ->
        // 1: two-pole + faint grain (survives the blur as soft frosted mottle)
        let br, bg, bb = 0.835f, 0.882f, 0.953f
        let g1r, g1g, g1b = 0.486f, 0.671f, 0.925f
        let g2r, g2g, g2b = 0.557f, 0.745f, 0.792f
        [ ShaderFill(rect x y w h, <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let d1 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.92f) (v - 0.04f))
            let s1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 1.10f d1
            let a1 = s1 * s1 * 0.90f
            let d2 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.06f) (v - 1.0f))
            let s2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.95f d2
            let a2 = s2 * s2 * 0.55f
            let n = (Gpu.GpuMath.fract (Gpu.GpuMath.sin' (u * 94.0f + v * 131.0f) * 4375.5f) - 0.5f) * 0.055f
            let r = br + (g1r - br) * a1 + (g2r - br) * a2 + n
            let g = bg + (g1g - bg) * a1 + (g2g - bg) * a2 + n
            let b = bb + (g1b - bb) * a1 + (g2b - bb) * a2 + n
            Gpu.mkVec4 r g b 1.0f @>) ]
    | 2 ->
        // 2 (default): theme-driven two-pole wash — base + a blue glow (TR) + a teal pool (BL)
        let br, bg, bb = rgbF t.WashBase
        let g1r, g1g, g1b = rgbF t.WashG1
        let g2r, g2g, g2b = rgbF t.WashG2
        [ ShaderFill(rect x y w h, <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let d1 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.95f) (v - 0.0f))
            let s1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 1.15f d1
            let a1 = s1 * s1 * 1.0f
            let d2 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.04f) (v - 1.02f))
            let s2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.95f d2
            let a2 = s2 * s2 * 0.70f
            let r = br + (g1r - br) * a1 + (g2r - br) * a2
            let g = bg + (g1g - bg) * a1 + (g2g - bg) * a2
            let b = bb + (g1b - bb) * a1 + (g2b - bb) * a2
            Gpu.mkVec4 r g b 1.0f @>) ]
    | 3 ->
        // 3: three poles — blue (TR), teal (BL), a faint violet pool (mid-right)
        let br, bg, bb = 0.830f, 0.880f, 0.952f
        let g1r, g1g, g1b = 0.470f, 0.660f, 0.925f
        let g2r, g2g, g2b = 0.540f, 0.745f, 0.795f
        let g3r, g3g, g3b = 0.640f, 0.580f, 0.870f
        [ ShaderFill(rect x y w h, <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let d1 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.94f) (v - 0.02f))
            let s1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 1.05f d1
            let a1 = s1 * s1 * 0.85f
            let d2 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.04f) (v - 1.0f))
            let s2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.90f d2
            let a2 = s2 * s2 * 0.55f
            let d3 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 1.02f) (v - 0.66f))
            let s3 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.55f d3
            let a3 = s3 * s3 * 0.45f
            let r = br + (g1r - br) * a1 + (g2r - br) * a2 + (g3r - br) * a3
            let g = bg + (g1g - bg) * a1 + (g2g - bg) * a2 + (g3g - bg) * a3
            let b = bb + (g1b - bb) * a1 + (g2b - bb) * a2 + (g3b - bb) * a3
            Gpu.mkVec4 r g b 1.0f @>) ]
    | _ ->
        // 0: the two-pole wash (current)
        let br, bg, bb = 0.835f, 0.882f, 0.953f
        let g1r, g1g, g1b = 0.486f, 0.671f, 0.925f
        let g2r, g2g, g2b = 0.557f, 0.745f, 0.792f
        [ ShaderFill(rect x y w h, <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let d1 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.92f) (v - 0.04f))
            let s1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 1.10f d1
            let a1 = s1 * s1 * 0.90f
            let d2 = Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.06f) (v - 1.0f))
            let s2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.95f d2
            let a2 = s2 * s2 * 0.55f
            let r = br + (g1r - br) * a1 + (g2r - br) * a2
            let g = bg + (g1g - bg) * a1 + (g2g - bg) * a2
            let b = bb + (g1b - bb) * a1 + (g2b - bb) * a2
            Gpu.mkVec4 r g b 1.0f @>) ]

/// The window ground: just the wash (no uniform tint — the tint now lives per-panel in `frostPane`).
let windowSurface (child: Element) : Element =
    let washTop = lighten t.WashBase 0.12
    let washBot = t.WashBase
    fillBox (fun x y w h ->
        [ FillPath(rpath x y w h, LinearGradient(vec2 x y, vec2 (x + w * 0.5) (y + h), [ { Offset = 0.0; StopColor = washTop }; { Offset = 1.0; StopColor = washBot } ], Pad), NonZero) ]
        @ washShaderCmds x y w h) child

/// A frosted-glass pane (GL BackdropFilter): blurs its slice of the wash behind it and tints it
/// translucent. Sized to its child. `tintA` (lower = more wash shows) varies per panel so the
/// regions read distinctly rather than as one flat gradient.
let frostPane (tintA: int) (child: Element) : Element =
    surfaceBox (fun x y w h -> [ BackdropFilter(rpath x y w h, NonZero, [ Blur 14 ], [ FillRect(rect x y w h, withA t.Panel tintA) ]) ]) child

// ── text ─────────────────────────────────────────────────
let label s = text 13.0 P.text s
let labelDim s = text 12.0 P.dim s
let sectionLabel (s: string) = text 11.0 P.mute (s.ToUpper())

/// A word-wrapping paragraph (Wisp's `text` overflows its box; chat messages need to wrap to the
/// pane width). Breaks `s` into lines that fit the incoming `MaxW`, sizes to the longest line.
let wrapText (size: float) (color: Color) (s: string) : Element =
    let fo = Font.regular ()
    let lineHt = Text.ascender fo size - Text.descender fo size
    let lines = ref [ s ]
    let breakInto (maxW: float) =
        let out = System.Collections.Generic.List<string>()
        let mutable cur = ""
        for w in s.Split(' ') do
            let trial = if cur = "" then w else cur + " " + w
            if cur = "" || Text.measureWidth fo size trial <= maxW then cur <- trial
            else out.Add cur; cur <- w
        if cur <> "" then out.Add cur
        if out.Count = 0 then out.Add ""
        List.ofSeq out
    let e = Element()
    e.LayoutFn <-
        fun e c ->
            let maxW = if System.Double.IsInfinity c.MaxW then Text.measureWidth fo size s else c.MaxW
            let ls = breakInto maxW
            lines.Value <- ls
            let wmax = ls |> List.fold (fun acc l -> max acc (Text.measureWidth fo size l)) 0.0
            let boxW = if System.Double.IsInfinity c.MaxW then wmax else min maxW wmax
            e.Size <- BoxConstraints.constrain c { W = boxW; H = lineHt * float ls.Length }
    e.PaintFn <-
        fun e x y ->
            lines.Value |> List.mapi (fun i l -> DrawGlyphs(vec2 x (y + Text.ascender fo size + float i * lineHt), Text.layout fo size l, Solid color))
    e

// ── widgets (built on the real `face`) ───────────────────
let private pressable (kNormal: Kind) (kDown: Kind) (child: Element) (onClick: unit -> unit) : Element =
    let down = signal false
    pointerRegion
        (fun k _ _ -> match k with Down -> down.Value <- true | Up -> (if down.Peek() then onClick ()); down.Value <- false | Move -> ())
        (mkBox false (fun x y w h -> face t (if down.Peek() then kDown else kNormal) x y w h radius) child)

let btn (lbl: string) (onClick: unit -> unit) : Element =
    pressable Control Track (padXY 11.0 5.0 (label lbl)) onClick
/// Compact button (denser grids — e.g. the Adjustments palette).
let btnSm (lbl: string) (onClick: unit -> unit) : Element =
    pressable Control Track (padXY 7.0 5.0 (text 12.0 P.text lbl)) onClick
let btnPrimary (lbl: string) (onClick: unit -> unit) : Element =
    pressable Accent Track (padXY 12.0 5.0 (text 13.0 P.accentText lbl)) onClick

let toolBtn (glyph: float -> Color -> Cmd list) (active: unit -> bool) (onClick: unit -> unit) : Element =
    clickable onClick
        (canvas 32.0 32.0 (fun x y _ _ ->
            let on = active ()
            face t (if on then Accent else Control) x y 32.0 32.0 radius
            @ [ Group(Matrix3x2.translate (x + 6.0) (y + 6.0), 1.0, glyph 20.0 (if on then P.accentText else P.dim)) ]))

let slider (width: float) (lo: float) (hi: float) (get: unit -> float) (onChange: float -> unit) : Element =
    let knob = 7.0
    let setFrom lx = let t2 = max 0.0 (min 1.0 ((lx - knob) / (width - 2.0 * knob))) in onChange (lo + t2 * (hi - lo))
    pointerRegion (fun kind lx _ -> match kind with Down | Move -> setFrom lx | Up -> ())
        (canvas width 20.0 (fun x y w h ->
            let v = get ()
            let frac = if hi <= lo then 0.0 else max 0.0 (min 1.0 ((v - lo) / (hi - lo)))
            let cy = y + h / 2.0
            let kx = x + knob + frac * (w - 2.0 * knob)
            face t Track x (cy - 4.0) w 8.0 2.0
            @ [ FillRect(rect (x + 1.0) (cy - 3.0) (max 0.0 (kx - x - 1.0)) 6.0, t.Accent) ]
            @ face t Control (kx - knob) (cy - knob) (2.0 * knob) (2.0 * knob) 2.0))

let checkbox (get: unit -> bool) (onToggle: unit -> unit) : Element =
    clickable onToggle
        (canvas 18.0 18.0 (fun x y _ _ ->
            let on = get ()
            face t (if on then Accent else Control) x y 18.0 18.0 radius
            @ (if on then [ StrokePath([ MoveTo(vec2 (x + 4.5) (y + 9.0)); LineTo(vec2 (x + 7.5) (y + 12.5)); LineTo(vec2 (x + 13.5) (y + 5.5)) ], strokeS P.accentText 1.8) ] else [])))

let selectChip (get: unit -> string) (onClick: unit -> unit) : Element =
    pressable Control Track (padXY 8.0 4.0 (textf 11.0 P.dim false get)) onClick

/// A compact square icon button.
let iconBtn (glyph: float -> Color -> Cmd list) (onClick: unit -> unit) : Element =
    let down = signal false
    pointerRegion
        (fun k _ _ -> match k with Down -> down.Value <- true | Up -> (if down.Peek() then onClick ()); down.Value <- false | Move -> ())
        (canvas 24.0 22.0 (fun x y _ _ ->
            face t (if down.Peek() then Track else Control) x y 24.0 22.0 radius
            @ [ Group(Matrix3x2.translate (x + 4.0) (y + 3.0), 1.0, glyph 16.0 P.dim) ]))

let well (child: Element) : Element = surfaceBox (fun x y w h -> face t Well x y w h radius) child

let textField (value: Signal<string>) (placeholder: string) (onSubmit: unit -> unit) : Element =
    let id = Focus.newId ()
    let display () =
        let v = value.Value
        let focused = Focus.isFocused id
        if v = "" && not focused then placeholder elif focused then v + "|" else v
    clickable (fun () -> Focus.focus id value (fun k _ -> if k = "Enter" then onSubmit (); true else false))
        (surfaceBox (fun x y w h -> face t Well x y w h radius) (padXY 9.0 6.0 (textf 13.0 P.text false display)))

/// A segmented control: a tight inset track of mutually-exclusive chips; the active one reads Accent.
/// Rebuilds on selection change (via `dyn`) so the chip label colour tracks the active segment.
let segmented (labels: string list) (get: unit -> int) (set: int -> unit) : Element =
    surfaceBox (fun x y w h -> face t Track x y w h radius)
        (padding 1.0
            (dyn (fun () -> get ())
                (fun () ->
                    let cur = get ()
                    rowA MStart CStretch 0.0
                        [ for i in 0 .. labels.Length - 1 ->
                            clickable (fun () -> set i)
                                (surfaceBox (fun x y w h -> if i = cur then face t Accent x y w h radius else [])
                                    (padXY 9.0 4.0 (text 11.5 (if i = cur then P.accentText else P.dim) labels.[i]))) ])))

/// A labelled on/off toggle (Accent when on). Rebuilds on change so the label colour flips.
let toggleBtn (lbl: string) (get: unit -> bool) (onToggle: unit -> unit) : Element =
    clickable onToggle
        (dyn (fun () -> get ())
            (fun () ->
                let on = get ()
                surfaceBox (fun x y w h -> face t (if on then Accent else Control) x y w h radius)
                    (padXY 10.0 4.0 (text 12.0 (if on then P.accentText else P.dim) lbl))))

/// A small status dot (filled circle) — used by the chat tool-call cards.
let statusDot (col: unit -> Color) : Element =
    canvas 8.0 8.0 (fun x y _ _ -> [ FillRoundedRect(rect (x + 1.0) (y + 1.0) 6.0 6.0, 3.0<px>, col ()) ])

// ── flat sections (label + content on the surface, divided by hairlines) ──
let section (header: string) (body: Element) : Element =
    padding pad (columnA MStart CStretch gap [ sectionLabel header; body ])
let sectionFill (header: string) (body: Element) : Element =
    padding pad (columnA MStart CStretch gap [ sectionLabel header; expanded 1 body ])
let divider () : Element = hrule 1.0 P.border
let vdivider () : Element = vrule 1.0 P.border
let blank () : Element = canvas 0.0 0.0 (fun _ _ _ _ -> [])
let selRowCmds x y w h : Cmd list = face t SelRow x y w h radius
let controlCmds x y w h r = face t Control x y w h r
let wellCmds x y w h r = face t Well x y w h r
let accentCmds x y w h r = face t Accent x y w h r
/// Opaque beveled panel + a soft drop shadow — for the adjustment modal over the scrim.
let modalCmds x y w h r : Cmd list =
    [ BoxShadow(rect x (y + 3.0) w h, 0.0, 2.0, 18, 0.0<px>, ca 18 34 66 80, false, Some(r * 1.0<px>)) ] @ face t Panel x y w h r

// ── stroked tool glyphs (20px local box) ─────────────────
module Glyph =
    let private stk col w = { Width = w * 1.0<px>; Cap = Round; Join = RoundJoin; Paint = Solid col; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }
    let private poly pts col w = StrokePath(pts, stk col w)
    let move (s: float) (col: Color) =
        let m = s / 2.0
        [ poly [ MoveTo(vec2 m 2.0); LineTo(vec2 m (s - 2.0)) ] col 1.5
          poly [ MoveTo(vec2 2.0 m); LineTo(vec2 (s - 2.0) m) ] col 1.5
          poly [ MoveTo(vec2 (m - 3.0) 5.0); LineTo(vec2 m 2.0); LineTo(vec2 (m + 3.0) 5.0) ] col 1.3
          poly [ MoveTo(vec2 (m - 3.0) (s - 5.0)); LineTo(vec2 m (s - 2.0)); LineTo(vec2 (m + 3.0) (s - 5.0)) ] col 1.3 ]
    let hand (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 4.0 (s * 0.62)); LineTo(vec2 4.0 (s * 0.42)); LineTo(vec2 (s - 4.0) (s * 0.42)); LineTo(vec2 (s - 4.0) (s * 0.74)); LineTo(vec2 6.0 (s * 0.88)); LineTo(vec2 4.0 (s * 0.62)) ] col 1.3 ]
    let text2 (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 4.0 4.0); LineTo(vec2 (s - 4.0) 4.0) ] col 1.6
          poly [ MoveTo(vec2 (s / 2.0) 4.0); LineTo(vec2 (s / 2.0) (s - 4.0)) ] col 1.6 ]
    let shape (s: float) (col: Color) = [ StrokeRoundedRect(rect 4.0 4.0 (s - 8.0) (s - 8.0), 2.0<px>, stk col 1.4) ]
    let ellipse (s: float) (col: Color) = [ StrokePath(Raster.ellipsePath (s / 2.0) (s / 2.0) (s / 2.0 - 3.0) (s / 2.0 - 4.0), stk col 1.4) ]
    let gradient (s: float) (col: Color) =
        [ StrokeRoundedRect(rect 4.0 4.0 (s - 8.0) (s - 8.0), 2.0<px>, stk col 1.3)
          poly [ MoveTo(vec2 5.0 (s - 5.0)); LineTo(vec2 (s - 5.0) 5.0) ] col 1.0 ]
    let chevronR (s: float) (col: Color) = [ poly [ MoveTo(vec2 (s * 0.40) (s * 0.30)); LineTo(vec2 (s * 0.62) (s / 2.0)); LineTo(vec2 (s * 0.40) (s * 0.70)) ] col 1.5 ]
    let chevronD (s: float) (col: Color) = [ poly [ MoveTo(vec2 (s * 0.30) (s * 0.42)); LineTo(vec2 (s / 2.0) (s * 0.64)); LineTo(vec2 (s * 0.70) (s * 0.42)) ] col 1.5 ]
    let dropper (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 5.0 (s - 5.0)); LineTo(vec2 (s - 7.0) 7.0) ] col 1.5
          poly [ MoveTo(vec2 (s - 9.0) 5.0); LineTo(vec2 (s - 4.0) 10.0) ] col 1.7 ]
    let plus (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 (s / 2.0) 3.0); LineTo(vec2 (s / 2.0) (s - 3.0)) ] col 1.6
          poly [ MoveTo(vec2 3.0 (s / 2.0)); LineTo(vec2 (s - 3.0) (s / 2.0)) ] col 1.6 ]
    let up (s: float) (col: Color) = [ poly [ MoveTo(vec2 4.0 (s * 0.62)); LineTo(vec2 (s / 2.0) (s * 0.34)); LineTo(vec2 (s - 4.0) (s * 0.62)) ] col 1.6 ]
    let down (s: float) (col: Color) = [ poly [ MoveTo(vec2 4.0 (s * 0.40)); LineTo(vec2 (s / 2.0) (s * 0.68)); LineTo(vec2 (s - 4.0) (s * 0.40)) ] col 1.6 ]
    let trash (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 3.5 5.0); LineTo(vec2 (s - 3.5) 5.0) ] col 1.4
          poly [ MoveTo(vec2 5.5 5.0); LineTo(vec2 6.6 (s - 3.0)); LineTo(vec2 (s - 6.6) (s - 3.0)); LineTo(vec2 (s - 5.5) 5.0) ] col 1.3
          poly [ MoveTo(vec2 (s * 0.4) 5.0); LineTo(vec2 (s * 0.42) 3.0); LineTo(vec2 (s * 0.58) 3.0); LineTo(vec2 (s * 0.6) 5.0) ] col 1.2 ]
    let send (s: float) (col: Color) =
        [ poly [ MoveTo(vec2 3.0 (s / 2.0)); LineTo(vec2 (s - 3.0) (s / 2.0)) ] col 1.6
          poly [ MoveTo(vec2 (s - 8.0) (s / 2.0 - 4.0)); LineTo(vec2 (s - 3.0) (s / 2.0)); LineTo(vec2 (s - 8.0) (s / 2.0 + 4.0)) ] col 1.5 ]

// ── menu bar (atrium hover-follow dropdowns, with checkmarks + shortcuts) ──
type MenuItem = { Label: string; Action: unit -> unit; Checked: (unit -> bool) option; Shortcut: string option }
let menuItem (label: string) (action: unit -> unit) = { Label = label; Action = action; Checked = None; Shortcut = None }
let menuItemShortcut (label: string) (shortcut: string) (action: unit -> unit) = { Label = label; Action = action; Checked = None; Shortcut = Some shortcut }
let menuItemChecked (label: string) (isChecked: unit -> bool) (action: unit -> unit) = { Label = label; Action = action; Checked = Some isChecked; Shortcut = None }
let menuSep : MenuItem = { Label = "-"; Action = ignore; Checked = None; Shortcut = None }
type Menu = { Title: string; Items: MenuItem list }

let menuTitleW (title: string) : float = Text.measureWidth (Font.regular ()) 13.0 title + 18.0

/// The trigger row (place at the top of the window). Hover-follow: while a menu is open, hovering a
/// sibling switches to it. `openSig` holds the open index (-1 = closed). Pair with `menuOverlay`.
let menuBar (openSig: Signal<int>) (menus: Menu list) : Element =
    heightBox 28.0
        (padXY (pad - 9.0) 0.0
            (rowA MStart CCenter 0.0
                [ for i in 0 .. menus.Length - 1 ->
                    let title = menus.[i].Title
                    let hov = signal false
                    hoverable (fun e -> hov.Value <- e; if e && openSig.Peek() >= 0 then openSig.Value <- i)
                        (clickable (fun () -> openSig.Value <- (if openSig.Peek() = i then -1 else i))
                            (surfaceBox
                                (fun x y w h ->
                                    if openSig.Peek() = i then controlCmds x y w h radius
                                    elif hov.Peek() then [ FillRoundedRect(rect x y w h, radius * 1.0<px>, P.sel) ]
                                    else [])
                                (padXY 9.0 4.0 (text 13.0 P.text title)))) ]))

let private menuItemRow (openSig: Signal<int>) (it: MenuItem) : Element =
    if it.Label = "-" then padXY 6.0 4.0 (divider ())
    else
        let hov = signal false
        let lead =
            sizedBox 14.0 14.0
                (match it.Checked with
                 | Some f -> canvas 14.0 14.0 (fun x y _ _ -> if f () then [ StrokePath([ MoveTo(vec2 (x + 2.0) (y + 7.5)); LineTo(vec2 (x + 5.0) (y + 11.0)); LineTo(vec2 (x + 12.0) (y + 3.5)) ], strokeS P.accent 1.6) ] else [])
                 | None -> blank ())
        hoverable (fun e -> hov.Value <- e)
            (clickable (fun () -> it.Action (); openSig.Value <- -1)
                (surfaceBox (fun x y w h -> if hov.Peek() then [ FillRoundedRect(rect x y w h, radius * 1.0<px>, P.sel) ] else [])
                    (padXY 9.0 5.0
                        (rowA MStart CCenter 7.0
                            [ lead
                              expanded 1 (text 12.5 P.text it.Label)
                              (match it.Shortcut with Some s -> text 11.5 P.mute s | None -> blank ()) ]))))

/// The open-dropdown overlay (place last in the window's root `stack`, above content).
let menuOverlay (openSig: Signal<int>) (menus: Menu list) : Element =
    dyn (fun () -> openSig.Value)
        (fun () ->
            let i = openSig.Peek()
            if i < 0 then blank ()
            else
                let items = menus.[i].Items
                let xoff = (pad - 9.0) + List.sumBy menuTitleW [ for j in 0 .. i - 1 -> menus.[j].Title ]
                stack [
                    pointerRegion (fun k _ _ -> match k with Down -> openSig.Value <- -1 | _ -> ()) (fill (Color.rgba 0uy 0uy 0uy 0uy))
                    offset xoff 28.0
                        (fixedWidth 212.0
                            (surfaceBox (fun x y w h -> modalCmds x y w h radius)
                                (padding 5.0
                                    (columnA MStart CStretch 1.0 [ for it in items -> menuItemRow openSig it ])))) ])
