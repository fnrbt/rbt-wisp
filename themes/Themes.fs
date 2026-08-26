module Themes

// A design-exploration gallery: one realistic inspector panel rendered under many themes.
// The goal is to judge *structure, spacing and chrome* — typography hierarchy, input wells,
// restrained accent use, nested surfaces — not a soup of buttons. Each theme is a token record
// plus a `Chrome` style that the shared painters switch on.

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout

// ── chrome family ────────────────────────────────────────
// How raised/sunken surfaces are drawn. The single biggest lever on "feel".
type Chrome =
    | Flat        // solid fills, no border (quiet, material-ish)
    | Hairline    // 1px border, no shadow (crisp, printed)
    | Soft        // 1px border + a faint drop shadow on cards/controls (shadcn, flat)
    | Subtle      // shadcn + a *super-subtle* bezel: 1–2px face gradient, 1px top highlight + bottom shade
    | Bevel       // hard 1–2px light NW / dark SE edges (Motif / BeOS / Platinum lineage)
    | BevelSoft   // a 1px frame + 1px inner highlight (classic Mac, gentler)
    | Etch        // plainest-with-an-effect: flat fills + a whisper of 1px bevel relief, faint inset wells
    | Frost       // GL: widgets are frosted glass (BackdropFilter blur) + a gentle gradient sheen on accent

type Theme =
    { Name: string
      Blurb: string
      Chrome: Chrome
      // palette
      Bg: Color          // desktop behind the panel
      Panel: Color       // panel surface
      Card: Color        // nested card surface
      Control: Color     // button / control face at rest
      Track: Color       // input well + slider track
      Border: Color      // hairline / divider
      Lt: Color          // bevel highlight edge
      Dk: Color          // bevel shadow edge
      Text: Color        // primary text
      Dim: Color         // secondary text
      Mute: Color        // tertiary / captions
      Accent: Color      // the one accent
      AccentText: Color  // text on accent
      Sel: Color         // selected-row / active background
      SelText: Color
      // geometry & flags
      Radius: float      // control corner radius
      PanelRadius: float
      BorderW: float     // bevel thickness
      Sheen: bool        // subtle vertical gradient on raised faces (BeOS / Platinum)
      TopHi: bool        // 1px top highlight on soft controls (the "hint of bezel")
      Font: float
      RowH: float        // control height
      Pad: float
      Gap: float }

// ── colour helpers ───────────────────────────────────────
let private c r g b : Color = Color.rgb (byte r) (byte g) (byte b)
let private ca r g b a : Color = Color.rgba (byte r) (byte g) (byte b) (byte a)  // translucent surface (glass)
let private rgbF (col: Color) = (float32 col.R / 255.0f, float32 col.G / 255.0f, float32 col.B / 255.0f)  // 0..1 for shaders
let private mix (a: Color) (b: Color) (t: float) : Color =
    let f (x: byte) (y: byte) = byte (max 0.0 (min 255.0 (float x + (float y - float x) * t)))
    Color.rgba (f a.R b.R) (f a.G b.G) (f a.B b.B) (f a.A b.A)
let private withA (col: Color) (a: int) : Color = { col with A = byte a }
let private lighten col t = mix col (Color.rgb 255uy 255uy 255uy) t
let private darken col t = mix col (Color.rgb 0uy 0uy 0uy) t

// ── the themes ───────────────────────────────────────────
// Mostly neutral, single restrained accent each. A spread across chrome families.

let slate =   // shadcn, dark — the headline: hairline + faint shadow + 1px top highlight
    { Name = "Slate"; Blurb = "shadcn · soft hairline"; Chrome = Soft
      Bg = c 12 13 16; Panel = c 22 23 27; Card = c 28 30 35; Control = c 33 35 41
      Track = c 26 27 32; Border = c 47 49 56; Lt = c 60 63 71; Dk = c 10 10 12
      Text = c 232 233 238; Dim = c 150 153 162; Mute = c 104 108 118
      Accent = c 110 122 222; AccentText = c 248 249 255; Sel = c 41 44 72; SelText = c 232 233 245
      Radius = 7.0; PanelRadius = 11.0; BorderW = 1.0; Sheen = false; TopHi = true
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let paper =   // shadcn, light
    { Name = "Paper"; Blurb = "shadcn · light"; Chrome = Soft
      Bg = c 238 238 240; Panel = c 252 252 253; Card = c 247 247 249; Control = c 255 255 255
      Track = c 241 241 244; Border = c 221 222 226; Lt = c 255 255 255; Dk = c 205 206 211
      Text = c 28 30 36; Dim = c 102 106 116; Mute = c 150 154 163
      Accent = c 38 42 54; AccentText = c 250 250 252; Sel = c 232 234 240; SelText = c 28 30 36
      Radius = 7.0; PanelRadius = 11.0; BorderW = 1.0; Sheen = false; TopHi = true
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let motif =   // OSF/Motif — cool gray, hard 2px bevels, squared, steel-blue accent (subtler/desat)
    { Name = "Motif"; Blurb = "OSF/Motif · 2px bevel"; Chrome = Bevel
      Bg = c 118 120 124; Panel = c 174 176 178; Card = c 182 184 186; Control = c 174 176 178
      Track = c 150 152 156; Border = c 100 102 106; Lt = c 222 224 226; Dk = c 110 112 116
      Text = c 24 25 28; Dim = c 70 72 78; Mute = c 96 98 104
      Accent = c 92 116 158; AccentText = c 246 248 252; Sel = c 92 116 158; SelText = c 246 248 252
      Radius = 0.0; PanelRadius = 0.0; BorderW = 2.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 30.0; Pad = 14.0; Gap = 11.0 }

let beos =    // BeOS — light neutral, thin bevel + subtle sheen, tiny radius, muted steel accent
    { Name = "BeOS"; Blurb = "BeOS · sheened bevel"; Chrome = Bevel
      Bg = c 150 152 150; Panel = c 222 222 218; Card = c 230 230 226; Control = c 220 220 216
      Track = c 198 198 194; Border = c 128 128 124; Lt = c 252 252 250; Dk = c 138 138 134
      Text = c 26 26 24; Dim = c 84 86 84; Mute = c 120 122 118
      Accent = c 72 118 132; AccentText = c 248 250 250; Sel = c 72 118 132; SelText = c 248 250 250
      Radius = 2.0; PanelRadius = 2.0; BorderW = 1.0; Sheen = true; TopHi = false
      Font = 13.0; RowH = 30.0; Pad = 14.0; Gap = 11.0 }

let platinum =  // classic Mac OS Platinum — light gray, fine bevel + sheen, blue selection
    { Name = "Platinum"; Blurb = "Mac Platinum · fine bevel"; Chrome = BevelSoft
      Bg = c 136 138 142; Panel = c 221 222 224; Card = c 233 234 236; Control = c 221 222 224
      Track = c 204 205 208; Border = c 124 126 130; Lt = c 252 253 254; Dk = c 150 152 156
      Text = c 26 27 30; Dim = c 84 86 92; Mute = c 122 124 130
      Accent = c 74 104 168; AccentText = c 248 250 254; Sel = c 196 210 238; SelText = c 22 36 70
      Radius = 3.0; PanelRadius = 4.0; BorderW = 1.0; Sheen = true; TopHi = false
      Font = 13.0; RowH = 30.0; Pad = 15.0; Gap = 11.0 }

let graphite = // neutral dark tool UI — soft bevel, almost no colour (monochrome accent)
    { Name = "Graphite"; Blurb = "tool UI · monochrome"; Chrome = BevelSoft
      Bg = c 30 31 33; Panel = c 52 54 57; Card = c 58 60 64; Control = c 64 66 70
      Track = c 42 43 46; Border = c 34 35 37; Lt = c 88 90 95; Dk = c 28 29 31
      Text = c 224 226 230; Dim = c 152 155 161; Mute = c 110 113 119
      Accent = c 176 180 188; AccentText = c 26 27 29; Sel = c 78 81 86; SelText = c 236 238 242
      Radius = 4.0; PanelRadius = 5.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 31.0; Pad = 16.0; Gap = 11.0 }

let warm =    // warm light — taupe/sand neutrals, hairline, muted terracotta accent
    { Name = "Warm"; Blurb = "editorial · warm hairline"; Chrome = Hairline
      Bg = c 233 229 222; Panel = c 248 245 240; Card = c 243 239 232; Control = c 252 250 246
      Track = c 238 233 225; Border = c 216 209 198; Lt = c 255 255 253; Dk = c 205 197 184
      Text = c 46 41 36; Dim = c 120 110 99; Mute = c 162 152 139
      Accent = c 176 98 72; AccentText = c 252 248 244; Sel = c 238 224 213; SelText = c 64 40 30
      Radius = 6.0; PanelRadius = 9.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let frost =   // Nord-ish — cool muted blue-grays, soft, low contrast (dark)
    { Name = "Frost"; Blurb = "nord · cool soft"; Chrome = Soft
      Bg = c 38 43 54; Panel = c 49 56 70; Card = c 56 64 80; Control = c 60 69 86
      Track = c 45 52 65; Border = c 70 80 99; Lt = c 84 95 116; Dk = c 32 37 47
      Text = c 222 228 238; Dim = c 152 164 184; Mute = c 116 128 148
      Accent = c 132 168 204; AccentText = c 22 28 38; Sel = c 64 84 110; SelText = c 226 234 244
      Radius = 6.0; PanelRadius = 9.0; BorderW = 1.0; Sheen = false; TopHi = true
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let carbon =  // IBM Carbon-ish — very dark, squared, thin cool hairlines, sparing cyan
    { Name = "Carbon"; Blurb = "technical · squared flat"; Chrome = Hairline
      Bg = c 18 18 20; Panel = c 26 26 29; Card = c 32 32 36; Control = c 38 38 43
      Track = c 30 30 34; Border = c 57 57 63; Lt = c 70 70 77; Dk = c 12 12 14
      Text = c 232 233 236; Dim = c 150 152 159; Mute = c 108 110 117
      Accent = c 92 158 198; AccentText = c 12 16 20; Sel = c 40 52 62; SelText = c 226 236 242
      Radius = 1.0; PanelRadius = 1.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 16.0; Gap = 11.0 }

let ink =     // crisp printed — paper-white, near-black hairlines, small radius, no shadow
    { Name = "Ink"; Blurb = "print · crisp hairline"; Chrome = Hairline
      Bg = c 244 244 242; Panel = c 255 255 255; Card = c 250 250 249; Control = c 255 255 255
      Track = c 246 246 244; Border = c 36 38 42; Lt = c 255 255 255; Dk = c 36 38 42
      Text = c 18 19 22; Dim = c 88 90 96; Mute = c 140 142 148
      Accent = c 20 22 26; AccentText = c 252 252 250; Sel = c 226 227 224; SelText = c 18 19 22
      Radius = 3.0; PanelRadius = 4.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

// ── the Subtle-bezel family (shadcn + a super-subtle gradient/bezel) ──
let onyx =     // dark neutral — the headline "shadcn with a subtle bezel"
    { Name = "Onyx"; Blurb = "shadcn · subtle bezel"; Chrome = Subtle
      Bg = c 13 14 17; Panel = c 24 25 30; Card = c 30 32 38; Control = c 38 40 47
      Track = c 28 29 35; Border = c 52 54 62; Lt = c 70 73 82; Dk = c 8 8 10
      Text = c 234 235 240; Dim = c 150 154 164; Mute = c 104 108 119
      Accent = c 118 120 230; AccentText = c 250 250 255; Sel = c 44 46 78; SelText = c 232 233 246
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let porcelain =  // light neutral, near-black primary — subtle face gradient on buttons
    { Name = "Porcelain"; Blurb = "subtle bezel · light"; Chrome = Subtle
      Bg = c 232 233 236; Panel = c 253 253 254; Card = c 248 248 250; Control = c 254 254 255
      Track = c 240 240 243; Border = c 219 220 225; Lt = c 255 255 255; Dk = c 200 201 207
      Text = c 26 28 34; Dim = c 100 104 114; Mute = c 148 152 161
      Accent = c 34 37 47; AccentText = c 250 250 252; Sel = c 231 233 240; SelText = c 26 28 34
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let pewter =   // mid graphite, near-monochrome steel accent — subtle bezel for tool UI
    { Name = "Pewter"; Blurb = "tool UI · subtle bezel"; Chrome = Subtle
      Bg = c 26 28 31; Panel = c 38 40 44; Card = c 44 46 51; Control = c 52 55 61
      Track = c 34 36 40; Border = c 60 63 70; Lt = c 78 82 90; Dk = c 22 23 26
      Text = c 224 227 232; Dim = c 150 154 162; Mute = c 110 114 122
      Accent = c 124 136 154; AccentText = c 20 22 26; Sel = c 60 66 76; SelText = c 232 235 240
      Radius = 6.0; PanelRadius = 8.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 17.0; Gap = 12.0 }

let mist =     // light cool, muted blue accent — subtle bezel
    { Name = "Mist"; Blurb = "subtle bezel · cool"; Chrome = Subtle
      Bg = c 226 230 236; Panel = c 252 253 255; Card = c 246 248 251; Control = c 253 254 255
      Track = c 238 241 246; Border = c 213 219 228; Lt = c 255 255 255; Dk = c 196 203 214
      Text = c 28 33 42; Dim = c 98 106 120; Mute = c 144 152 165
      Accent = c 58 108 200; AccentText = c 248 250 254; Sel = c 222 232 246; SelText = c 22 44 86
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let all =
    [ slate; onyx; porcelain; pewter; mist; paper; motif; beos; platinum; graphite; warm; frost; carbon; ink ]

// ── text helpers (local coords, for use inside canvasAt) ──
let private fnt b = if b then Font.bold () else Font.regular ()
let private tw b fs (s: string) = Text.measureWidth (fnt b) fs s
let private lh b fs = Text.ascender (fnt b) fs - Text.descender (fnt b) fs
/// Draw text with its box top-left at (x, top); baseline handled.
let private gtext b fs col x top (s: string) : Cmd =
    DrawGlyphs(vec2 x (top + Text.ascender (fnt b) fs), Text.layout (fnt b) fs s, Solid col)
/// Draw text vertically centred within [y, y+h].
let private gtextV b fs col x y h (s: string) : Cmd =
    gtext b fs col x (y + (h - lh b fs) / 2.0) s

// ── geometry helpers ─────────────────────────────────────
let private rpath x y w h : PathSeg list =
    [ MoveTo(vec2 x y); LineTo(vec2 (x + w) y); LineTo(vec2 (x + w) (y + h)); LineTo(vec2 x (y + h)); Close ]
let private strokeS (col: Color) (w: float) : StrokeStyle =
    { Width = w * 1.0<px>; Cap = Round; Join = RoundJoin; Paint = Solid col; DashArray = []; DashOffset = 0.0<px>; MiterLimit = 4.0 }
/// 1px-crisp rectangular frame (4 fills — avoids stroke AA fuzz on bevels).
let private frame (col: Color) (bw: float) x y w h : Cmd list =
    [ FillRect(rect x y w bw, col); FillRect(rect x (y + h - bw) w bw, col)
      FillRect(rect x y bw h, col); FillRect(rect (x + w - bw) y bw h, col) ]

/// A rounded-rectangle path (for gradient fills — FillRoundedRect only takes a solid colour).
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

/// A vertical-gradient-filled rounded rect (top→bottom).
let private gradRR x y w h r (top: Color) (bot: Color) : Cmd =
    FillPath(roundRect x y w h r, LinearGradient(vec2 x y, vec2 x (y + h),
                                                 [ { Offset = 0.0; StopColor = top }; { Offset = 1.0; StopColor = bot } ], Pad), NonZero)

// ── the surface painter — the heart of each theme's chrome ──
type Kind = Panel | Card | Control | Accent | Well | Track | SelRow

let private faceColor (t: Theme) (k: Kind) =
    match k with
    | Panel -> t.Panel | Card -> t.Card | Control -> t.Control
    | Accent -> t.Accent | Well -> t.Track | Track -> t.Track | SelRow -> t.Sel

/// Paint a raised/sunken face at local (x,y,w,h). `r` is the corner radius to use.
let private face (t: Theme) (k: Kind) (x: float) (y: float) (w: float) (h: float) (r: float) : Cmd list =
    let fill = faceColor t k
    let sunken = (k = Well || k = Track)
    // optional vertical sheen (BeOS / Platinum): replace the solid fill with a faint gradient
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
        let bw = faceColor t k
        let border = if sunken then t.Border else t.Border
        [ FillRoundedRect(rect x y w h, r * 1.0<px>, bw) ]
        @ [ StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS border t.BorderW) ]
    | Soft ->
        let shadowCmds =
            match k with
            | Panel | Card -> [ BoxShadow(rect x (y + 2.0) w h, 0.0, 1.0, 9, 0.0<px>, withA Color.black 46, false, Some(r * 1.0<px>)) ]
            | Control | Accent -> [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 3, 0.0<px>, withA Color.black 32, false, Some(r * 1.0<px>)) ]
            | _ -> []
        let border =
            match k with
            | Accent -> darken t.Accent 0.18
            | _ -> t.Border
        let topHi =
            if t.TopHi && (k = Control || k = Accent || k = Card) then
                let hl = if k = Accent then lighten fill 0.18 else lighten fill 0.07
                [ FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA hl 150) ]
            else []
        shadowCmds
        @ [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill) ]
        @ [ StrokeRoundedRect(rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0), r * 1.0<px>, strokeS border 1.0) ]
        @ topHi
    | Subtle ->
        // shadcn + a super-subtle bezel: a 1–2px vertical face gradient, a 1px top highlight and a
        // 1px bottom shade, on a hairline border. Wells invert (recessed) — a 1px top inner shadow.
        let inset = rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0)
        let border = match k with Accent -> darken t.Accent 0.22 | _ -> t.Border
        match k with
        | Panel ->
            [ BoxShadow(rect x (y + 2.0) w h, 0.0, 1.0, 11, 0.0<px>, withA Color.black 50, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (lighten fill 0.10) 130) ]
        | Card ->
            [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 5, 0.0<px>, withA Color.black 30, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (lighten fill 0.09) 120) ]
        | Control | Accent ->
            let topL = if k = Accent then 0.12 else 0.07
            let botD = if k = Accent then 0.07 else 0.06
            let hi = if k = Accent then 0.26 else 0.18
            [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 2, 0.0<px>, withA Color.black 30, false, Some(r * 1.0<px>))
              gradRR x y w h r (lighten fill topL) (darken fill botD)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.5) (w - 2.0 * r) 1.0, withA (lighten fill hi) 165)        // top bezel highlight
              FillRect(rect (x + r) (y + h - 2.0) (w - 2.0 * r) 1.0, withA (darken fill 0.12) 90) ]  // bottom shade
        | Well | Track ->
            [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (darken fill 0.18) 120) ]      // recessed inner shadow
        | SelRow -> [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill) ]
    | Bevel ->
        let lt, dk = if sunken then t.Dk, t.Lt else t.Lt, t.Dk
        sheenFill x y w h
        @ [ FillRect(rect x y w t.BorderW, lt); FillRect(rect x y t.BorderW h, lt)
            FillRect(rect x (y + h - t.BorderW) w t.BorderW, dk); FillRect(rect (x + w - t.BorderW) y t.BorderW h, dk) ]
    | BevelSoft ->
        // outer thin frame + inner top/left highlight + inner bottom/right shade
        let lt, dk = if sunken then t.Dk, t.Lt else t.Lt, t.Dk
        sheenFill x y w h
        @ frame t.Border 1.0 x y w h
        @ [ FillRect(rect (x + 1.0) (y + 1.0) (w - 2.0) 1.0, lt); FillRect(rect (x + 1.0) (y + 1.0) 1.0 (h - 2.0), lt)
            FillRect(rect (x + 1.0) (y + h - 2.0) (w - 2.0) 1.0, dk); FillRect(rect (x + w - 2.0) (y + 1.0) 1.0 (h - 2.0), dk) ]
    | Etch ->
        // austere, but with a CLEAR (still tasteful) effect: raised controls float on a soft drop
        // shadow with a 1px top highlight + bottom shade; wells are visibly recessed (inset shadow);
        // panel & cards cast soft shadows. The depth reads — no gradient, no gel.
        let inset = rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0)
        let border = match k with Accent -> darken t.Accent 0.20 | _ -> t.Border
        match k with
        | Control | Accent ->
            [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 4, 0.0<px>, withA Color.black 30, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0)
              FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA (lighten fill 0.7) 120)
              FillRect(rect (x + r) (y + h - 2.0) (w - 2.0 * r) 1.0, withA (darken fill 0.30) 55) ]
        | Well | Track ->
            [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              BoxShadow(rect x y w h, 0.0, 1.0, 3, 0.0<px>, withA Color.black 52, true, Some(r * 1.0<px>))
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0) ]
        | Panel ->
            [ BoxShadow(rect x (y + 2.0) w h, 0.0, 1.0, 10, 0.0<px>, withA Color.black 38, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0) ]
        | Card ->
            [ BoxShadow(rect x (y + 1.0) w h, 0.0, 1.0, 5, 0.0<px>, withA Color.black 24, false, Some(r * 1.0<px>))
              FillRoundedRect(rect x y w h, r * 1.0<px>, fill)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0) ]
        | SelRow -> [ FillRoundedRect(rect x y w h, r * 1.0<px>, fill) ]
    | Frost ->
        // GL only: each widget is a frosted-glass pane — it BLURS the faint wash behind it
        // (BackdropFilter) and tints it translucent. The accent button adds a gentle gradient sheen.
        // This is a real shader effect living in the widgets, not a drop shadow.
        let inset = rect (x + 0.5) (y + 0.5) (w - 1.0) (h - 1.0)
        let path = roundRect x y w h r
        let border = match k with Accent -> darken t.Accent 0.22 | _ -> t.Border
        match k with
        | Well | Track ->
            [ BackdropFilter(path, NonZero, [ Blur 9 ],
                             [ FillRoundedRect(rect x y w h, r * 1.0<px>, withA t.Track 140)
                               FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA Color.black 30) ])
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0) ]
        | Control ->
            [ BackdropFilter(path, NonZero, [ Blur 8 ],
                             [ FillRoundedRect(rect x y w h, r * 1.0<px>, withA t.Control 188)
                               FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA Color.white 90) ])
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0) ]
        | Card ->
            [ BackdropFilter(path, NonZero, [ Blur 12 ],
                             [ FillRoundedRect(rect x y w h, r * 1.0<px>, withA t.Card 165)
                               FillRect(rect (x + r) (y + 1.0) (w - 2.0 * r) 1.0, withA Color.white 64) ])
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS t.Border 1.0) ]
        | Accent ->
            [ FillRoundedRect(rect x y w h, r * 1.0<px>, t.Accent)
              FillPath(roundRect x y w h r,
                       LinearGradient(vec2 x y, vec2 (x + w * 0.45) (y + h),
                                      [ { Offset = 0.0; StopColor = withA Color.white 56 }; { Offset = 0.55; StopColor = withA Color.white 0 } ], Pad), NonZero)
              StrokeRoundedRect(inset, r * 1.0<px>, strokeS border 1.0) ]
        | Panel -> [ FillRoundedRect(rect x y w h, r * 1.0<px>, withA t.Panel 110) ]
        | SelRow -> [ FillRoundedRect(rect x y w h, r * 1.0<px>, withA t.Sel 150) ]

// ── a container that paints a themed surface behind a sized child ──
let private surfaceBox (paintBg: float -> float -> float -> float -> Cmd list) (child: Element) : Element =
    let e = Element()
    child.Parent <- Some e
    e.Children.Add child
    e.LayoutFn <- fun e cns -> child.Layout cns; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size
    e.PaintFn <- fun e x y -> paintBg x y e.Size.W e.Size.H @ child.Paint(x, y)
    e

/// Wrap a subtree so it renders supersampled (smooth diagonal/curve edges).
let private aa (samples: int) (child: Element) : Element =
    let e = Element()
    child.Parent <- Some e
    e.Children.Add child
    e.LayoutFn <- fun e cns -> child.Layout cns; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size
    e.PaintFn <- fun e x y -> [ AntiAlias(samples, child.Paint(x, y)) ]
    e

// ── widgets (each a fixed-size canvasAt block of content width `cw`) ──
let private labelH = 16.0

let private titleBar (t: Theme) (cw: float) : Element =
    canvasAt cw 44.0 (fun () ->
        [ gtext true 17.0 t.Text 0.0 1.0 t.Name
          gtext false 11.5 t.Dim 0.0 25.0 t.Blurb ])

let private sep (t: Theme) (cw: float) : Element =
    canvasAt cw 13.0 (fun () ->
        match t.Chrome with
        | Bevel | BevelSoft -> [ FillRect(rect 0.0 6.0 cw 1.0, t.Dk); FillRect(rect 0.0 7.0 cw 1.0, t.Lt) ]
        | _ -> [ FillRect(rect 0.0 6.0 cw 1.0, t.Border) ])

let private sectionLabel (t: Theme) (cw: float) (s: string) : Element =
    canvasAt cw 22.0 (fun () -> [ gtextV true 11.0 t.Mute 0.0 4.0 18.0 (s.ToUpper()) ])

let private fieldInput (t: Theme) (cw: float) (lbl: string) (value: string) : Element =
    let cTop = labelH + 6.0
    canvasAt cw (cTop + t.RowH) (fun () ->
        [ yield gtext false 11.5 t.Dim 1.0 0.0 lbl
          yield! face t Well 0.0 cTop cw t.RowH t.Radius
          yield gtextV false t.Font t.Text 11.0 cTop t.RowH value
          let cx = 11.0 + tw false t.Font value + 1.5
          yield FillRect(rect cx (cTop + (t.RowH - t.Font - 2.0) / 2.0) 1.5 (t.Font + 2.0), withA t.Accent 220) ])

let private fieldSelect (t: Theme) (cw: float) (lbl: string) (value: string) : Element =
    let cTop = labelH + 6.0
    canvasAt cw (cTop + t.RowH) (fun () ->
        let cy = cTop + t.RowH / 2.0
        [ yield gtext false 11.5 t.Dim 1.0 0.0 lbl
          yield! face t Control 0.0 cTop cw t.RowH t.Radius
          yield gtextV false t.Font t.Text 11.0 cTop t.RowH value
          yield StrokePath([ MoveTo(vec2 (cw - 18.0) (cy - 2.0)); LineTo(vec2 (cw - 14.0) (cy + 2.5)); LineTo(vec2 (cw - 10.0) (cy - 2.0)) ], strokeS t.Dim 1.3) ])

let private slider (t: Theme) (cw: float) (lbl: string) (frac: float) (valueStr: string) : Element =
    let cTop = labelH + 6.0
    let areaH = 26.0
    canvasAt cw (cTop + areaH) (fun () ->
        let valW = 44.0
        let trackW = cw - valW
        let cy = cTop + areaH / 2.0
        let kx = trackW * frac
        [ yield gtext false 11.5 t.Dim 1.0 0.0 lbl
          yield! face t Track 0.0 (cy - 3.0) trackW 6.0 3.0
          yield FillRoundedRect(rect 0.0 (cy - 3.0) (max 6.0 kx) 6.0, 3.0<px>, t.Accent)
          yield FillCircle(vec2 kx cy, 8.0<px>, t.Border)          // knob border ring
          yield FillCircle(vec2 kx cy, 6.5<px>, lighten t.Card 0.06)  // knob face
          yield gtextV false t.Font t.Dim (cw - valW + 6.0) cTop areaH valueStr ])

let private segmented (t: Theme) (cw: float) (lbl: string) (opts: string list) (selIdx: int) : Element =
    let cTop = labelH + 6.0
    canvasAt cw (cTop + t.RowH) (fun () ->
        let n = opts.Length
        let segW = cw / float n
        [ yield gtext false 11.5 t.Dim 1.0 0.0 lbl
          yield! face t Track 0.0 cTop cw t.RowH t.Radius
          for i in 0 .. n - 1 do
              let sx = float i * segW
              let opt = opts.[i]
              let sel = i = selIdx
              if sel then yield! face t Control (sx + 3.0) (cTop + 3.0) (segW - 6.0) (t.RowH - 6.0) (max 0.0 (t.Radius - 2.0))
              let col = if sel then t.Text else t.Dim
              let txw = tw (sel) t.Font opt
              yield gtextV sel t.Font col (sx + (segW - txw) / 2.0) cTop t.RowH opt ])

let private switchesRow (t: Theme) (cw: float) : Element =
    let h = 26.0
    canvasAt cw h (fun () ->
        let by = (h - 16.0) / 2.0
        // checkbox (checked) — check is drawn relative to the box's actual top (offset by `by`)
        let cb = face t Accent 0.0 by 16.0 16.0 (min 4.0 t.Radius)
        let chk = StrokePath([ MoveTo(vec2 3.8 (by + 8.4)); LineTo(vec2 6.6 (by + 11.2)); LineTo(vec2 12.2 (by + 5.0)) ], strokeS t.AccentText 1.8)
        // toggle (on), right side
        let tw0 = 36.0
        let th0 = 20.0
        let tx = cw - tw0
        let ty = (h - th0) / 2.0
        let track = FillRoundedRect(rect tx ty tw0 th0, (th0 / 2.0) * 1.0<px>, t.Accent)
        let knob = FillCircle(vec2 (tx + tw0 - th0 / 2.0) (ty + th0 / 2.0), (th0 / 2.0 - 2.5) * 1.0<px>, c 250 250 250)
        let tlbl = "Dark UI"
        let tlx = tx - 8.0 - tw false t.Font tlbl
        [ yield! cb; yield chk
          yield gtextV false t.Font t.Text 22.0 0.0 h "Snap to grid"
          yield gtextV false t.Font t.Text tlx 0.0 h tlbl
          yield track; yield knob ])

let private card (t: Theme) (cw: float) : Element =
    let h = 96.0
    canvasAt cw h (fun () ->
        let p = 13.0
        let barY = 56.0
        let barW = cw - 2.0 * p
        [ yield! face t Card 0.0 0.0 cw h t.PanelRadius
          yield gtext true 13.0 t.Text p 12.0 "Storage"
          yield gtext false 12.0 t.Dim p 33.0 "412 MB of 2 GB used"
          yield! face t Track p barY barW 7.0 3.5
          yield FillRoundedRect(rect p barY (barW * 0.21) 7.0, 3.5<px>, t.Accent)
          yield gtext false 11.0 t.Mute p 74.0 "Upgrade for more space" ])

let private listView (t: Theme) (cw: float) : Element =
    let rowH = 30.0
    let rows = [ "Layers.psd", "2 days ago", true; "Reference.png", "last week", false ]
    canvasAt cw (rowH * float rows.Length) (fun () ->
        [ for i in 0 .. rows.Length - 1 do
            let (name, meta, selected) = rows.[i]
            let y = float i * rowH
            if selected then
                let rr = match t.Chrome with Bevel | BevelSoft -> 0.0 | _ -> t.Radius
                yield FillRoundedRect(rect 0.0 y cw rowH, rr * 1.0<px>, t.Sel)
            let fg = if selected then t.SelText else t.Text
            let dot = if selected then t.Accent else t.Mute
            yield FillCircle(vec2 11.0 (y + rowH / 2.0), 3.5<px>, dot)
            yield gtextV false t.Font fg 24.0 y rowH name
            let mw = tw false 11.5 meta
            yield gtextV false 11.5 (if selected then withA t.SelText 200 else t.Mute) (cw - mw - 4.0) y rowH meta ])

let private buttons (t: Theme) (cw: float) : Element =
    let h = 40.0
    canvasAt cw h (fun () ->
        let bh = t.RowH
        let by = (h - bh) / 2.0
        let prim = "Save changes"
        let sec = "Cancel"
        let pw = tw true t.Font prim + 34.0
        let sw = tw false t.Font sec + 30.0
        let px = cw - pw
        let sx = px - 10.0 - sw
        [ yield! face t Control sx by sw bh t.Radius
          yield gtextV false t.Font t.Text (sx + (sw - tw false t.Font sec) / 2.0) by bh sec
          yield! face t Accent px by pw bh t.Radius
          yield gtextV true t.Font t.AccentText (px + (pw - tw true t.Font prim) / 2.0) by bh prim ])

// ── compose the inspector panel ──────────────────────────
let panelW = 408.0

let private galleryBody (t: Theme) (cw: float) (header: bool) : Element =
    columnA MStart CStart t.Gap
        [ if header then yield titleBar t cw
          if header then yield sep t cw
          yield sectionLabel t cw "Profile"
          yield fieldInput t cw "Display name" "Ada Lovelace"
          yield fieldSelect t cw "Workspace" "Engineering"
          yield slider t cw "Opacity" 0.72 "72%"
          yield segmented t cw "View" [ "Canvas"; "Layers"; "History" ] 0
          yield switchesRow t cw
          yield card t cw
          yield listView t cw
          yield buttons t cw ]

let gallery (t: Theme) : Element =
    let cw = panelW - 2.0 * t.Pad
    let panel = surfaceBox (fun x y w h -> face t Panel x y w h t.PanelRadius) (padding t.Pad (galleryBody t cw true))
    aa 4 (filledBox t.Bg (center panel))

// ── fancy themes (GL/GLES only): procedural shader background + frosted-glass panel ──
// These need the GL backend (ShaderFill + BackdropFilter blur), rendered headlessly via EGL.

/// A flowing "aurora" — dark navy base with three sine-warped colour ribbons.
let private auroraBg (w: float) (h: float) : Cmd list =
    let wf, hf = float32 w, float32 h
    [ ShaderFill(rect 0.0 0.0 w h,
        <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let baseR = 0.030f + 0.020f * v
            let baseG = 0.045f + 0.030f * v
            let baseB = 0.090f + 0.065f * v
            let c1 = 0.34f + 0.10f * Gpu.GpuMath.sin' (u * 5.2f + 0.4f)
            let band1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.17f (Gpu.GpuMath.abs' (v - c1))
            let c2 = 0.52f + 0.12f * Gpu.GpuMath.sin' (u * 3.6f + 2.2f)
            let band2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.20f (Gpu.GpuMath.abs' (v - c2))
            let c3 = 0.70f + 0.10f * Gpu.GpuMath.sin' (u * 4.4f + 4.1f)
            let band3 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.15f (Gpu.GpuMath.abs' (v - c3))
            let r = baseR + band1 * 0.10f + band2 * 0.42f + band3 * 0.06f
            let g = baseG + band1 * 0.52f + band2 * 0.22f + band3 * 0.36f
            let b = baseB + band1 * 0.50f + band2 * 0.62f + band3 * 0.58f
            Gpu.mkVec4 r g b 1.0f @>) ]

/// A soft pastel "mesh gradient" — four colour blobs blended over near-white.
let private spectrumBg (w: float) (h: float) : Cmd list =
    let wf, hf = float32 w, float32 h
    [ ShaderFill(rect 0.0 0.0 w h,
        <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let b1 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.62f (Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.18f) (v - 0.22f)))
            let b2 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.62f (Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.84f) (v - 0.16f)))
            let b3 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.68f (Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.70f) (v - 0.86f)))
            let b4 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 0.62f (Gpu.GpuMath.length (Gpu.mkVec2 (u - 0.12f) (v - 0.92f)))
            let r = 0.93f + b1 * 0.05f - b2 * 0.12f + b3 * 0.04f - b4 * 0.10f
            let g = 0.92f - b1 * 0.04f - b2 * 0.02f - b3 * 0.06f + b4 * 0.05f
            let b = 0.95f - b1 * 0.08f + b2 * 0.06f + b3 * 0.07f - b4 * 0.02f
            Gpu.mkVec4 r g b 1.0f @>) ]

let aurora =
    { Name = "Aurora"; Blurb = "glass · shader + backdrop blur"; Chrome = Soft
      Bg = c 10 12 20; Panel = c 24 28 42; Card = c 32 38 54; Control = c 44 52 70
      Track = c 30 36 50; Border = c 78 90 118; Lt = c 96 110 140; Dk = c 10 12 18
      Text = c 234 238 248; Dim = c 172 184 206; Mute = c 124 138 164
      Accent = c 96 206 214; AccentText = c 8 26 30; Sel = c 52 74 102; SelText = c 232 240 248
      Radius = 8.0; PanelRadius = 16.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let spectrum =
    { Name = "Spectrum"; Blurb = "glass · mesh gradient"; Chrome = Soft
      Bg = c 236 236 240; Panel = c 252 252 255; Card = c 248 248 252; Control = c 255 255 255
      Track = c 242 242 247; Border = c 222 222 230; Lt = c 255 255 255; Dk = c 205 205 214
      Text = c 32 30 42; Dim = c 104 102 118; Mute = c 150 148 162
      Accent = c 122 92 214; AccentText = c 250 250 254; Sel = c 232 228 246; SelText = c 40 28 78
      Radius = 8.0; PanelRadius = 16.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

// ── faint single-hue background washes (to offset austere chrome) ──
/// A near-neutral base with a soft single-colour glow pooled toward (cx,cy). `strength` keeps it faint.
let private washCorner (baseCol: Color) (glowCol: Color) (cx: float) (cy: float) (strength: float) (w: float) (h: float) : Cmd list =
    let wf, hf = float32 w, float32 h
    let br, bgc, bb = float32 baseCol.R / 255.0f, float32 baseCol.G / 255.0f, float32 baseCol.B / 255.0f
    let gr, gg, gb = float32 glowCol.R / 255.0f, float32 glowCol.G / 255.0f, float32 glowCol.B / 255.0f
    let cxf, cyf, st = float32 cx, float32 cy, float32 strength
    [ ShaderFill(rect 0.0 0.0 w h,
        <@ fun (vPos: Gpu.vec2) ->
            let u = vPos.x / wf
            let v = vPos.y / hf
            let d = Gpu.GpuMath.length (Gpu.mkVec2 (u - cxf) (v - cyf))
            let g0 = 1.0f - Gpu.GpuMath.smoothstep 0.0f 1.05f d
            let g = g0 * g0 * st
            Gpu.mkVec4 (br + (gr - br) * g) (bgc + (gg - bgc) * g) (bb + (gb - bb) * g) 1.0f @>) ]

/// A faint diagonal two-tone wash.
let private washDiag (c1: Color) (c2: Color) (w: float) (h: float) : Cmd list =
    let wf, hf = float32 w, float32 h
    let r1, g1, b1 = float32 c1.R / 255.0f, float32 c1.G / 255.0f, float32 c1.B / 255.0f
    let r2, g2, b2 = float32 c2.R / 255.0f, float32 c2.G / 255.0f, float32 c2.B / 255.0f
    [ ShaderFill(rect 0.0 0.0 w h,
        <@ fun (vPos: Gpu.vec2) ->
            let t = (vPos.x / wf + vPos.y / hf) * 0.5f
            Gpu.mkVec4 (r1 + (r2 - r1) * t) (g1 + (g2 - g1) * t) (b1 + (b2 - b1) * t) 1.0f @>) ]

// ── batch 2 (light · within-window vibrancy) ──
// The WHOLE window is a sheet of frosted glass over a faint colour wash (no desktop — fills the
// frame). Vibrancy is NON-UNIFORM: surface colours carry per-kind alpha, so the wash shows through
// each widget by a different amount — wells barely there, cards medium, accent buttons near-solid.
// Surface alphas (low = more show-through):  Track≈64  Control≈128  Card≈172  Sel≈112  Accent≈234.

// Classic + vibrancy (anachronistic): period bevel chrome rendered as frosted glass.
let atrium =    // Mac-Platinum fine bevel · cool blue
    { Name = "Atrium"; Blurb = "platinum bevel · blue glass"; Chrome = BevelSoft
      Bg = c 224 230 240; Panel = c 244 248 252; Card = ca 244 247 252 172; Control = ca 250 252 255 150
      Track = ca 255 255 255 70; Border = ca 150 162 184 150; Lt = ca 255 255 255 200; Dk = ca 150 160 180 150
      Text = c 26 32 44; Dim = c 92 102 122; Mute = c 140 150 168
      Accent = ca 60 100 168 236; AccentText = c 248 250 254; Sel = ca 150 184 236 120; SelText = c 18 44 86
      Radius = 3.0; PanelRadius = 4.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 31.0; Pad = 16.0; Gap = 12.0 }

let veranda =   // Motif 2px bevel · warm
    { Name = "Veranda"; Blurb = "motif bevel · warm glass"; Chrome = Bevel
      Bg = c 226 220 212; Panel = c 240 236 230; Card = ca 246 242 235 172; Control = ca 248 244 237 150
      Track = ca 255 254 250 76; Border = ca 176 168 154 160; Lt = ca 255 255 252 200; Dk = ca 168 160 146 160
      Text = c 40 34 28; Dim = c 104 96 86; Mute = c 150 142 130
      Accent = ca 150 96 60 236; AccentText = c 250 246 240; Sel = ca 150 96 60 150; SelText = c 250 246 240
      Radius = 1.0; PanelRadius = 1.0; BorderW = 2.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 30.0; Pad = 15.0; Gap = 11.0 }

// Austere monochrome chrome (1px / no borders, near-black accents) + a faint single hue in the glass.
let linen =     // warm sand
    { Name = "Linen"; Blurb = "austere · warm glass"; Chrome = Hairline
      Bg = c 238 233 224; Panel = c 250 248 243; Card = ca 250 248 243 172; Control = ca 253 251 247 128
      Track = ca 255 255 252 64; Border = ca 206 198 184 140; Lt = c 255 255 255; Dk = c 208 203 194
      Text = c 36 32 27; Dim = c 104 98 88; Mute = c 150 143 131
      Accent = ca 44 39 33 236; AccentText = c 250 248 243; Sel = ca 214 196 168 112; SelText = c 36 32 27
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let seafoam =   // mint / teal
    { Name = "Seafoam"; Blurb = "austere · mint glass"; Chrome = Hairline
      Bg = c 226 237 233; Panel = c 246 251 249; Card = ca 246 251 249 172; Control = ca 250 253 252 128
      Track = ca 253 255 254 64; Border = ca 196 214 208 140; Lt = c 255 255 255; Dk = c 200 214 208
      Text = c 26 35 32; Dim = c 94 106 101; Mute = c 140 152 147
      Accent = ca 26 36 33 236; AccentText = c 246 251 249; Sel = ca 150 210 190 112; SelText = c 20 40 35
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let blush =     // coral / pink
    { Name = "Blush"; Blurb = "austere · coral glass"; Chrome = Hairline
      Bg = c 240 230 230; Panel = c 251 247 247; Card = ca 251 247 247 172; Control = ca 254 251 251 128
      Track = ca 255 253 253 64; Border = ca 222 208 208 140; Lt = c 255 255 255; Dk = c 214 200 200
      Text = c 38 30 31; Dim = c 108 96 98; Mute = c 152 140 142
      Accent = ca 42 32 34 236; AccentText = c 251 247 247; Sel = ca 240 196 200 112; SelText = c 44 28 31
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let periwinkle =  // blue-violet
    { Name = "Periwinkle"; Blurb = "austere · violet glass"; Chrome = Hairline
      Bg = c 230 231 242; Panel = c 248 249 253; Card = ca 248 249 253 172; Control = ca 251 252 255 128
      Track = ca 254 254 255 64; Border = ca 210 213 230 140; Lt = c 255 255 255; Dk = c 204 208 224
      Text = c 30 32 42; Dim = c 100 104 120; Mute = c 146 150 166
      Accent = ca 34 36 50 236; AccentText = c 248 249 253; Sel = ca 196 202 244 112; SelText = c 28 34 70
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let meadow =    // citron / green, flat (no borders)
    { Name = "Meadow"; Blurb = "austere flat · citron glass"; Chrome = Flat
      Bg = c 235 239 224; Panel = c 249 250 243; Card = ca 249 250 243 172; Control = ca 252 253 247 128
      Track = ca 255 255 250 64; Border = ca 212 220 196 140; Lt = c 255 255 255; Dk = c 208 216 192
      Text = c 33 38 26; Dim = c 100 106 88; Mute = c 146 152 132
      Accent = ca 38 44 28 236; AccentText = c 249 250 243; Sel = ca 206 224 150 112; SelText = c 34 42 22
      Radius = 7.0; PanelRadius = 10.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

type Fancy = { Base: Theme; Bg: float -> float -> Cmd list; Blur: int; TintA: int }
let fancyAll : Fancy list =
    [ { Base = atrium;     Bg = washCorner (c 214 226 244) (c 120 168 232) 0.85 0.12 0.95; Blur = 16; TintA = 138 }
      { Base = veranda;    Bg = washCorner (c 222 214 204) (c 226 176 120) 0.16 0.10 0.95; Blur = 14; TintA = 144 }
      { Base = linen;      Bg = washCorner (c 234 226 214) (c 234 184 130) 0.86 0.12 1.00; Blur = 16; TintA = 136 }
      { Base = seafoam;    Bg = washCorner (c 220 236 230) (c 110 206 178) 0.18 0.86 0.95; Blur = 16; TintA = 136 }
      { Base = blush;      Bg = washCorner (c 238 224 224) (c 244 158 170) 0.85 0.14 0.95; Blur = 16; TintA = 138 }
      { Base = periwinkle; Bg = washCorner (c 224 226 244) (c 140 154 240) 0.16 0.85 0.95; Blur = 16; TintA = 138 }
      { Base = meadow;     Bg = washDiag   (c 236 240 222) (c 196 222 132);                Blur = 14; TintA = 138 } ]

/// An element that fills its constraints, paints a shader background, then its child on top.
let private shaderBgBox (bg: float -> float -> Cmd list) (child: Element) : Element =
    let e = Element()
    child.Parent <- Some e
    e.Children.Add child
    e.LayoutFn <- fun e cns -> child.Layout cns; child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = cns.MaxW; H = cns.MaxH }
    e.PaintFn <- fun e x y -> bg e.Size.W e.Size.H @ child.Paint(x, y)
    e

let fancyGallery (f: Fancy) : Element =
    let t = f.Base
    let rectP x y w h = [ MoveTo(vec2 x y); LineTo(vec2 (x + w) y); LineTo(vec2 (x + w) (y + h)); LineTo(vec2 x (y + h)); Close ]
    // The whole window is one sheet of frosted glass: fills the frame, blurs the colour wash beneath
    // it, tints translucent. The content's widgets are translucent too (per-kind alpha), so the wash
    // shows through each by a different amount — that's the vibrancy, no desktop required.
    let frostFill (child: Element) : Element =
        let e = Element()
        child.Parent <- Some e
        e.Children.Add child
        e.LayoutFn <- fun e cns -> child.Layout(BoxConstraints.loose cns.MaxW cns.MaxH); child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = cns.MaxW; H = cns.MaxH }
        e.PaintFn <- fun e x y ->
            let w, h = e.Size.W, e.Size.H
            BackdropFilter(rectP x y w h, NonZero, [ Blur f.Blur ],
                           [ FillRect(rect x y w h, withA t.Panel f.TintA)
                             FillRect(rect x y w 1.0, withA Color.white 56) ]) :: child.Paint(x, y)
        e
    let cw = 460.0
    shaderBgBox f.Bg (frostFill (center (fixedWidth cw (galleryBody t cw true))))

// ── frost batch (GL): the shader effect lives IN the widgets. Over a faint wash, the wells & card
// are frosted glass (BackdropFilter blur) and the accent gets a gentle gradient sheen. No frosted
// window — just the substrate + frosted controls.
let aero =      // Aero blue frost
    { Name = "Aero"; Blurb = "frost · blue"; Chrome = Frost
      Bg = c 214 228 244; Panel = c 244 249 255; Card = c 240 247 255; Control = c 248 252 255
      Track = c 234 242 252; Border = c 198 212 232; Lt = c 255 255 255; Dk = c 198 212 232
      Text = c 26 36 50; Dim = c 90 104 126; Mute = c 138 152 172
      Accent = c 54 120 214; AccentText = c 248 251 255; Sel = c 200 222 248; SelText = c 14 50 104
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let dew =       // mint/teal frost
    { Name = "Dew"; Blurb = "frost · mint"; Chrome = Frost
      Bg = c 214 238 230; Panel = c 244 252 249; Card = c 240 250 247; Control = c 248 253 251
      Track = c 234 248 242; Border = c 198 226 216; Lt = c 255 255 255; Dk = c 198 226 216
      Text = c 24 40 36; Dim = c 90 110 104; Mute = c 138 158 150
      Accent = c 36 150 134; AccentText = c 246 252 250; Sel = c 198 236 226; SelText = c 12 56 48
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let sandstone = // warm frost
    { Name = "Sandstone"; Blurb = "frost · warm"; Chrome = Frost
      Bg = c 238 228 214; Panel = c 252 248 242; Card = c 250 245 238; Control = c 253 250 245
      Track = c 246 240 230; Border = c 226 212 192; Lt = c 255 255 255; Dk = c 226 212 192
      Text = c 42 34 26; Dim = c 110 100 86; Mute = c 158 146 128
      Accent = c 192 124 64; AccentText = c 250 245 238; Sel = c 244 226 200; SelText = c 80 50 22
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let smoke =     // neutral monochrome frost
    { Name = "Smoke"; Blurb = "frost · monochrome"; Chrome = Frost
      Bg = c 222 226 232; Panel = c 248 250 253; Card = c 244 246 250; Control = c 250 252 255
      Track = c 238 241 246; Border = c 206 211 220; Lt = c 255 255 255; Dk = c 206 211 220
      Text = c 30 34 42; Dim = c 98 105 118; Mute = c 146 153 166
      Accent = c 92 102 118; AccentText = c 244 247 251; Sel = c 214 220 230; SelText = c 30 38 52
      Radius = 8.0; PanelRadius = 12.0; BorderW = 1.0; Sheen = false; TopHi = false
      Font = 13.0; RowH = 33.0; Pad = 18.0; Gap = 12.0 }

let frostAll : Fancy list =
    [ { Base = aero;      Bg = washCorner (c 206 224 246) (c 118 168 234) 0.85 0.12 0.90; Blur = 0; TintA = 0 }
      { Base = dew;       Bg = washCorner (c 210 238 230) (c 96 202 178)  0.16 0.86 0.90; Blur = 0; TintA = 0 }
      { Base = sandstone; Bg = washCorner (c 236 224 208) (c 232 178 122) 0.85 0.14 0.92; Blur = 0; TintA = 0 }
      { Base = smoke;     Bg = washCorner (c 220 224 230) (c 158 172 196) 0.82 0.82 0.78; Blur = 0; TintA = 0 } ]

/// Frost batch render: the faint wash substrate + the form, whose widgets are frosted glass (the
/// frosting happens per-widget in the Frost chrome). No frosted window pane.
let frostGallery (f: Fancy) : Element =
    let cw = 460.0
    shaderBgBox f.Bg (center (fixedWidth cw (galleryBody f.Base cw true)))

// ── batch 3 (austere · effects in the widgets): flat, austere LIGHT chrome with ONE quiet accent
// each, and the effect kept INSIDE the widgets — Hairline (truly flat, just a 1px border), Etch (a
// whisper of 1px bevel + a faint inset well), Soft (a faint shadow + 1px highlight hint). No backdrop
// wash, no gloss. Like the austere+vibrant batch, but the dimension lives in the controls.
let private austere name blurb chrome topHi accent accentText sel selText =
    { Name = name; Blurb = blurb; Chrome = chrome
      Bg = c 228 230 234; Panel = c 250 251 253; Card = c 246 247 250; Control = c 250 251 254
      Track = c 240 242 246; Border = c 217 221 229; Lt = c 255 255 255; Dk = c 206 210 218
      Text = c 32 36 44; Dim = c 100 107 120; Mute = c 148 155 167
      Accent = accent; AccentText = accentText; Sel = sel; SelText = selText
      Radius = 7.0; PanelRadius = 11.0; BorderW = 1.0; Sheen = false; TopHi = topHi
      Font = 13.0; RowH = 32.0; Pad = 18.0; Gap = 12.0 }

let austereAll : Theme list =
    [ austere "Bond"  "soft depth · blue"  Etch false (c 68 116 192) (c 249 251 254) (c 216 228 246) (c 20 52 102)
      austere "Clay"  "soft depth · clay"  Etch false (c 170 104 70) (c 250 246 242) (c 240 226 215) (c 78 46 28)
      austere "Mint"  "soft depth · teal"  Etch false (c 56 146 138) (c 246 252 251) (c 212 235 230) (c 14 56 50)
      austere "Haze"  "soft depth · slate" Etch false (c 96 116 168) (c 249 251 254) (c 220 226 242) (c 28 46 92)
      austere "Wheat" "soft depth · amber" Etch false (c 196 146 60) (c 44 32 10)    (c 244 230 198) (c 74 52 14)
      austere "Sage"  "soft depth · sage"  Etch false (c 92 150 96)  (c 247 252 247) (c 216 234 216) (c 24 58 28) ]

// ── live view: a tab strip to flip between themes ─────────
let view () : Element =
    let cur = signal 0
    let count = all.Length
    // ←/→ cycle themes
    Wisp.Host.keyHandler.Value <-
        (fun kc _ _ ->
            match kc with
            | 113 -> cur.Value <- (cur.Peek() + count - 1) % count   // ArrowLeft
            | 114 -> cur.Value <- (cur.Peek() + 1) % count           // ArrowRight
            | _ -> ())
    dyn (fun () -> cur.Value) (fun () ->
        let t = all.[cur.Peek()]
        // each tab is a content-sized clickable pill; the active one is filled with the accent
        let tab i (th: Theme) =
            let active = i = cur.Peek()
            clickable (fun () -> cur.Value <- i)
                (roundedBackground 7.0 (if active then t.Accent else t.Panel)
                    (padXY 11.0 6.0 (text 13.0 (if active then t.AccentText else t.Dim) th.Name)))
        let tabBar =
            heightBox 48.0
                (filledBox t.Panel
                    (padding 8.0 (rowA MStart CCenter 5.0 [ for i in 0 .. count - 1 -> tab i all.[i] ])))
        column [ tabBar; hrule 1.0 t.Border; expanded 1 (gallery t) ])

