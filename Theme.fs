module Wisp.Theme

open Rbt.Renderer

/// Minimal dark token set (the editor is dark). Grown as needed — Wisp's own, no Composit.
module Palette =
    let bg          = Color.rgb 24uy 25uy 28uy
    let surface     = Color.rgb 32uy 34uy 38uy
    let surfaceHigh = Color.rgb 44uy 46uy 52uy
    let border      = Color.rgb 58uy 60uy 66uy
    let text        = Color.rgb 228uy 230uy 234uy
    let textDim     = Color.rgb 150uy 154uy 162uy
    let accent      = Color.rgb 92uy 154uy 232uy
    let accentText  = Color.rgb 248uy 250uy 253uy
    let accentDown  = Color.rgb 64uy 116uy 184uy     // accent, pressed
    let surfaceDown = Color.rgb 26uy 27uy 30uy        // neutral button, pressed
    let surfaceHover = Color.rgb 60uy 62uy 70uy       // hover highlight

module Spacing =
    let xs = 2.0
    let sm = 4.0
    let md = 8.0
    let lg = 12.0
    let xl = 18.0

module Radius =
    let sm = 3.0
    let md = 6.0
    let lg = 10.0

module FontSize =
    let sm = 11.0
    let body = 13.0
    let lg = 16.0
    let xl = 22.0
