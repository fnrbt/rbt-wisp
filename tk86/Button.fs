// Adapted from Tk 8.6.17 (tkUnixButton.c, tkUnix3d.c, tk3d.c, tkFont.c).
// Copyright (c) 1990-1994 The Regents of the University of California.
// Copyright (c) 1994-1998 Sun Microsystems, Inc.
// See LICENSE-Tk for terms of use and the disclaimer of warranties.
module Wisp.Tk86Button

open Wisp.Tk86Raster

let private normal = 0xd9d9d9
let private hover = 0xececec
let private disabledFg = 0xa3a3a3
let private inset = 2 // 1px focus highlight plus 1px border (even when flat)

// TkpGetShadows computes in 16-bit XColor space. TrueColor uses the high byte.
let private shadows rgb =
    let r = (rgb >>> 16 &&& 255) * 257
    let g = (rgb >>> 8 &&& 255) * 257
    let b = (rgb &&& 255) * 257
    let intensity = 65535
    let darkBase = 0.5 * float r * float r + float g * float g + 0.28 * float b * float b < 0.05 * float intensity * float intensity
    let dark c = if darkBase then (intensity + 3 * c) / 4 else 60 * c / 100
    let light c =
        if float g > 0.95 * float intensity then 90 * c / 100
        else max (min intensity (14 * c / 10)) ((intensity + c) / 2)
    let pack f = ((f r >>> 8) <<< 16) ||| ((f g >>> 8) <<< 8) ||| (f b >>> 8)
    struct (pack light, pack dark)

/// One-pixel Tk_Draw3DRectangle. The top-right corner belongs to the top
/// bevel; the bottom-left belongs to the left bevel, not the bottom.
let bevel (r: Raster) x y w h background sunken =
    if w >= 2 && h >= 2 then
        let struct (light, dark) = shadows background
        let top = if sunken then dark else light
        let bottom = if sunken then light else dark
        r.Rect(x, y, w, 1, top)
        r.Rect(x, y + 1, 1, h - 1, top)
        r.Rect(x + w - 1, y + 1, 1, h - 1, bottom)
        r.Rect(x + 1, y + h - 1, w - 2, 1, bottom)

/// Traversal highlight is always painted, including the inactive gray ring.
let focusRing (r: Raster) focused =
    let color = if focused then 0 else normal
    r.Rect(0, 0, r.Width, 1, color)
    r.Rect(0, r.Height - 1, r.Width, 1, color)
    if r.Height > 2 then
        r.Rect(0, 1, 1, r.Height - 2, color)
        r.Rect(r.Width - 1, 1, 1, r.Height - 2, color)

let private special = [| '\t'; '\r'; '\n' |]

[<Struct>]
type internal LabelLayout =
    | Single of singleWidth: int
    | Block of blockWidth: int * widths: ResizeArray<int> * runs: ResizeArray<struct (int * int * string)>
    member layout.Width =
        match layout with Single w | Block (w, _, _) -> w
    member layout.Height =
        match layout with Single _ -> linespace | Block (_, widths, _) -> widths.Count * linespace

// Tk_ComputeTextLayout with no automatic wrapping and justify=center. Keep
// ordinary single-line labels on a path requiring no substring allocation.
let internal layoutText (s: string) =
    let mutable next = s.IndexOfAny(special)
    if next < 0 then Single (textWidth s)
    else
        let widths = ResizeArray<int>()
        let runs = ResizeArray<struct (int * int * string)>()
        let mutable start = 0
        let mutable x = 0
        let mutable widest = 0
        let finishLine () =
            widths.Add(x)
            widest <- max widest x
            x <- 0
        while start < s.Length do
            let stop = if next < 0 then s.Length else next
            if stop > start then
                let run = s.Substring(start, stop - start)
                runs.Add(struct (widths.Count, x, run))
                x <- x + textWidth run
            if next >= 0 then
                if s[next] = '\t' then
                    let step = 8 * textWidth "0"
                    x <- x + step - x % step
                else finishLine ()
            start <- stop + 1
            if start < s.Length then next <- s.IndexOfAny(special, start)
        // Tk synthesizes an empty last line for LF but not for CR.
        if s[s.Length - 1] <> '\r' then finishLine ()
        Block (widest, widths, runs)

let internal drawLabel (r: Raster) layout (label: string) x y fg =
    match layout with
    | Single _ -> if label.Length <> 0 then r.Text(x, y, label, fg)
    | Block (w, widths, runs) ->
        for struct (line, offset, run) in runs do
            r.Text(x + (w - widths[line]) / 2 + offset, y + line * linespace, run, fg)

let private indicatorSpace () = 80 * linespace / 100 + textWidth "0"

let measure (label: string) (check: bool) =
    let layout = layoutText label
    // At scaling 1 on the 1024x768 reference screen, 3m and 1m round to
    // 9px and 3px respectively. Pushbuttons reserve 2px for press motion.
    let padx, pady, motion = if check then (1, 1, 0) else (9, 3, 2)
    let extra = if check then indicatorSpace () else 0
    layout.Width + 2 * (padx + inset) + motion + extra,
    layout.Height + 2 * (pady + inset) + motion

// X11 Tk uses a fixed 13px indicator (independent of the space reserved by
// the font metrics). These are the ink spans of the check mark in that tile.
let private tick =
    [| struct (9, 3, 1); struct (8, 4, 2); struct (3, 5, 1); struct (7, 5, 3)
       struct (3, 6, 2); struct (6, 6, 3); struct (3, 7, 5); struct (4, 8, 3); struct (5, 9, 1) |]

let private indicator (r: Raster) x y bg fg disabled selected =
    let struct (light, dark) = shadows bg
    // The entire tile overwrites any overhanging glyphs next to the text.
    r.Rect(x, y, 13, 13, bg)
    r.Rect(x + 1, y + 1, 10, 1, dark)
    r.Rect(x + 1, y + 2, 1, 9, dark)
    r.Rect(x + 11, y + 1, 1, 11, light)
    r.Rect(x + 1, y + 11, 10, 1, light)
    if not disabled then r.Rect(x + 2, y + 2, 9, 9, 0xffffff)
    if selected then
        for struct (dx, dy, width) in tick do r.Rect(x + dx, y + dy, width, 1, fg)

let paint (r: Raster) (label: string) (check: bool) (active: bool) (pressed: bool) (focused: bool) (disabled: bool) (selected: bool) =
    let bg = if active && not disabled then hover else normal
    let fg = if disabled then disabledFg else 0
    r.Rect(0, 0, r.Width, r.Height, bg)

    let layout = layoutText label
    let space = if check then indicatorSpace () else 0
    let sunken = pressed && not disabled && not check
    // In Tk's text-only branch ShiftByOffset receives zero image dimensions,
    // hence the pressed offset depends on window parity, not label parity.
    let anchor outer inner =
        (outer - inner - 2 * inset) / 2 + inset + (if sunken then 1 + outer % 2 else 0)
    let x = anchor r.Width (layout.Width + space) + space
    let y = anchor r.Height layout.Height + ascent
    drawLabel r layout label x y fg

    if check then
        indicator r (x - space / 2 - 6) (r.Height / 2 - 6) bg fg disabled selected
    else
        bevel r 1 1 (r.Width - 2) (r.Height - 2) bg sunken
    focusRing r focused
