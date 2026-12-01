// Geometry and painting follow Tk 8.6.17 tkEntry.c, tkFont.c and entry.tcl.
// Copyright (c) 1990-1994 The Regents of the University of California.
// Copyright (c) 1994-1998 Sun Microsystems, Inc.
// Copyright (c) 2000 Ajuba Solutions.
// Copyright (c) 2002 ActiveState Corporation.
// See LICENSE-Tk for terms and disclaimer of warranties.
module Wisp.Tk86Entry

open System
open Wisp.Tk86Raster

// One pixel each for the traversal highlight, sunken border, and text pad.
let private inset = 3
let private columnWidth = textWidth "0"
let private tabWidth = 8 * columnWidth

let measure (columns:int) =
    2 * inset + max 1 columns * columnWidth, 2 * inset + linespace

// Public edit positions are .NET string offsets. Don't expose an insertion
// position inside a surrogate pair. Tabs are anchored to the unscrolled line.
let private boundary (s:string) i =
    let i = max 0 (min i s.Length)
    if i > 0 && i < s.Length && Char.IsSurrogatePair(s, i-1) then i-1 else i

let private nextTab x = x + tabWidth - x % tabWidth

let private step (s:string) i x =
    let c = s[i]
    if c = '\t' then struct (i+1, nextTab x)
    elif Char.IsSurrogatePair(s, i) then
        struct (i+2, x + glyphWidth (Char.ConvertToUtf32(s, i)))
    else
        struct (i+1, x + glyphWidth (if Char.IsSurrogate c then 0xfffd else int c))

let rec private position (s:string) i x stop limit =
    if i >= stop || x >= limit then x
    else
        let struct (j, nextX) = step s i x
        position s j nextX stop limit

// With no explicit xview, keep the insertion point in view, snapping the
// left edge to a character just as Tk does. Painting and hits use one origin.
let private viewport inset width (value:string) cursor =
    let cursor = boundary value cursor
    let caretX = position value 0 0 cursor Int32.MaxValue
    let minLeft = caretX - max 0 (width - 2 * inset)
    let rec seek i x =
        if x >= minLeft then struct (i, x, caretX)
        else
            let struct (j, nextX) = step value i x
            seek j nextX
    seek 0 0

let internal indexAtWithInset inset width (value:string) cursor x =
    let struct (first, leftX, _) = viewport inset width value cursor
    let right = width - inset - 1
    let hitX = leftX + min right (max inset x) - inset
    let rec find i pos =
        if i = value.Length then i
        else
            let struct (j, nextX) = step value i pos
            if hitX >= nextX then find j nextX
            elif x > right then j
            elif x - inset + leftX - pos < (nextX - pos) / 2 then i
            else j
    find first leftX

/// Nearest insertion gap to a widget-local x, like tk::EntryClosestGap.
let indexAt (width:int) (value:string) (cursor:int) (x:int) =
    indexAtWithInset inset width value cursor x

let private drawText (r:Raster) (value:string) first stop start xOffset baseline fg =
    // Tk lays out tabs but doesn't draw a glyph for them. Pass unbroken
    // text to Xft so that glyph overhang and the final partial glyph survive.
    let rec runs i pos =
        if i < stop && xOffset + pos < r.Width then
            let tab = value.IndexOf('\t', i, stop-i)
            let last = if tab < 0 then stop else tab
            if last > i then
                let run = if i = 0 && last = value.Length then value else value.Substring(i, last-i)
                r.Text(xOffset + pos, baseline, run, fg)
                if tab >= 0 then runs (tab+1) (nextTab (pos + textWidth run))
            elif tab >= 0 then runs (tab+1) (nextTab pos)
    runs first start

let paint (r:Raster) (_columns:int) (value:string) (focused:bool) (disabled:bool)
          (cursor:int) (selection:(int*int) option) =
    let w, h = r.Width, r.Height
    let bg = if disabled then 0xd9d9d9 else 0xffffff
    let fg = if disabled then 0xa3a3a3 else 0x000000
    let struct (first, leftX, caretX) = viewport inset w value cursor
    let baseline = (h - linespace) / 2 + ascent
    let top = (h + 2 * ascent - linespace) / 2 - ascent
    let right = w - inset
    r.Rect(0, 0, w, h, bg)
    // On X11 the selection stays visible without focus. Cursor is drawn
    // above the selection but below text (insertwidth 2, insertborderwidth 0).
    match selection with
    | Some (start, stop) when not disabled && stop > first && stop > start ->
        let a = max first (boundary value start)
        let b = boundary value stop
        let x1 = position value first leftX a (leftX + w) - leftX + inset
        if x1 < right && b > a then
            let x2 = position value a (leftX + x1 - inset) b (leftX + w) - leftX + inset
            r.Rect(x1, top, min x2 w - x1, linespace, 0xc3c3c3)
    | _ -> ()
    let cursorX = inset + caretX - leftX - 1
    if focused && not disabled && cursorX < right then
        r.Rect(cursorX, top, 2, linespace, 0x000000)
    drawText r value first value.Length leftX (inset-leftX) baseline fg
    // Tk overpaints the edges rather than clipping the text to its inset.
    Wisp.Tk86Button.bevel r 1 1 (w-2) (h-2) bg true
    Wisp.Tk86Button.focusRing r focused

// Content of the default-theme textarea. The host supplies the field and arrow.
let internal paintThemedText (r:Raster) inset width (value:string) focused disabled readOnly cursor selection =
    let struct (first, leftX, caretX) = viewport inset width value cursor
    let x = inset-leftX
    let right = width-inset
    let top = (r.Height-linespace)/2
    let baseline = top+ascent
    let fg = if disabled then 0xa3a3a3 else 0
    let caret () =
        if focused && not (disabled || readOnly) then
            r.Rect(min right (x+caretX),top,1,linespace,0)
    let draw a b pos color = drawText r value a b pos x baseline color
    match selection with
    | Some (a,b) when not disabled && b > first && b > a ->
        let a = max first (boundary value a)
        let b = boundary value b
        let start = position value first leftX a Int32.MaxValue
        let stop = position value a start b Int32.MaxValue
        r.Rect(x+start,top,min right (x+stop)-(x+start),linespace,0x4a6984)
        caret ()
        r.WithClip(inset,inset,right-inset,r.Height-2*inset,fun () ->
            draw first a leftX fg
            draw b value.Length stop fg
            draw a b start 0xffffff)
    | _ ->
        caret ()
        r.WithClip(inset,inset,right-inset,r.Height-2*inset,fun () -> draw first value.Length leftX fg)
