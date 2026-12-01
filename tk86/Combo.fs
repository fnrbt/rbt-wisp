// Layout, painting and bindings follow Tk 8.6.17 ttkEntry.c, ttkElements.c and combobox.tcl.
// Copyright (c) 1990-1994 The Regents of the University of California.
// Copyright (c) 1994-1997 and 1999-2000 Sun Microsystems, Inc.
// Copyright (c) 2003-2004 Joe English. See LICENSE-Tk.
module Wisp.Tk86Combo

open System
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Raster

/// Editable accepts the listed values and uses the supplied normalizer for other text.
type Mode = Editable of (string -> string option) | ReadOnly

type ComboInput =
    { Control: Control
      Draft: Signal<string>
      Valid: unit -> bool
      Commit: unit -> bool
      Cancel: unit -> unit }

let private normal, hot, grayInk = 0xd9d9d9, 0xececec, 0xa3a3a3
let private arrowWidth, inset, scrollbarWidth = 13, 2, 15
let private rowHeight = textFont.Linespace + 1
let private dark = function 0xd9d9d9 -> 0x828282 | _ -> 0x8e8e8e
let private arrowX width = max 1 (width-arrowWidth-1)

let private arrow (r: Raster) x y w h background foreground boxed up =
    r.Rect(x,y,w,h,background)
    Tk86Button.bevel r x y w h background false
    if boxed then r.Rect(x,y+1,1,h-1,dark background)
    let half = max 0 (min ((w-6)/2) ((h-7)/2))
    let glyphH = half+1
    let glyphH = glyphH + ((h-6-glyphH) &&& 1)
    let cy = y+(h-glyphH)/2
    let cx = x+w/2
    if w >= 7 && h >= 7 then
        for row = 0 to half do
            let radius = if up then row else half-row
            let yy = if up then cy+row else cy+glyphH-1-half+row
            r.Rect(cx-radius,yy,2*radius+1,1,foreground)

let private paintFace (r: Raster) (s,focused,disabled,caret,selection) hover posted readOnly =
    let w,h = r.Width,r.Height
    let fill = if disabled || readOnly then normal else 0xffffff
    let x = arrowX w
    r.Rect(0,0,w,h,fill)
    Tk86Button.bevel r 0 0 w h fill true
    if focused && not posted then
        r.Rect(0,0,w,1,0x4a6984); r.Rect(0,h-1,w,1,0x4a6984)
        r.Rect(0,1,1,h-2,0x4a6984); r.Rect(w-1,1,1,h-2,0x4a6984)
    arrow r x 1 (w-x-1) (h-2) (if hover && not disabled then hot else normal)
        (if disabled then grayInk else 0) true false
    Tk86Entry.paintThemedText r inset (x+1) s (focused && not posted) disabled readOnly caret selection

let private visibleRows height = max 0 ((height-4)/rowHeight)
let private firstLimit count visible = max 0 (count-visible)
let private scrollX width = max 1 (width-scrollbarWidth-1)

// Ttk's trough reserves one pixel around the two arrows and ten for the thumb.
let private thumb height count visible first =
    let track = max 0 (height-4-2*arrowWidth)
    let minimum = min 10 track
    let range = track-minimum
    let start = range*first/count
    2+arrowWidth+start, range*(first+visible)/count + minimum-start, range

let private paintPopup (r: Raster) (values: string array) selected first =
    let w,h = r.Width,r.Height
    let visible = visibleRows h
    let scrolling = values.Length > visible && w > scrollbarWidth+3
    let right = if scrolling then scrollX w else w-1
    r.Rect(0,0,w,h,0)
    r.Rect(1,1,w-2,h-2,0xffffff)
    r.WithClip(2,2,right-3,h-4,fun () ->
        for i = first to min (values.Length-1) (first+visible-1) do
            let y = 2+(i-first)*rowHeight
            if i = selected then r.Rect(2,y,right-3,rowHeight,0xc3c3c3)
            r.Text(textFont,2,y+textFont.Ascent,values[i],0))
    if scrolling then
        r.Rect(right,1,scrollbarWidth,h-2,0xc3c3c3)
        Tk86Button.bevel r right 1 scrollbarWidth (h-2) 0xc3c3c3 true
        let a = min arrowWidth (max 0 ((h-4)/2))
        arrow r (right+1) 2 arrowWidth a normal 0 false true
        arrow r (right+1) (h-a-2) arrowWidth a normal 0 false false
        let y,len,_ = thumb h values.Length visible first
        r.Rect(right+1,y,arrowWidth,len,normal)
        Tk86Button.bevel r (right+1) y arrowWidth len normal false

type private Popup =
    { RowAt: float -> float -> int
      Choose: int -> unit
      Key: uint32 -> bool -> bool -> bool }

/// A ttk-style entry with a viewport-layered values list. Return or blur commits
/// valid text; Escape restores the model (or just closes an open list). A model
/// change replaces the draft. Disabled controls cannot post or commit.
let combobox (overlays: AnchoredOverlays) columns maxRows mode (values: unit -> string array)
             (value: unit -> string) disabled (changed: string -> unit) =
    let readOnly = match mode with ReadOnly -> true | Editable _ -> false
    let options, model = memo values, memo value
    let draft, hover, posted = signal (model.Peek()), signal false, signal false
    let rowLimit = max 1 maxRows
    let mutable popup: Popup option = None
    let mutable e = Unchecked.defaultof<Element>
    let mutable setCaret = ignore
    let mutable dragFromFace = false
    let mutable editDrag = false
    let dismiss () = if popup.IsSome then overlays.Dismiss e
    let restore selectAll =
        batch (fun () ->
            draft.Value <- model.Peek()
            setCaret selectAll)
    let cancel () = dismiss (); restore false
    let apply selectAll v =
        batch (fun () ->
            if v <> model.Peek() then changed v
            restore selectAll)
    let resolve opts current text =
        if text = current then Some current
        else
            match mode with
            | ReadOnly -> None
            | Editable normalize -> if Array.contains text opts then Some text else normalize text
    let commit () =
        if disabled () then false
        else
            match resolve (options.Peek()) (model.Peek()) (draft.Peek()) with
            | Some v -> dismiss (); apply false v; true
            | None -> false
    let blur () =
        dismiss ()
        editDrag <- false
        if draft.Peek() <> model.Peek() && not (commit ()) then restore false
    let post () =
        let opts = options.Peek()
        if not (disabled ()) && popup.IsNone && opts.Length > 0 then
            let start = opts |> Array.tryFindIndex ((=) (draft.Peek())) |> Option.defaultValue 0
            let current, first = signal start, signal start
            let moveScroll visible delta =
                first.Value <- Math.Clamp(first.Peek()+delta,0,firstLimit opts.Length visible)
            let reveal visible i =
                if visible > 0 then
                    first.Value <- min (firstLimit opts.Length visible) (Math.Clamp(first.Peek(),max 0 (i-visible+1),i))
            let choose i =
                if i >= 0 && i < opts.Length && not (disabled ()) then
                    dismiss ()
                    apply true opts[i]
            let view, pane, dispose =
                createDetachedRoot (fun dispose ->
                    let view =
                        surface (fun () -> 0,4+min rowLimit opts.Length*rowHeight)
                            (fun () -> current.Value, first.Value)
                            (fun r (i,top) -> paintPopup r opts i top)
                    let visible () = visibleRows (int view.Size.H)
                    let highlight i = if i >= 0 then current.Value <- i
                    let rowAt x y =
                        let n = visible ()
                        let w = int view.Size.W
                        let right = if n < opts.Length && w > scrollbarWidth+3 then scrollX w else w-1
                        if x >= 1. && x < float right && y >= 2. && y < float (2+n*rowHeight) then
                            min (opts.Length-1) (first.Peek()+(int y-2)/rowHeight)
                        else -1
                    let shrink c =
                        // Keep only whole listbox rows when a short viewport needs scrolling.
                        let h = int c.MaxH
                        let available = visibleRows h
                        if available > 0 then { c with MaxH = float (4+available*rowHeight) }
                        else c
                    let layout = view.LayoutFn
                    view.LayoutFn <- fun view c ->
                        layout view (shrink c)
                        let n = visible ()
                        reveal n (current.Peek())
                        let slots = view.Children
                        while slots.Count > n do
                            slots[slots.Count-1].Parent <- None
                            slots.RemoveAt(slots.Count-1)
                        while slots.Count < n do
                            let slot = Element()
                            let index = slots.Count
                            slot.Parent <- Some view
                            slot.OnHover <- Some(fun inside -> if inside then highlight (first.Peek()+index))
                            slots.Add slot
                        let w = int view.Size.W
                        let right = if n < opts.Length && w > scrollbarWidth+3 then scrollX w else w-1
                        for i = 0 to n-1 do
                            let slot = slots[i]
                            slot.X <- 1.; slot.Y <- float (2+i*rowHeight)
                            slot.Layout(BoxConstraints.tightWH (float (max 0 (right-1))) (float rowHeight))
                    let mutable scrollDrag = ValueNone
                    let mutable rowPress = false
                    view.OnPointer <- Some(fun kind x y ->
                        let w,h = int view.Size.W,int view.Size.H
                        let n = visible ()
                        match kind with
                        | Down ->
                            rowPress <- false
                            if n < opts.Length && w > scrollbarWidth+3 && x >= float (scrollX w) && x < float (w-1) then
                                let ty,len,range = thumb h opts.Length n (first.Peek())
                                if y < float (2+arrowWidth) then moveScroll n -1
                                elif y >= float (h-2-arrowWidth) then moveScroll n 1
                                elif y < float ty then moveScroll n (-n)
                                elif y >= float (ty+len) then moveScroll n n
                                elif range > 0 then scrollDrag <- ValueSome(struct (y,first.Peek(),range))
                            else
                                let i = rowAt x y
                                rowPress <- i >= 0
                                highlight i
                        | Move ->
                            match scrollDrag with
                            | ValueSome(struct (start,top,range)) ->
                                let v = top + int (Math.Round((y-start)*float opts.Length/float range))
                                first.Value <- Math.Clamp(v,0,firstLimit opts.Length n)
                            | ValueNone when rowPress -> highlight (rowAt x y)
                            | ValueNone -> ()
                        | Up ->
                            scrollDrag <- ValueNone
                            if rowPress then
                                rowPress <- false
                                let i = rowAt x y
                                if i >= 0 then choose i
                                elif x < 0. || y < 0. || x >= view.Size.W || y >= view.Size.H then dismiss ())
                    view.OnScroll <- Some(fun dy -> if dy <> 0. then moveScroll (visible ()) (sign dy))
                    view.OnContextMenu <- Some(fun _ _ -> dismiss ())
                    let key sym ctrl alt =
                        let i = current.Peek()
                        let move next =
                            let next = Math.Clamp(next,0,opts.Length-1)
                            batch (fun () -> current.Value <- next; reveal (visible ()) next)
                        match sym with
                        | 0xff1bu -> dismiss (); true
                        | 0xff09u | 0xfe20u -> choose i; false // continue host Tab traversal
                        | 0xff0du | 0xff8du -> choose i; true
                        | _ when ctrl || alt -> true
                        | 0xff52u | 0xff97u -> move (i-1); true
                        | 0xff54u | 0xff99u -> move (i+1); true
                        | 0xff50u | 0xff95u -> move 0; true
                        | 0xff57u | 0xff9cu -> move (opts.Length-1); true
                        | 0xff55u | 0xff9au -> move (i-max 1 (visible ()-1)); true
                        | 0xff56u | 0xff9bu -> move (i+max 1 (visible ()-1)); true
                        | _ -> true // the list owns input while posted
                    view.OnPreviewKeyDown <- Some(fun _ sym _ ctrl alt -> key sym ctrl alt)
                    view, { RowAt = rowAt; Choose = choose; Key = key }, dispose)
            popup <- Some pane
            posted.Value <- true
            overlays.PostBelow e view (fun () ->
                popup <- None
                dragFromFace <- false
                posted.Value <- false
                dispose ())
    let key sym _ ctrl alt _ _ =
        if disabled () then true
        else
            match popup with
            | Some pane -> pane.Key sym ctrl alt
            | None when ctrl -> false
            | None when sym = 0xff54u || sym = 0xff99u || sym = 0xffc1u -> post (); true
            | None when alt -> false
            | None ->
                match sym with
                | 0xff0du | 0xff8du -> commit () |> ignore; true
                | 0xff1bu -> cancel (); true
                | _ -> false
    let makeView state =
        surface (fun () -> 17+max 1 columns*textWidth "0",linespace+4)
            (fun () -> state (), hover.Value, posted.Value)
            (fun r (text,over,open') -> paintFace r text over open' readOnly)
    let indexAt width = Tk86Entry.indexAtWithInset inset (arrowX width+1)
    let field, move = entryWithSurface makeView indexAt draft disabled (fun () -> readOnly || posted.Peek()) key ignore
    setCaret <- fun selectAll ->
        let n = draft.Peek().Length
        move n
        if selectAll then field.Select 0 n
    e <- field.Control.Element
    let focus () = if not (disabled ()) then field.Control.Focus()
    let id = e.TabFocus.Value |> fst
    e.TabFocus <- Some(id, fun () ->
        if disabled () then false
        else
            focus ()
            if not readOnly then setCaret true
            true)
    let edit = e.OnPointer.Value
    e.OnHover <- Some(fun inside -> hover.Value <- inside)
    e.OnPointer <- Some(fun kind x y ->
        if not (disabled ()) then
            match kind with
            | Down ->
                let right = float (arrowX (int (Math.Round e.Size.W)))
                editDrag <- not readOnly && x >= 2. && x < right-1. && y >= 2. && y < e.Size.H-2.
                if editDrag then edit kind x y
                else
                    focus ()
                    post ()
                    dragFromFace <- popup.IsSome
            | Move | Up when editDrag ->
                if kind = Up then editDrag <- false
                edit kind x y
            | Up when dragFromFace ->
                dragFromFace <- false
                match popup, overlays.PopupPoint e x y with
                | Some pane, ValueSome(struct (px,py)) ->
                    let i = pane.RowAt px py
                    if i >= 0 then pane.Choose i
                    elif x < 0. || y < 0. || x >= e.Size.W || y >= e.Size.H then dismiss ()
                | _ -> ()
            | _ -> ())
    e.OnScroll <- Some(fun dy ->
        if dy <> 0. && not (disabled ()) then
            let opts = options.Peek()
            let i = (opts |> Array.tryFindIndex ((=) (draft.Peek())) |> Option.defaultValue -1) + sign dy
            if i >= 0 && i < opts.Length then apply true opts[i])
    effect (fun () ->
        let current = model.Value
        // An external update also clears any stale insertion/selection positions.
        if current <> draft.Peek() then cancel ()) |> ignore
    effect (fun () ->
        options.Value |> ignore
        dismiss ()) |> ignore
    effect (fun () ->
        if disabled () then
            cancel ()
            if Focus.currentId.Peek() = id then Focus.blur ()) |> ignore
    // Some Wisp controls replace the raw binding with a text binding directly.
    effect (fun () -> if not (Focus.isFocused id) then untrack blur) |> ignore
    onCleanup dismiss
    { Control = { Element = e; Focus = focus }
      Draft = draft
      Valid = fun () -> resolve (options.Value) (model.Value) (draft.Value) |> Option.isSome
      Commit = commit
      Cancel = cancel }
