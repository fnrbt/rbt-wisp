module Wisp.Tk86Workspace

open System
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Tk86Raster

/// Scroll position and dimensions in pixels. Share one model between a viewport and its scrollbar.
type ScrollModel =
    { Offset: Signal<float>; Extent: Signal<float>; Viewport: Signal<float> }

let scrollModel () = { Offset = signal 0.; Extent = signal 0.; Viewport = signal 0. }
let private maximum m = max 0. (m.Extent.Peek() - m.Viewport.Peek())
let scrollTo m value = m.Offset.Value <- max 0. (min (maximum m) value)
let private clip x y w h =
    [ MoveTo(vec2 x y); LineTo(vec2 (x+w) y); LineTo(vec2 (x+w) (y+h)); LineTo(vec2 x (y+h)); Close ]
let private add (parent:Element) (child:Element) = child.Parent <- Some parent; parent.Children.Add child
let private size c w h = BoxConstraints.constrain c { W = w; H = h }

// Classic Unix Tk arrows are raised 3-D polygons, not black glyphs. These
// spans are the X11 fill and bevel at the default 11-pixel interior width.
let private arrowTiles =
    [| [| "BBBBBABBBBB"; "BBBBCABBBBB"; "BBBBCDABBBB"; "BBBCCDDBBBB"; "BBBCDDDABBB"; "BBCCDDDDBBB"; "BBCDDDDDABB"; "BCCDDDDDDBB"; "BCDDDDDDDAB"; "CCDDDDDDDDB"; "CAAAAAAAAAA" |]
       [| "CCCCCCCCCCC"; "BDDDDDDDDAA"; "BCDDDDDDDAB"; "BBDDDDDDAAB"; "BBCDDDDDABB"; "BBBDDDDAABB"; "BBBCDDDABBB"; "BBBBDDAABBB"; "BBBBCDABBBB"; "BBBBBAABBBB"; "BBBBBABBBBB" |]
       [| "BBBBBABBBBB"; "BBBBBABBBBB"; "BBBBCDABBBB"; "BBBBCDABBBB"; "BBBCDDDABBB"; "BBBCDDDABBB"; "BBCDDDDDABB"; "BBCDDDDDABB"; "BCDDDDDDDAB"; "BCDDDDDDDAB"; "CAAAAAAAAAA" |]
       [| "CCCCCCCCCCC"; "CCDDDDDDDAA"; "BCDDDDDDDAB"; "BCCDDDDDAAB"; "BBCDDDDDABB"; "BBCCDDDAABB"; "BBBCDDDABBB"; "BBBCCDAABBB"; "BBBBCDABBBB"; "BBBBCAABBBB"; "BBBBBABBBBB" |] |]

/// Classic scrollbar, including arrow, trough paging and captured thumb dragging.
let scrollbar vertical (m:ScrollModel) =
    let mutable drag = None
    let geometry length breadth extent viewport offset =
        let arrow = max 0 (breadth - 1)
        let track = max 0 (length - 2*(arrow+1))
        let fraction value = if extent <= 0. then 0. else max 0. (min 1. (value/extent))
        let first = max 0 (min (track-5) (int (float track * fraction offset)))
        let last = min track (max (first+5) (int (float track * fraction (offset+viewport))))
        arrow, track, max 0 (last-first), first
    let e =
        Wisp.Tk86Controls.surface (fun () -> if vertical then 13, 28 else 28, 13)
            (fun () -> m.Extent.Value, m.Viewport.Value, m.Offset.Value)
            (fun r (extent, viewport, offset) ->
                let w,h = r.Width,r.Height
                let length,breadth = if vertical then h,w else w,h
                let a,track,thumb,pos = geometry length breadth extent viewport offset
                let rect x y w h color = if vertical then r.Rect(x,y,w,h,color) else r.Rect(y,x,h,w,color)
                r.Rect(0,0,w,h,0xb3b3b3)
                Wisp.Tk86Button.bevel r 0 0 w h 0xd9d9d9 true
                let interior = max 0 (breadth-2)
                let arrowSize = min interior (max 0 ((length-2)/2))
                for side in 0..1 do
                    let tile = arrowTiles[(if vertical then 0 else 2)+side]
                    for along in 0..arrowSize-1 do
                        let y = if side = 0 then 1+along else length-1-arrowSize+along
                        let row = tile[along*11/max 1 arrowSize]
                        let mutable across = 0
                        while across < interior do
                            let ch = row[across*11/max 1 interior]
                            let mutable stop = across+1
                            while stop < interior && row[stop*11/max 1 interior] = ch do stop <- stop+1
                            let color = match ch with 'A' -> 0x828282 | 'B' -> 0xb3b3b3 | 'C' -> 0xffffff | _ -> 0xd9d9d9
                            rect (across+1) y (stop-across) 1 color
                            across <- stop
                if track > 0 && thumb > 0 then
                    let start = 1+a+pos
                    rect 1 start interior thumb 0xd9d9d9
                    if vertical then Wisp.Tk86Button.bevel r 1 start interior thumb 0xd9d9d9 false
                    else Wisp.Tk86Button.bevel r start 1 thumb interior 0xd9d9d9 false)
    let coord x y = if vertical then y else x
    e.OnPointer <- Some(fun kind x y ->
        let p = coord x y
        let length,breadth = if vertical then int e.Size.H,int e.Size.W else int e.Size.W,int e.Size.H
        let a,track,thumb,pos = geometry length breadth (m.Extent.Peek()) (m.Viewport.Peek()) (m.Offset.Peek())
        match kind with
        | Down ->
            if p < float a then scrollTo m (m.Offset.Peek() - 20.)
            elif p >= float (length-a) then scrollTo m (m.Offset.Peek() + 20.)
            elif p < float (1+a+pos) then scrollTo m (m.Offset.Peek() - m.Viewport.Peek() * 0.9)
            elif p >= float (1+a+pos+thumb) then scrollTo m (m.Offset.Peek() + m.Viewport.Peek() * 0.9)
            else drag <- Some(p, m.Offset.Peek())
        | Move ->
            match drag with
            | Some(start, initial) when track > thumb -> scrollTo m (initial + (p-start) * maximum m / float (track-thumb))
            | _ -> ()
        | Up -> drag <- None)
    e.OnScroll <- Some(fun dy -> scrollTo m (m.Offset.Peek() + dy))
    e

let private rowsControl rowHeight measure (count:unit -> int) (selected:Signal<int>) (model:ScrollModel)
                        (disabled:unit -> bool)
                        (paintRow:Raster -> int -> int -> int -> bool -> bool -> bool -> unit)
                        (activate:int -> float -> unit) =
    let id = Focus.newId()
    let active = signal (max 0 (count()-1))
    let e =
        Wisp.Tk86Controls.surface measure
            (fun () -> count(), selected.Value, model.Offset.Value, Focus.isFocused id, disabled(), active.Value)
            (fun r (n, selection, offset, focused, disabled, active) ->
                r.Rect(0,0,r.Width,r.Height,0xffffff)
                let first = max 0 (int offset / rowHeight)
                let last = min (n-1) (int (offset + float r.Height) / rowHeight)
                for i in first .. last do
                    let y = 2 + i*rowHeight - int offset
                    if i = selection && not disabled then r.Rect(2,y,r.Width-4,rowHeight,0xc3c3c3)
                    paintRow r i y (r.Width-4) (i = selection) (focused && i = active) disabled
                Wisp.Tk86Button.bevel r 1 1 (r.Width-2) (r.Height-2) 0xffffff true
                Wisp.Tk86Button.focusRing r focused)
    let oldLayout = e.LayoutFn
    e.LayoutFn <- fun e c ->
        oldLayout e c
        model.Viewport.Value <- max 0. (e.Size.H - 4.)
        model.Extent.Value <- float (count() * rowHeight)
        scrollTo model (model.Offset.Peek())
    effect (fun () ->
        model.Extent.Value <- float (count() * rowHeight)
        scrollTo model (model.Offset.Peek())) |> ignore
    let move index =
        let n = count()
        if n > 0 then
            let i = max 0 (min (n-1) index)
            active.Value <- i
            selected.Value <- i
            let top, bottom = float (i*rowHeight), float ((i+1)*rowHeight)
            if top < model.Offset.Peek() then scrollTo model top
            elif bottom > model.Offset.Peek()+model.Viewport.Peek() then scrollTo model (bottom-model.Viewport.Peek())
            activate i -1.
    let sink =
        { new IRawInputSink with
            member _.KeyDown(_, sym, _, _, _) =
                if disabled() then false else
                let current = active.Peek()
                let page = max 1 (int (model.Viewport.Peek()) / rowHeight)
                match sym with
                | 0xff52u -> move (current-1); true
                | 0xff54u -> move (current+1); true
                | 0xff50u -> move 0; true
                | 0xff57u -> move (count()-1); true
                | 0xff55u -> move (current-page); true
                | 0xff56u -> move (current+page); true
                | _ -> false
            member _.KeyUp(_,_,_,_,_) = ()
            member _.TextInput _ = ()
            member _.Blur() = () }
    let focus () =
        if disabled() then false
        else
            Focus.focusRaw id sink
            true
    e.TabFocus <- Some(id, focus)
    onCleanup (fun () -> if Focus.currentId.Peek() = id then Focus.blur())
    e.OnPointer <- Some(fun kind x y ->
        if kind = Down && not (disabled()) then
            focus() |> ignore
            let index = int (y - 2. + model.Offset.Peek()) / rowHeight
            if y >= 2. && index >= 0 && index < count() then
                active.Value <- index
                selected.Value <- index
                activate index x)
    e.OnScroll <- Some(fun dy -> if not (disabled()) then scrollTo model (model.Offset.Peek() + dy))
    e

/// Fixed-height rows, painted only for the visible range. The callback receives a row's
/// local top and width; it can draw thumbnails, hierarchy indicators, or plain text.
let rowList rowHeight (count:unit -> int) (selected:Signal<int>) (model:ScrollModel)
            (paintRow:Raster -> int -> int -> int -> bool -> unit) (activate:int -> float -> unit) =
    rowsControl rowHeight (fun () -> 200,240) count selected model (fun () -> false)
        (fun r i y w selected _ _ -> paintRow r i y w selected) activate

/// Standard single-selection Tk-style listbox, including disabled rendering.
let listboxWithState (items:unit -> string array) selected model disabled =
    rowsControl (linespace+1) (fun () -> 20 * textWidth "0" + 4, 10 * (linespace+1) + 4)
        (fun () -> (items()).Length) selected model disabled
        (fun r i y _ _ active disabled ->
            let text = (items())[i]
            let color = if disabled then 0xa3a3a3 else 0
            r.Text(2,y+ascent,text,color)
            if active then
                for x in 3 .. r.Width-4 do
                    if x % 2 = 1 then r.Rect(x,y,1,1,color)
                    if x % 2 = 0 then r.Rect(x,y+linespace,1,1,color)
                for dy in 1 .. linespace-1 do
                    if dy % 2 = 0 then r.Rect(2,y+dy,1,1,color)
                    else r.Rect(r.Width-3,y+dy,1,1,color))
        (fun _ _ -> ())

let listbox items selected model = listboxWithState items selected model (fun () -> false)

/// A flat visible outline row. The caller owns expansion state and supplies visible rows.
type OutlineRow = { Label:string; Depth:int; HasChildren:bool; Expanded:bool }
let outline (rows:unit -> OutlineRow array) selected model (toggle:int -> unit) =
    rowList (linespace+4) (fun () -> (rows()).Length) selected model
        (fun r i y _ _ ->
            let row = (rows())[i]
            let x = 5 + row.Depth * 16
            if row.HasChildren then
                r.Rect(x,y+5,9,9,0xffffff)
                r.Rect(x,y+5,9,1,0x555555); r.Rect(x,y+13,9,1,0x555555)
                r.Rect(x,y+5,1,9,0x555555); r.Rect(x+8,y+5,1,9,0x555555)
                r.Rect(x+2,y+9,5,1,0x000000)
                if not row.Expanded then r.Rect(x+4,y+7,1,5,0x000000)
            r.Text(x+14,y+2+ascent,row.Label,0))
        (fun i x -> let row = (rows())[i] in if row.HasChildren && x >= float (5+row.Depth*16) && x < float (16+row.Depth*16) then toggle i)

/// A resizable left/right pane. The position is a pixel offset from the left edge.
let splitPane (position:Signal<float>) (left:Element) (right:Element) =
    let e = Element()
    let handle = Wisp.Tk86Controls.surface (fun () -> 6,100) (fun () -> ()) (fun r () ->
        r.Rect(0,0,r.Width,r.Height,0xd9d9d9)
        Wisp.Tk86Button.bevel r 0 0 r.Width r.Height 0xd9d9d9 false)
    effect (fun () -> position.Value |> ignore; markNeedsLayout e) |> ignore
    add e left; add e handle; add e right
    let mutable drag = None
    handle.OnPointer <- Some(fun kind x _ ->
        match kind with
        | Down -> drag <- Some(x, position.Peek())
        | Move -> match drag with Some(start,_) -> position.Value <- max 0. (min (max 0. (e.Size.W-6.)) (position.Peek()+x-start)); markNeedsLayout e | None -> ()
        | Up -> drag <- None)
    e.LayoutFn <- fun e c ->
        e.Size <- size c (if Double.IsInfinity c.MaxW then 940. else c.MaxW) (if Double.IsInfinity c.MaxH then 480. else c.MaxH)
        let w,h = e.Size.W,e.Size.H
        let p = max 0. (min (max 0. (w-6.)) (position.Peek()))
        left.Layout(BoxConstraints.tightWH p h); left.X <- 0.; left.Y <- 0.
        handle.Layout(BoxConstraints.tightWH (min 6. w) h); handle.X <- p; handle.Y <- 0.
        right.Layout(BoxConstraints.tightWH (max 0. (w-p-6.)) h); right.X <- p+min 6. w; right.Y <- 0.
    e.PaintFn <- fun _ x y -> [ yield! left.Paint(x,y); yield! handle.Paint(x,y); yield! right.Paint(x,y) ]
    e

/// Viewport for arbitrary document commands. Draw receives absolute document origin and
/// dimensions; pan by dragging the content or use the shared scroll models.
let documentCanvas width height (horizontal:ScrollModel) (vertical:ScrollModel)
                   (draw:float -> float -> float -> float -> Cmd list) =
    let e = Element()
    let mutable drag = None
    e.LayoutFn <- fun e c ->
        e.Size <- size c (if Double.IsInfinity c.MaxW then 600. else c.MaxW) (if Double.IsInfinity c.MaxH then 480. else c.MaxH)
        horizontal.Extent.Value <- width; horizontal.Viewport.Value <- e.Size.W
        vertical.Extent.Value <- height; vertical.Viewport.Value <- e.Size.H
        scrollTo horizontal (horizontal.Offset.Peek()); scrollTo vertical (vertical.Offset.Peek())
    e.PaintFn <- fun e x y ->
        let ox,oy = horizontal.Offset.Peek(),vertical.Offset.Peek()
        [ Cmd.Clip(clip x y e.Size.W e.Size.H, NonZero, draw (x-ox) (y-oy) width height) ]
    effect (fun () -> horizontal.Offset.Value |> ignore; vertical.Offset.Value |> ignore; requestPaint e) |> ignore
    e.OnPointer <- Some(fun kind x y ->
        match kind with
        | Down -> drag <- Some(x,y,horizontal.Offset.Peek(),vertical.Offset.Peek())
        | Move -> match drag with Some(sx,sy,ox,oy) -> scrollTo horizontal (ox+sx-x); scrollTo vertical (oy+sy-y) | None -> ()
        | Up -> drag <- None)
    e.OnScroll <- Some(fun dy -> scrollTo vertical (vertical.Offset.Peek()+dy))
    e

/// Arrange content with classic horizontal and vertical scrollbars.
let scrolled (horizontal:ScrollModel option) (vertical:ScrollModel option) (content:Element) =
    let e = Element()
    let h = horizontal |> Option.map (scrollbar false)
    let v = vertical |> Option.map (scrollbar true)
    add e content; h |> Option.iter (add e); v |> Option.iter (add e)
    e.LayoutFn <- fun e c ->
        e.Size <- size c (if Double.IsInfinity c.MaxW then 600. else c.MaxW) (if Double.IsInfinity c.MaxH then 480. else c.MaxH)
        let w = max 0. (e.Size.W - (if v.IsSome then 13. else 0.))
        let ht = max 0. (e.Size.H - (if h.IsSome then 13. else 0.))
        content.Layout(BoxConstraints.tightWH w ht); content.X <- 0.; content.Y <- 0.
        h |> Option.iter (fun bar -> bar.Layout(BoxConstraints.tightWH w (e.Size.H-ht)); bar.X <- 0.; bar.Y <- ht)
        v |> Option.iter (fun bar -> bar.Layout(BoxConstraints.tightWH (e.Size.W-w) ht); bar.X <- w; bar.Y <- 0.)
    e.PaintFn <- fun e x y ->
        [ yield FillRect(rect x y e.Size.W e.Size.H, Color.rgb 0xd9uy 0xd9uy 0xd9uy)
          yield! content.Paint(x,y)
          match h with Some bar -> yield! bar.Paint(x,y) | None -> ()
          match v with Some bar -> yield! bar.Paint(x,y) | None -> () ]
    e
