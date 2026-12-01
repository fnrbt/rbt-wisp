module Wisp.Tk86Tree

open System
open System.Collections.Generic
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Raster
open Wisp.Tk86Controls
open Wisp.Tk86Workspace

/// First cell is the tree label. Keys must be unique across the whole forest,
/// independent of sibling order or the current expansion/filter projection.
type TreeRow = { Key:string; Cells:string array; Children:TreeRow array }
type TreeColumn =
    { Heading:string; Width:Signal<int>; MinWidth:int; Stretch:bool; OnHeading:unit -> unit }
type TreeState =
    { Selected:Signal<string option>; Expanded:Signal<Set<string>>
      Horizontal:ScrollModel; Vertical:ScrollModel }

let column heading width =
    { Heading = heading; Width = signal width; MinWidth = 20; Stretch = true; OnHeading = ignore }
let treeState () =
    { Selected = signal None; Expanded = signal Set.empty
      Horizontal = scrollModel(); Vertical = scrollModel() }

let private rowHeight = 20
let private headingHeight () = headingFont.Linespace + 2
let private bodyTop () = 1 + headingHeight()

// Only traverse expanded branches. Painting, hit testing and keyboard navigation
// share the same projection; filtering/reordering never reuses a numeric selection.
let private project roots (expanded:Set<string>) =
    let visible = ResizeArray<struct (TreeRow * int * int)>()
    let byKey = Dictionary<string,int>(StringComparer.Ordinal)
    let rec walk parent depth rows =
        for row in rows do
            let i = visible.Count
            byKey.Add(row.Key, i)
            visible.Add(struct (row, depth, parent))
            if expanded.Contains row.Key then walk i (depth+1) row.Children
    walk -1 0 roots
    visible, byKey

let private arrangeWidths (columns:TreeColumn array) viewport slackSign =
    let sizes = columns |> Array.map (fun c -> max c.MinWidth c.Width.Value)
    let total = Array.sum sizes
    let mutable delta = viewport-total
    // A manual drag may leave unused space, or a horizontally scrollable
    // overhang. Don't immediately stretch the column back under the pointer.
    if Math.Sign(delta) <> slackSign && delta <> 0 then
        let count = columns |> Array.sumBy (fun c -> if c.Stretch then 1 else 0)
        if count > 0 then
            let rem = (delta%count+count)%count
            let share = (delta-rem)/count
            let mutable n = total
            let adjust i requested =
                let d = max (columns[i].MinWidth-sizes[i]) requested
                sizes[i] <- sizes[i]+d
                delta <- delta-d
            for i = 0 to columns.Length-1 do
                if columns[i].Stretch then
                    n <- n+1
                    adjust i (share+(if n%count < rem then 1 else 0))
            for i = columns.Length-1 downto 0 do
                if delta <> 0 && columns[i].Stretch then adjust i delta
    sizes

let private text (r:Raster) (font:Font) label x y w h center fg =
    if w > 0 && label <> "" then
        let tw = font.Width(label)
        let tx = if center then x + max 0 ((w-tw)/2) else x
        let ty = y + max 0 ((h-font.Linespace)/2) + font.Ascent
        if tw > w || font.Linespace > h then
            r.WithClip(x,y,w,h,fun () -> r.Text(font,tx,ty,label,fg))
        else r.Text(font,tx,ty,label,fg)

// Default theme's X11 disclosure is an outlined, not filled, triangle.
let private indicator (r:Raster) x y expanded fg =
    if expanded then
        r.Rect(x+2,y+7,11,1,fg)
        for i = 1 to 5 do
            r.Rect(x+2+i,y+7+i,1,1,fg)
            if i < 5 then r.Rect(x+12-i,y+7+i,1,1,fg)
    else
        r.Rect(x+5,y+4,1,11,fg)
        for i = 1 to 5 do
            r.Rect(x+5+i,y+4+i,1,1,fg)
            if i < 5 then r.Rect(x+5+i,y+14-i,1,1,fg)

let private paint (columns:TreeColumn array) (r:Raster) (sizes:int array)
                  (visible:ResizeArray<struct(TreeRow * int * int)>) selected (expanded:Set<string>)
                  first xOffset active focused disabled =
    let w,h = r.Width,r.Height
    let hh,top = headingHeight(),bodyTop()
    r.Rect(0,0,w,h,0xffffff)
    if focused then
        r.Rect(0,0,w,1,0x4a6984); r.Rect(0,h-1,w,1,0x4a6984)
        r.Rect(0,1,1,h-2,0x4a6984); r.Rect(w-1,1,1,h-2,0x4a6984)
    else Wisp.Tk86Button.bevel r 0 0 w h 0xffffff true
    r.WithClip(1,1,w-2,h-2,fun () ->
        let mutable x = 1-xOffset
        for i = 0 to columns.Length-1 do
            let cw = sizes[i]
            if x < w-1 && x+cw > 1 then
                let bg = if i = active && not disabled then 0xececec else 0xd9d9d9
                r.Rect(x,1,cw,hh,bg)
                Wisp.Tk86Button.bevel r x 1 cw hh bg false
                text r headingFont columns[i].Heading (x+1) 2 (cw-2) (hh-2) true 0
            x <- x+cw
        let extent = x+xOffset-1
        let last = min (visible.Count-1) (first+(h-top-2)/rowHeight)
        for i = first to last do
            let struct (row,depth,_) = visible[i]
            let y = top+(i-first)*rowHeight
            let chosen = match selected with Some k -> row.Key = k | None -> false
            let fg = if disabled then 0xa3a3a3 elif chosen then 0xffffff else 0
            if disabled || chosen then r.Rect(1,y,extent,rowHeight,if disabled then 0xd9d9d9 else 0x4a6984)
            x <- 1-xOffset
            for j = 0 to columns.Length-1 do
                let cw = sizes[j]
                if x < w-1 && x+cw > 1 then
                    let mutable left = x+4
                    let mutable right = x+cw-4
                    if j = 0 then
                        let ix = x+depth*20
                        if row.Children.Length > 0 && ix+17 <= x+cw then indicator r ix y (expanded.Contains row.Key) fg
                        left <- ix+17
                        right <- x+cw
                    if j < row.Cells.Length then text r defaultFont row.Cells[j] left y (right-left) rowHeight false fg
                x <- x+cw)

type private Press = Idle | Heading of int | Resize of int * int * int array

/// A single-selection, multi-column hierarchical browse control. Requested height
/// is in rows; bind external scrollbars to state.Horizontal / state.Vertical.
let treeviewWithHeight height (columns:TreeColumn array) (rows:unit -> TreeRow array) state disabled onActivate =
    if columns.Length = 0 then invalidArg (nameof columns) "A tree column is required."
    if height < 0 then invalidArg (nameof height) "Row count must be nonnegative."
    if columns |> Array.exists (fun c -> c.MinWidth < 1) then invalidArg (nameof columns) "Minimum width must be positive."
    let id = Focus.newId()
    let forest = memo rows
    let view = memo (fun () -> project forest.Value state.Expanded.Value)
    let viewport = signal 0
    let slackSign = signal 0
    let widths = memo (fun () -> arrangeWidths columns viewport.Value slackSign.Value)
    let active = signal -1
    let mutable press = Idle
    let mutable lastClick : (string * float * float * int64) option = None
    let horizontal,vertical = state.Horizontal,state.Vertical
    let naturalWidth () = columns |> Array.sumBy (fun c -> max c.MinWidth c.Width.Value)
    let firstRow () = int vertical.Offset.Value / rowHeight
    let e =
        surface (fun () -> 2+naturalWidth(), bodyTop()+1+height*rowHeight)
            (fun () -> widths.Value, fst view.Value, state.Selected.Value, state.Expanded.Value,
                       firstRow(), int horizontal.Offset.Value, active.Value, Focus.isFocused id, disabled())
            (fun r (sizes,visible,sel,expanded,first,ox,active,focus,off) ->
                paint columns r sizes visible sel expanded first ox active focus off)
    // Wisp dispatches free motion as hover transitions, and captured motion as
    // local coordinates. Heading regions are children for hover hit testing only.
    let hoverRegions = Array.init columns.Length (fun i ->
        let child = Element()
        child.Parent <- Some e
        child.OnHover <- Some(fun inside ->
            if not (disabled()) then
                if inside then active.Value <- i elif active.Peek() = i then active.Value <- -1)
        e.Children.Add child
        child)
    effect (fun () ->
        let sizes = widths.Value
        let vp = viewport.Value
        let mutable x = 1-int horizontal.Offset.Value
        for i = 0 to sizes.Length-1 do
            let left = max 1 (x + (if i = 0 then 0 else 4))
            let right = min (vp+1) (x+sizes[i]-4)
            let child = hoverRegions[i]
            child.X <- float left; child.Y <- 1.
            child.Size <- { W=float (max 0 (right-left)); H=float (headingHeight()) }
            x <- x+sizes[i]
        horizontal.Extent.Value <- float (Array.sum sizes)
        scrollTo horizontal (horizontal.Offset.Peek())) |> ignore
    effect (fun () ->
        vertical.Extent.Value <- float ((fst view.Value).Count*rowHeight)
        scrollTo vertical (vertical.Offset.Peek())) |> ignore
    let layout = e.LayoutFn
    e.LayoutFn <- fun e c ->
        layout e c
        batch (fun () ->
            viewport.Value <- max 0 (int e.Size.W-2)
            horizontal.Viewport.Value <- float (viewport.Peek())
            // Tk's yview is measured in complete rows, including its last page.
            vertical.Viewport.Value <- float (max 1 ((int e.Size.H-bodyTop()-1)/rowHeight)*rowHeight)
            scrollTo vertical (vertical.Offset.Peek()))
    let toggle row =
        if row.Children.Length > 0 then
            state.Expanded.Update(fun keys -> if keys.Contains row.Key then keys.Remove row.Key else keys.Add row.Key)
    let choose i =
        let visible,_ = view.Peek()
        if visible.Count > 0 && i >= 0 then
            let i = min i (visible.Count-1)
            let struct (row,_,_) = visible[i]
            state.Selected.Value <- Some row.Key
            let y = float (i*rowHeight)
            if y < vertical.Offset.Peek() then scrollTo vertical y
            elif y+float rowHeight > vertical.Offset.Peek()+vertical.Viewport.Peek() then
                scrollTo vertical (y+float rowHeight-vertical.Viewport.Peek())
    let sink =
        { new IRawInputSink with
            member _.KeyDown(_,sym,_,ctrl,alt) =
                if disabled() || alt then false else
                let visible,lookup = view.Peek()
                let i =
                    match state.Selected.Peek() with
                    | Some key -> match lookup.TryGetValue key with true,v -> v | _ -> -1
                    | _ -> -1
                let page = max 1 (int vertical.Viewport.Value / rowHeight)
                match sym with
                | 0xff52u -> choose (max 0 (i-1)); true
                | 0xff54u -> choose (i+1); true
                | 0xff50u -> choose 0; true
                | 0xff57u -> choose (visible.Count-1); true
                | 0xff55u -> choose (max 0 (i-page)); true
                | 0xff56u -> choose (max 0 (i+page)); true
                | 0xff51u | 0xff53u when ctrl ->
                    scrollTo horizontal (horizontal.Offset.Peek() + (if sym = 0xff51u then -20. else 20.)); true
                | 0xff51u | 0xff53u | 0x20u | 0xff0du when i >= 0 ->
                    let struct (row,_,parent) = visible[i]
                    let open' = state.Expanded.Peek().Contains row.Key
                    match sym with
                    | 0xff51u -> if open' && row.Children.Length > 0 then toggle row else choose parent
                    | 0xff53u -> if row.Children.Length > 0 then if open' then choose (i+1) else toggle row
                    | 0xff0du -> toggle row; onActivate row.Key
                    | _ -> toggle row
                    true
                | _ -> false
            member _.KeyUp(_,_,_,_,_) = ()
            member _.TextInput _ = ()
            member _.Blur() = lastClick <- None }
    let focus () = if not (disabled()) then Focus.focusRaw id sink
    e.TabFocus <- Some(id,fun () -> if disabled() then false else focus(); true)
    onCleanup (fun () -> if Focus.currentId.Peek() = id then Focus.blur())
    let hitColumn x =
        let sizes = widths.Peek()
        let mutable i,left = 0,1-int (horizontal.Offset.Peek())
        while i < sizes.Length && x > left+sizes[i]+3 do
            left <- left+sizes[i]; i <- i+1
        i,left
    let resize i left (original:int array) x =
        let free = viewport.Peek()-Array.sum original
        let change = max columns[i].MinWidth (x-left) - original[i]
        let mutable slack = free-change
        let mutable remaining =
            if free >= 0 && slack < 0 || free <= 0 && slack > 0 then -slack else 0
        batch (fun () ->
            for j = 0 to columns.Length-1 do
                let d =
                    if j = i then change
                    elif j > i && columns[j].Stretch then
                        let absorb = min remaining (original[j]-columns[j].MinWidth)
                        remaining <- remaining-absorb
                        slack <- slack+absorb
                        -absorb
                    else 0
                columns[j].Width.Value <- original[j]+d
            slackSign.Value <- Math.Sign(slack))
    e.OnPointer <- Some(fun kind px py ->
        let x,y = int (floor px),int (floor py)
        let sizes = widths.Peek()
        let i,left = hitColumn x
        let inHeading = x >= 1 && px < e.Size.W-1. && y >= 1 && y < bodyTop() && i < columns.Length
        let separator = inHeading && abs (x-left-sizes[i]) <= 4
        let hovered = if inHeading && not separator then i else -1
        if disabled() then press <- Idle; lastClick <- None; active.Value <- -1
        else
            match kind with
            | Down ->
                focus()
                press <- Idle
                active.Value <- hovered
                if inHeading then
                    lastClick <- None
                    press <- if separator then Resize(i,left,sizes) else Heading i
                elif y >= bodyTop() && py < e.Size.H-1. && px >= 1. && px < e.Size.W-1. && i < columns.Length then
                    let visible,_ = view.Peek()
                    let rowIndex = firstRow()+(y-bodyTop())/rowHeight
                    if rowIndex < visible.Count then
                        let struct (row,depth,_) = visible[rowIndex]
                        let ix = 1-int (horizontal.Offset.Peek())+depth*20
                        let ry = (y-bodyTop())%rowHeight
                        let disclosure = i = 0 && x >= ix && x < ix+17 && ry >= 2 && ry < 17 && row.Children.Length > 0
                        let now = Environment.TickCount64
                        choose rowIndex
                        match lastClick with
                        | Some(k,lx,ly,t) when k = row.Key && abs(px-lx)<=5. && abs(py-ly)<=5. && now-t<=500L ->
                            lastClick <- None
                            if not disclosure then toggle row; onActivate row.Key
                        | _ ->
                            if disclosure then toggle row
                            lastClick <- if disclosure then None else Some(row.Key,px,py,now)
            | Move ->
                match press with
                | Resize(col,start,initial) -> resize col start initial x
                | _ -> active.Value <- hovered
            | Up ->
                let held = press
                press <- Idle
                active.Value <- hovered
                match held with Heading j when j = hovered -> columns[j].OnHeading() | _ -> ())
    e.OnScroll <- Some(fun dy ->
        if not (disabled()) then scrollTo vertical (vertical.Offset.Peek()+dy))
    { Element=e; Focus=focus }

let treeview columns rows state disabled onActivate = treeviewWithHeight 10 columns rows state disabled onActivate
