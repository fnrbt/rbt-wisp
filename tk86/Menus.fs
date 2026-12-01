// Menu geometry and indicators follow Tk 8.6.17 (tkUnixMenu.c and tkUnixButton.c).
// Copyright (c) 1990-1994 The Regents of the University of California.
// Copyright (c) 1994-1998 Sun Microsystems, Inc. See LICENSE-Tk.
module Wisp.Tk86Menus

open System
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Raster

/// KeySym is an X11 keysym (ASCII letters are matched case-insensitively).
type Shortcut = { Text: string; KeySym: uint32; Shift: bool; Ctrl: bool; Alt: bool }

type ItemLabel =
    { Text: string
      Underline: int option
      Enabled: unit -> bool
      Shortcut: Shortcut option }

type MenuItem =
    | Command of ItemLabel * (unit -> unit)
    | Check of ItemLabel * Signal<bool> * (bool -> unit)
    | Cascade of ItemLabel * MenuItem list
    | Separator

type Menu = { Title: ItemLabel; Items: MenuItem list }

let label text = { Text = text; Underline = None; Enabled = (fun () -> true); Shortcut = None }
let menu title items = { Title = title; Items = items }

/// Both anchors use elements inside the shell. `At` coordinates are local to that element.
type Anchor =
    | Below of Element
    | At of Element * x: float * y: float

/// The shell focuses the first enabled control and confines Tab to the supplied order.
/// Escape (or a click outside a popover) closes the panel, then calls OnDismiss.
/// Return calls OnAccept if supplied; call Dismiss there once input has been accepted.
type Panel =
    { Content: Element
      FocusOrder: Tk86Controls.Control list
      OnAccept: (unit -> unit) option
      OnDismiss: unit -> unit }

type Shell =
    { PostMenu: Anchor -> MenuItem list -> unit
      ShowPopover: Anchor -> (unit -> Panel) -> unit
      ShowDialog: (unit -> Panel) -> unit
      Dismiss: unit -> unit
      /// For custom hosts; Wisp.Host already dispatches (keycode, keysym, Shift, Ctrl, Alt).
      HandleKey: int -> uint32 -> bool -> bool -> bool -> bool }

let private bg = 0xd9d9d9
let private activeBg = 0xececec
let private disabledFg = 0xa3a3a3
let private gray n = Color.rgb (byte n) (byte n) (byte n)
let private inside (e: Element) x y = x >= 0. && y >= 0. && x < e.Size.W && y < e.Size.H

let private add (parent: Element) (child: Element) =
    child.Parent <- Some parent
    parent.Children.Add child

let private detach (parent: Element) (child: Element) =
    parent.Children.Remove child |> ignore
    child.Parent <- None

let private within (root: Element) (child: Element) =
    let rec loop (e: Element) x y =
        if obj.ReferenceEquals(e, root) then Some(struct (x,y))
        else
            match e.Parent with
            | Some p -> loop p (x + e.X) (y + e.Y)
            | None -> None
    loop child 0. 0.

let private surround sunken =
    Tk86Surfaces.frame (if sunken then Tk86Surfaces.Sunken else Tk86Surfaces.Raised)

let private tkText text =
    Tk86Controls.surface (fun () -> textWidth (text ()), linespace)
        text (fun r s ->
            r.Rect(0, 0, r.Width, r.Height, bg)
            r.Text(0, (r.Height-linespace)/2 + ascent, s, 0))

/// A classic raised frame for buttons, entries and arbitrary tool controls.
let toolbar tools =
    surround false (padXY 4. 3. (rowA MStart CCenter 4. tools))

let toolbarSeparator () =
    canvas 2. (float (linespace + 8)) (fun x y w h ->
        if w < 2. then [] else
        [ FillRect(rect x y 1. h, gray 130); FillRect(rect (x+1.) y 1. h, gray 255) ])

/// None expands into the remaining space. Widths are the full width of fixed fields in pixels.
type StatusField = { Text: unit -> string; Width: float option }

/// Classic sunken readouts which follow their reactive strings without rebuilding the bar.
let statusBar (fields: StatusField list) =
    let cells =
        fields |> List.map (fun field ->
            let cell = surround true (padXY 4. 2. (tkText field.Text))
            match field.Width with
            | None -> expanded 1 cell
            | Some w -> fixedWidth w cell)
    surround false (padXY 2. 2. (rowA MStart CCenter 2. cells))

/// Compose a centered-modal or popover body with classic raised message and action frames.
/// Supply buttons in display order and include their Controls in the panel's FocusOrder if desired.
let dialogCard title content buttons =
    let message =
        columnA MStart CStart 8. [ tkText (fun () -> title); content ]
        |> padXY 10. 8. |> surround false
    let actions = rowA MCenter CCenter 10. buttons |> padXY 10. 4. |> surround false
    let card = Element()
    add card message
    add card actions
    card.LayoutFn <- fun e c ->
        let loose = BoxConstraints.loose c.MaxW c.MaxH
        message.Layout loose
        actions.Layout loose
        let w = max c.MinW (max message.Size.W actions.Size.W)
        let fullWidth = { loose with MinW = w; MaxW = w }
        message.Layout fullWidth
        actions.Layout { fullWidth with MaxH = max 0. (c.MaxH - message.Size.H) }
        actions.Y <- message.Size.H
        e.Size <- BoxConstraints.constrain c { W = w; H = message.Size.H + actions.Size.H }
    card.PaintFn <- fun _ x y -> message.Paint(x,y) @ actions.Paint(x,y)
    card

let private normalizeKey key =
    if key >= uint32 'A' && key <= uint32 'Z' then key + 32u else key

let private matchesKey sym shift ctrl alt (shortcut: Shortcut) =
    normalizeKey sym = normalizeKey shortcut.KeySym && shift = shortcut.Shift && ctrl = shortcut.Ctrl && alt = shortcut.Alt

let private mnemonic (text: string) index =
    match index with
    | Some i when i >= 0 && i < text.Length && not (Char.IsLowSurrogate(text[i])) ->
        let count = if Char.IsSurrogatePair(text, i) then 2 else 1
        let key = if count = 2 then Char.ConvertToUtf32(text, i) else int text[i]
        let keysym = if key <= 0xff then uint32 key else 0x1000000u ||| uint32 key
        let x = if i = 0 then 0 else textWidth (text.Substring(0,i))
        ValueSome(struct (normalizeKey keysym, x, glyphWidth key))
    | _ -> ValueNone

let private drawLabel (r: Raster) x y foreground (text: string) underline =
    r.Text(x, y, text, foreground)
    match underline with
    | ValueSome(struct (_, start, width)) ->
        let descent = linespace - ascent
        let offset = min (descent-1) (descent/2)
        r.Rect(x+start, y+offset, width, 1, foreground)
    | ValueNone -> ()

let private hasMnemonic key = function
    | ValueSome(struct (sym, _, _)) -> sym = normalizeKey key
    | ValueNone -> false

let private itemLabel = function
    | Command (l, _) | Check (l, _, _) | Cascade (l, _) -> Some l
    | Separator -> None

let private enabled = function
    | Separator -> false
    | item -> (itemLabel item).Value.Enabled ()

let private command = function
    | Command (_, f) -> f ()
    | Check (_, value, f) -> batch (fun () -> let next = not (value.Peek()) in value.Value <- next; f next)
    | Separator | Cascade _ -> ()

type private MenuModel =
    { Rows: RowModel array; Width: int; Height: int; LabelX: int; AccelX: int; IndicatorX: int }
and private RowModel =
    { Item: MenuItem
      Underline: struct (uint32 * int * int) voption
      Child: MenuModel option
      Y: int
      H: int }

let rec private measureMenu (items: MenuItem list) =
    let mutable y = 1
    let mutable labelWidth, accelWidth, indicatorWidth = 0, 0, 0
    let rows =
        items |> List.map (fun item ->
            let h, underline, child =
                match itemLabel item with
                | None -> linespace, ValueNone, None
                | Some l ->
                    labelWidth <- max labelWidth (textWidth l.Text + 2)
                    let accel, indicator, child =
                        match item with
                        | Cascade (_, children) -> 16, 1, Some (measureMenu children)
                        | Check _ -> (l.Shortcut |> Option.map (fun s -> textWidth s.Text) |> Option.defaultValue 0), linespace+1, None
                        | _ -> (l.Shortcut |> Option.map (fun s -> textWidth s.Text) |> Option.defaultValue 0), 1, None
                    accelWidth <- max accelWidth (accel+2)
                    indicatorWidth <- max indicatorWidth (indicator+2)
                    linespace+5, mnemonic l.Text l.Underline, child
            let row = { Item = item; Underline = underline; Child = child; Y = y; H = h }
            y <- y + h
            row) |> List.toArray
    if accelWidth > 0 then labelWidth <- labelWidth + glyphWidth (int 'M')
    { Rows = rows; Width = indicatorWidth+labelWidth+accelWidth+4; Height = y+1
      LabelX = indicatorWidth+2; AccelX = indicatorWidth+labelWidth+2; IndicatorX = 4+indicatorWidth/2 }

// CHECK_MENU is the middle 9×9 of the X11 checkbutton tile; only the tick differs from the fill.
let private tick =
    [| struct (7,1,1); struct (6,2,2); struct (1,3,1); struct (5,3,3); struct (1,4,2)
       struct (4,4,3); struct (1,5,5); struct (2,6,3); struct (3,7,1) |]

// Scanlines of Tk's 8×10 right-pointing triangle with a two-pixel 3D border.
let private arrowLight =
    [| struct (0,1,2); struct (0,2,4); struct (0,3,5); struct (0,4,2); struct (4,4,3)
       struct (0,5,2); struct (0,6,2); struct (0,7,2); struct (0,8,2); struct (0,9,1) |]
let private arrowDark =
    [| struct (5,5,3); struct (4,6,3); struct (2,7,3); struct (2,8,2); struct (1,9,1) |]

let private drawArrow (r: Raster) x y isActive isOpen =
    let shadow = if isActive then 0x8e8e8e else 0x828282
    let light, dark = if isOpen then shadow, 0xffffff else 0xffffff, shadow
    for struct (dx,dy,run) in arrowLight do r.Rect(x+dx,y+dy,run,1,light)
    for struct (dx,dy,run) in arrowDark do r.Rect(x+dx,y+dy,run,1,dark)

let private paintMenu (r: Raster) model (selected, posted, scroll, states: struct (bool * bool) array) =
    let w = r.Width
    r.Rect(0,0,w,r.Height,bg)
    for i = 0 to model.Rows.Length-1 do
        let row = model.Rows[i]
        let y = row.Y-scroll
        if y + row.H > 1 && y < r.Height-1 then
            match itemLabel row.Item with
            | None ->
                r.Rect(1, y+row.H/2-1, w-3, 1, 0x828282)
                r.Rect(1, y+row.H/2, w-2, 1, 0xffffff)
            | Some l ->
                let struct (isEnabled, isChecked) = states[i]
                let isActive = isEnabled && selected = i
                if isActive then
                    r.Rect(1,y,w-2,row.H,activeBg)
                    Tk86Button.bevel r 1 y (w-2) row.H activeBg false
                let fg = if isEnabled then 0 else disabledFg
                let baseline = y + (row.H + 2*ascent - linespace)/2
                drawLabel r model.LabelX baseline fg l.Text row.Underline
                match row.Item with
                | Cascade _ -> drawArrow r (w-11) (y+(row.H-10)/2) isActive (posted=i)
                | _ ->
                    match l.Shortcut with Some s -> r.Text(model.AccelX, baseline, s.Text, fg) | None -> ()
                if isChecked then
                    let tx,ty = model.IndicatorX-4, y+row.H/2-4
                    for struct (dx,dy,run) in tick do r.Rect(tx+dx,ty+dy,run,1,fg)
    Tk86Button.bevel r 0 0 w r.Height bg false

type private MenuPane =
    { View: Element; Model: MenuModel; Hits: Element array
      Selection: Signal<int>; Posted: Signal<int>; Scroll: Signal<int>; Dispose: unit -> unit }

type private Origin = Bar of int | Detached of Anchor

type private PanelState =
    { Spec: Panel; Anchor: Anchor option; View: Element
      Dispose: unit -> unit; RestorePointers: unit -> unit
      FocusAt: int -> bool; mutable FocusIndex: int }

type private Target = Trigger of int | MenuRow of depth: int * row: int | PaneBackground | Outside

/// A viewport that owns its menubar, application content, and topmost popup layer. With an empty
/// menu list it only hosts contextual menus, dialogs and popovers. Give it finite constraints.
let shell (menus: Menu list) (build: Shell -> Element) : Element =
    let root, bar, menuCatcher, menuLayer, panelLayer = Element(), Element(), Element(), Element(), Element()
    let barItems = List.toArray menus
    let barModels = barItems |> Array.map (fun m -> measureMenu m.Items)
    let barMnemonics = barItems |> Array.map (fun m -> mnemonic m.Title.Text m.Title.Underline)
    let widths = barItems |> Array.map (fun m -> textWidth m.Title.Text + 13)
    let titleHeight = linespace+13
    let activeBar = signal -1
    let panes = ResizeArray<MenuPane>()
    let mutable origin: Origin option = None
    let mutable panel: PanelState option = None
    let mutable activeDepth = 0
    let mutable armed = false
    let mutable savedFocus: (int * FocusBinding option) option = None
    let focusId = Focus.newId ()
    let mutable onKey = fun (_: int) (_: uint32) (_: bool) (_: bool) (_: bool) -> false
    let sink =
        { new IRawInputSink with
            member _.KeyDown(k,s,shift,ctrl,alt) = onKey k s shift ctrl alt
            member _.KeyUp(_,_,_,_,_) = ()
            member _.TextInput _ = ()
            member _.Blur() = () }
    let takeFocus () =
        savedFocus <- Some(Focus.currentId.Peek(), Focus.binding)
        Focus.focusRaw focusId sink
    let restoreFocus () =
        let previous = savedFocus
        savedFocus <- None
        match previous with
        | Some (id, Some (RawBinding b)) -> Focus.focusRaw id b
        | Some (id, Some (TextBinding(v,f))) -> Focus.blur (); Focus.focus id v f
        | _ -> Focus.blur ()
    let mutable routePointer = fun (_: PointerKind) (_: float) (_: float) -> ()
    let mutable hoverTitle = ignore
    let mutable hoverRow = fun (_: MenuPane) (_: int) -> ()
    let mutable scrollPane = fun (_: MenuPane) (_: float) -> ()
    let captureMove (e: Element) k x y =
        match within root e with Some (struct (ox,oy)) -> routePointer k (ox+x) (oy+y) | None -> ()

    let titles =
        barItems |> Array.mapi (fun i menu ->
            let hover = signal false
            let view =
                Tk86Controls.surface (fun () -> widths[i], titleHeight)
                    (fun () -> menu.Title.Enabled (), activeBar.Value = i, hover.Value)
                    (fun r (enabled, posted, hover) ->
                        let highlighted = enabled && (hover || posted)
                        let color = if highlighted then activeBg else bg
                        r.Rect(0,0,r.Width,r.Height,color)
                        if posted && enabled then Tk86Button.bevel r 0 0 r.Width r.Height color false
                        drawLabel r 7 ((r.Height+2*ascent-linespace)/2) (if enabled then 0 else disabledFg) menu.Title.Text barMnemonics[i])
            view.OnPointer <- Some(captureMove view)
            view.OnHover <- Some(fun inside -> hover.Value <- inside; if inside then hoverTitle i)
            add bar view
            view)

    bar.LayoutFn <- fun e c ->
        let mutable x,y = 1.,1.
        for i = 0 to titles.Length-1 do
            let title = titles[i]
            let w = min (float widths[i]) (max 0. (c.MaxW-2.))
            if x > 1. && x+w > c.MaxW-1. then x <- 1.; y <- y+float titleHeight
            let h = max 0. (min (float titleHeight) (c.MaxH-y-1.))
            title.Layout(BoxConstraints.tightWH w h)
            title.X <- x; title.Y <- y
            x <- x+w
        let h = if titles.Length = 0 then 0. else y+float titleHeight+1.
        e.Size <- BoxConstraints.constrain c { W = c.MaxW; H = h }
    bar.PaintFn <- fun e x y ->
        if titles.Length = 0 then [] else
        let w,h = e.Size.W,e.Size.H
        [ yield FillRect(rect x y w h, gray bg)
          for title in titles do yield! title.Paint(x,y)
          if w >= 2. && h >= 2. then
              yield FillRect(rect x y w 1., gray 255)
              yield FillRect(rect x (y+1.) 1. (h-1.), gray 255)
              yield FillRect(rect (x+w-1.) (y+1.) 1. (h-1.), gray 130)
              yield FillRect(rect (x+1.) (y+h-1.) (w-2.) 1., gray 130) ]

    let createPane model =
        createDetachedRoot (fun dispose ->
            let selected, posted, scroll = signal -1, signal -1, signal 0
            let states = refSignal Array.empty
            effect (fun () ->
                states.Value <- model.Rows |> Array.map (fun r ->
                    let isChecked = match r.Item with Check (_, v, _) -> v.Value | _ -> false
                    struct (enabled r.Item, isChecked))) |> ignore
            let view =
                Tk86Controls.surface (fun () -> model.Width, model.Height)
                    (fun () -> selected.Value, posted.Value, scroll.Value, states.Value)
                    (fun r s -> paintMenu r model s)
            let hits = Array.init model.Rows.Length (fun _ -> Element())
            let pane = { View = view; Model = model; Hits = hits; Selection = selected; Posted = posted; Scroll = scroll; Dispose = dispose }
            view.OnContextMenu <- Some(fun _ _ -> ())
            view.OnHover <- Some ignore
            view.OnScroll <- Some(fun dy -> scrollPane pane dy)
            let measure = view.LayoutFn
            view.LayoutFn <- fun e c ->
                measure e c
                let offset = scroll.Peek()
                for i = 0 to hits.Length-1 do
                    let row = model.Rows[i]
                    let y = float (row.Y-offset)
                    let top = max 1. y
                    let height = max 0. (min (e.Size.H-1.) (y + float row.H) - top)
                    let target = hits[i]
                    target.X <- 1.; target.Y <- top
                    target.Layout(BoxConstraints.tightWH (max 0. (e.Size.W-2.)) height)
            for i = 0 to hits.Length-1 do
                let hit = hits[i]
                hit.OnHover <- Some(fun inside -> if inside then hoverRow pane i)
                add view hit
            pane)

    let limit size position = max 0. (min size position)
    let placeAnchored anchor (view: Element) =
        let w,h = root.Size.W, root.Size.H
        let vw,vh = view.Size.W, view.Size.H
        let x,y =
            match anchor with
            | Below e ->
                let struct (x,y) = within root e |> Option.defaultValue (struct (0.,0.))
                x, (if y+e.Size.H+vh > h && y >= vh then y-vh else y+e.Size.H)
            | At(e, x, y) ->
                let struct (ox,oy) = within root e |> Option.defaultValue (struct (0.,0.))
                ox+x, oy+y
        view.X <- Math.Round(limit (w-vw) x)
        view.Y <- Math.Round(limit (h-vh) y)

    let setScroll (pane: MenuPane) offset =
        let limit = max 0 (pane.Model.Height-int pane.View.Size.H)
        let offset = min limit (max 0 offset)
        if pane.Scroll.Peek() <> offset then
            pane.Scroll.Value <- offset
            pane.View.NeedsLayout <- true
            pane.View.Layout pane.View.LastConstraints

    let updateOverlays () =
        let w,h = root.Size.W, root.Size.H
        let loose = BoxConstraints.loose w h
        let fullscreen = BoxConstraints.tightWH w h
        menuCatcher.Layout fullscreen
        menuLayer.Layout fullscreen
        panelLayer.Layout fullscreen
        for depth = 0 to panes.Count-1 do
            let pane = panes[depth]
            let view = pane.View
            view.Layout loose
            setScroll pane (pane.Scroll.Peek())
            if depth = 0 then
                let anchor = match origin.Value with Bar i -> Below titles[i] | Detached a -> a
                placeAnchored anchor view
            else
                let parent = panes[depth-1]
                let item = parent.Model.Rows[parent.Posted.Peek()]
                let right = parent.View.X + parent.View.Size.W - 1.
                let left = parent.View.X - view.Size.W + 1.
                let x = if right+view.Size.W > w && left >= 0. then left else right
                view.X <- Math.Round(limit (w-view.Size.W) x)
                view.Y <- Math.Round(limit (h-view.Size.H) (parent.View.Y + float (item.Y-parent.Scroll.Peek()) - 1.))
        match panel with
        | Some p ->
            p.View.Layout loose
            match p.Anchor with
            | Some anchor -> placeAnchored anchor p.View
            | None ->
                p.View.X <- Math.Round((w-p.View.Size.W)/2.)
                p.View.Y <- Math.Round((h-p.View.Size.H)/2.)
        | None -> ()

    let dropPanes count =
        for i = panes.Count-1 downto count do
            let pane = panes[i]
            panes.RemoveAt i
            detach menuLayer pane.View
            pane.Dispose ()
        if count > 0 then panes[count-1].Posted.Value <- -1
        activeDepth <- min activeDepth (max 0 (count-1))

    let dismiss restore =
        if origin.IsSome || panel.IsSome then
            batch (fun () ->
                origin <- None
                activeBar.Value <- -1
                armed <- false
                dropPanes 0
                menuCatcher.OnPointer <- None
                menuCatcher.OnContextMenu <- None
                menuCatcher.OnHover <- None
                menuCatcher.OnScroll <- None
                menuCatcher.OnPreviewKeyDown <- None
                match panel with
                | Some p ->
                    panel <- None
                    p.RestorePointers ()
                    detach panelLayer p.View
                    p.Dispose ()
                    panelLayer.OnPointer <- None
                    panelLayer.OnContextMenu <- None
                    panelLayer.OnHover <- None
                    panelLayer.OnScroll <- None
                    panelLayer.OnPreviewKeyDown <- None
                    panelLayer.BlocksPreviewBehind <- false
                | None -> ()
                if restore then restoreFocus ()
                else
                    savedFocus <- None
                    if Focus.currentId.Peek() = focusId then Focus.blur ()
                requestPaint root)
    let dismissPanel () =
        match panel with Some p -> dismiss true; p.Spec.OnDismiss () | None -> ()
    onCleanup (fun () -> dismiss false)

    let pushPane model =
        let pane = createPane model
        panes.Add pane
        add menuLayer pane.View
        pane

    let nextItem (model: MenuModel) start direction =
        let n = model.Rows.Length
        let mutable i, attempts = start, 0
        let mutable found = -1
        while found < 0 && attempts < n do
            i <- (i+direction+n)%n
            if enabled model.Rows[i].Item then found <- i
            attempts <- attempts+1
        found
    let firstItem model = nextItem model -1 1
    let reveal (pane: MenuPane) i =
        let row = pane.Model.Rows[i]
        let offset = pane.Scroll.Peek()
        let height = int pane.View.Size.H
        if row.Y-offset < 1 then setScroll pane (row.Y-1)
        elif row.Y+row.H-offset >= height then setScroll pane (row.Y+row.H-height+1)
    let select depth i =
        let pane = panes[depth]
        activeDepth <- depth
        if pane.Selection.Peek() <> i then
            dropPanes (depth+1)
            pane.Selection.Value <- i
    let cascade depth i enter =
        let pane = panes[depth]
        match pane.Model.Rows[i].Child with
        | Some child when child.Rows.Length > 0 ->
            if pane.Posted.Peek() <> i then
                dropPanes (depth+1)
                pane.Posted.Value <- i
                pushPane child |> ignore
                updateOverlays ()
            if enter then
                activeDepth <- depth+1
                let childPane = panes[depth+1]
                if childPane.Selection.Peek() < 0 then childPane.Selection.Value <- firstItem child
                if childPane.Selection.Peek() >= 0 then reveal childPane (childPane.Selection.Peek())
            true
        | _ -> false

    let post which model keyboard =
        if model.Rows.Length > 0 then
            batch (fun () ->
                if panel.IsSome then dismiss true
                if origin.IsNone then takeFocus ()
                dropPanes 0
                origin <- Some which
                activeDepth <- 0
                activeBar.Value <- match which with Bar i -> i | Detached _ -> -1
                menuCatcher.OnPointer <- Some(captureMove menuCatcher)
                menuCatcher.OnContextMenu <- Some(fun _ _ -> dismiss true)
                menuCatcher.OnHover <- Some ignore
                menuCatcher.OnScroll <- Some ignore
                menuCatcher.OnPreviewKeyDown <- Some(fun k s shift ctrl alt -> onKey k s shift ctrl alt)
                let pane = pushPane model
                if keyboard then pane.Selection.Value <- firstItem model
                updateOverlays ()
                if pane.Selection.Peek() >= 0 then reveal pane (pane.Selection.Peek())
                requestPaint root)

    let hasBar i = barItems[i].Title.Enabled () && barModels[i].Rows.Length > 0
    let postBar i keyboard = if hasBar i then post (Bar i) barModels[i] keyboard
    let currentBar () = match origin with Some(Bar i) -> i | _ -> -1
    hoverTitle <- fun i -> if currentBar () >= 0 && currentBar () <> i then postBar i false
    for title in titles do
        title.OnContextMenu <- Some(fun _ _ -> if origin.IsSome then dismiss true)

    let pathEnabled depth =
        let i = currentBar ()
        let mutable ok = i < 0 || hasBar i
        let mutable d = 0
        while ok && d < depth do
            let pane = panes[d]
            ok <- enabled pane.Model.Rows[pane.Posted.Peek()].Item
            d <- d+1
        ok

    let paneDepth pane =
        let mutable i = panes.Count - 1
        while i >= 0 && not (obj.ReferenceEquals(panes[i], pane)) do i <- i-1
        i

    hoverRow <- fun pane i ->
        let depth = paneDepth pane
        if depth >= 0 && pathEnabled depth then
            batch (fun () ->
                let ok = enabled pane.Model.Rows[i].Item
                select depth (if ok then i else -1)
                if ok then cascade depth i false |> ignore)
    scrollPane <- fun pane dy ->
        let depth = paneDepth pane
        let offset = pane.Scroll.Peek()
        let next = min (max 0 (pane.Model.Height-int pane.View.Size.H)) (max 0 (offset-int dy))
        if depth >= 0 && offset <> next then
            dropPanes (depth+1)
            setScroll pane next

    let findTarget x y =
        let mutable depth = panes.Count-1
        let mutable target = Outside
        while depth >= 0 && target = Outside do
            let pane = panes[depth]
            let lx,ly = x-pane.View.X, y-pane.View.Y
            if inside pane.View lx ly then
                let row = if lx < 1. || lx >= pane.View.Size.W-1. then -1 else
                          pane.Hits |> Array.tryFindIndex (fun hit -> inside hit (lx-hit.X) (ly-hit.Y)) |> Option.defaultValue -1
                target <- if row < 0 then PaneBackground else MenuRow(depth,row)
            depth <- depth-1
        if target <> Outside then target
        else
            match titles |> Array.tryFindIndex (fun e -> inside e (x-bar.X-e.X) (y-bar.Y-e.Y)) with
            | Some i -> Trigger i
            | None -> Outside

    let invoke depth i =
        let item = panes[depth].Model.Rows[i].Item
        if enabled item && pathEnabled depth then
            select depth i
            match item with
            | Cascade _ -> cascade depth i true |> ignore
            | _ -> dismiss true; command item

    routePointer <- fun kind x y ->
        batch (fun () ->
            match kind, findTarget x y with
            | Down, Trigger i when hasBar i ->
                if currentBar () = i then dismiss true
                else postBar i false; armed <- true
            | Down, MenuRow(d,i) -> hoverRow panes[d] i; armed <- true
            | Down, Outside when origin.IsSome -> dismiss true
            | Move, Trigger i when armed && currentBar () >= 0 -> hoverTitle i
            | Move, MenuRow(d,i) when armed -> hoverRow panes[d] i
            | Up, target when armed ->
                armed <- false
                match target with
                | MenuRow(d,i) -> invoke d i
                | Outside -> dismiss true
                | _ -> ()
            | _ -> ())

    let rotateBar direction =
        let n = titles.Length
        let current = currentBar ()
        let mutable i = if current >= 0 then current else if direction > 0 then -1 else 0
        let mutable remaining = n
        while remaining > 0 do
            i <- (i+direction+n)%n
            if hasBar i then postBar i true; remaining <- 0
            else remaining <- remaining-1

    let rec accelerator sym shift ctrl alt (model: MenuModel) =
        model.Rows |> Array.tryPick (fun row ->
            if not (enabled row.Item) then None
            else
                match row.Child with
                | Some child -> accelerator sym shift ctrl alt child
                | None ->
                    match (itemLabel row.Item).Value.Shortcut with
                    | Some s when matchesKey sym shift ctrl alt s -> Some row.Item
                    | _ -> None)
    let barAccelerator sym shift ctrl alt =
        let mutable i = 0
        let mutable matchItem = None
        while i < barItems.Length && matchItem.IsNone do
            if hasBar i then matchItem <- accelerator sym shift ctrl alt barModels[i]
            i <- i+1
        matchItem

    let runAccelerator = function
        | Some item -> dismiss true; command item; true
        | None -> false
    let bare shift ctrl alt = not (shift || ctrl || alt)
    let stepSelection depth direction absolute =
        let pane = panes[depth]
        let start =
            if absolute then (if direction > 0 then -1 else 0)
            elif pane.Selection.Peek() < 0 then -direction
            else pane.Selection.Peek()
        let next = nextItem pane.Model start direction
        select depth next
        if next >= 0 then reveal pane next

    onKey <- fun _ sym shift ctrl alt ->
        match panel with
        | Some p ->
            match sym with
            | 0xff1bu when bare shift ctrl alt -> dismissPanel (); true
            | 0xff09u | 0xfe20u when not ctrl && not alt ->
                let count = p.Spec.FocusOrder.Length
                let delta = if shift || sym = 0xfe20u then -1 else 1
                let mutable i = if p.FocusIndex < 0 && delta < 0 then 0 else p.FocusIndex
                let mutable tried, focused = 0, false
                while tried < count && not focused do
                    i <- (i+delta+count)%count
                    focused <- p.FocusAt i
                    tried <- tried+1
                count > 0
            | 0xff0du | 0xff8du when bare shift ctrl alt && p.Spec.OnAccept.IsSome -> p.Spec.OnAccept.Value (); true
            | _ -> false
        | None when panes.Count > 0 ->
            batch (fun () ->
                let depth = activeDepth
                let pane = panes[depth]
                let i = pane.Selection.Peek()
                if not (pathEnabled depth) then dismiss true
                elif not (runAccelerator (accelerator sym shift ctrl alt panes[0].Model)) then
                    if bare shift ctrl alt then
                        match sym with
                        | 0xff1bu | 0xff51u when depth > 0 -> dropPanes depth; requestPaint root
                        | 0xff1bu -> dismiss true
                        | 0xff51u when currentBar () >= 0 -> rotateBar -1
                        | 0xff53u ->
                            let entered = i >= 0 && enabled pane.Model.Rows[i].Item && cascade depth i true
                            if not entered && currentBar () >= 0 then rotateBar 1
                        | 0xff52u -> stepSelection depth -1 false
                        | 0xff54u -> stepSelection depth 1 false
                        | 0xff50u -> stepSelection depth 1 true
                        | 0xff57u -> stepSelection depth -1 true
                        | 0xff0du | 0xff8du | 0x20u when i >= 0 -> invoke depth i
                        | _ ->
                            match pane.Model.Rows |> Array.tryFindIndex (fun row -> hasMnemonic sym row.Underline && enabled row.Item) with
                            | Some row -> invoke depth row
                            | None -> ()
                    elif alt && not ctrl then
                        match barMnemonics |> Array.tryFindIndex (hasMnemonic sym) with
                        | Some i -> postBar i true
                        | None -> ()
                true)
        | None ->
            if runAccelerator (barAccelerator sym shift ctrl alt) then true
            elif sym = 0xffc7u && bare shift ctrl alt && (Array.exists2 (fun (m: Menu) b -> m.Title.Enabled () && b.Rows.Length > 0) barItems barModels) then
                rotateBar 1; true
            elif alt && not ctrl then
                match barMnemonics |> Array.tryFindIndex (hasMnemonic sym) with
                | Some i when hasBar i -> postBar i true; true
                | _ -> false
            else false

    let showPanel anchor create =
        dismiss true
        let spec, dispose = createDetachedRoot (fun dispose -> create (), dispose)
        let view = surround false spec.Content
        let controls = List.toArray spec.FocusOrder
        let handlers = controls |> Array.map (fun c -> c.Element.OnPointer)
        let focusAt i =
            let control = controls[i]
            let focused =
                match control.Element.TabFocus with
                | Some(_, focus) -> focus ()
                | None -> control.Focus (); true
            if focused then
                match panel with Some p -> p.FocusIndex <- i | None -> ()
            focused
        let restore () =
            for i = 0 to controls.Length-1 do controls[i].Element.OnPointer <- handlers[i]
        panel <- Some { Spec = spec; Anchor = anchor; View = view
                        Dispose = dispose; FocusAt = focusAt; RestorePointers = restore; FocusIndex = -1 }
        for i = 0 to controls.Length-1 do
            controls[i].Element.OnPointer <- Some(fun kind x y ->
                if kind = Down then focusAt i |> ignore
                match handlers[i] with Some f -> f kind x y | None -> ())
        takeFocus ()
        let mutable i = 0
        while i < controls.Length && not (focusAt i) do i <- i+1
        let outside () = if anchor.IsSome then dismissPanel ()
        panelLayer.OnPointer <- Some(fun k _ _ -> if k = Down then outside ())
        panelLayer.OnContextMenu <- Some(fun _ _ -> outside ())
        panelLayer.OnHover <- Some ignore
        panelLayer.OnScroll <- Some ignore
        panelLayer.OnPreviewKeyDown <- Some(fun k s shift ctrl alt -> onKey k s shift ctrl alt)
        panelLayer.BlocksPreviewBehind <- true
        view.OnPointer <- Some(fun _ _ _ -> ())
        view.OnContextMenu <- Some(fun _ _ -> ())
        add panelLayer view
        updateOverlays ()
        requestPaint root

    let controller =
        { PostMenu = fun anchor items -> post (Detached anchor) (measureMenu items) false
          ShowPopover = fun anchor spec -> showPanel (Some anchor) spec
          ShowDialog = showPanel None
          Dismiss = fun () -> dismiss true
          HandleKey = fun k s shift ctrl alt -> onKey k s shift ctrl alt }
    let client = build controller
    for child in [client; menuCatcher; bar; menuLayer; panelLayer] do add root child
    root.OnPreviewKeyDown <- Some(fun k sym shift ctrl alt ->
        if origin.IsNone && panel.IsNone then onKey k sym shift ctrl alt else false)
    root.LayoutFn <- fun e c ->
        e.Size <- { W = c.MaxW; H = c.MaxH }
        bar.Layout { c with MinW = c.MaxW; MinH = 0. }
        client.X <- 0.; client.Y <- bar.Size.H
        client.Layout(BoxConstraints.tightWH c.MaxW (max 0. (c.MaxH-client.Y)))
        updateOverlays ()
    root.PaintFn <- fun e x y ->
        // Scroll viewports update their child offsets during paint. Resolve anchors after painting the page.
        let body = client.Paint(x,y)
        if origin.IsSome || panel.IsSome then updateOverlays ()
        [ yield! body
          yield! bar.Paint(x,y)
          for pane in panes do yield! pane.View.Paint(x,y)
          match panel with
          | Some p ->
              if p.Anchor.IsNone then yield FillRect(rect x y e.Size.W e.Size.H, Color.rgba 0uy 0uy 0uy 70uy)
              yield! p.View.Paint(x,y)
          | None -> () ]
    root
