// X11 metrics and painting adapted from Tk 8.6.17 tkUnixButton.c,
// tkUnixMenubu.c, tkUnixMenu.c, tkEntry.c and tkUnixScale.c. See LICENSE-Tk.
module Wisp.Tk86Forms

open System
open System.Globalization
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Raster
open Wisp.Tk86Controls

let private normal = 0xd9d9d9
let private active = 0xececec
let private muted = 0xa3a3a3
let private bevel = Tk86Button.bevel
let private ring = Tk86Button.focusRing
let private zeroWidth = textWidth "0"
let private baseline height = (height - linespace) / 2 + ascent
let private face hover disabled = if hover && not disabled then active else normal
let private ink disabled = if disabled then muted else 0

let private bind id (e:Element) disabled key blur =
    let sink =
        { new IRawInputSink with
            member _.KeyDown(_, sym, shift, ctrl, alt) = not (disabled ()) && key sym shift ctrl alt
            member _.KeyUp(_, _, _, _, _) = ()
            member _.TextInput _ = ()
            member _.Blur() = blur () }
    onCleanup (fun () -> if Focus.currentId.Peek() = id then Focus.blur ())
    let focus () = if not (disabled ()) then Focus.focusRaw id sink
    e.TabFocus <- Some(id, fun () -> if disabled () then false else focus (); true)
    { Element = e; Focus = focus }

let private fillBevel (r:Raster) x y w h color sunken =
    r.Rect(x,y,w,h,color)
    bevel r x y w h color sunken

// The native X11 radio indicator is a fixed 12px tile. '.' is transparent to
// the button background, even when the widget has a larger requested height.
let private radioTile =
    [| "............"; "....dddd...."; "..ddwwwwdd.."; "..dwwwwwwl.."
       ".dwwwoowwwl."; ".dwwoooowwl."; ".dwwoooowwl."; ".dwwwoowwwl."
       "..dwwwwwwl.."; "..llwwwwll.."; "....llll...."; "............" |]

/// Bind several radio controls to the same value getter and setter for an exclusive group.
let radio label choice value disabled changed =
    let id, hovered = Focus.newId (), signal false
    let space = linespace + zeroWidth
    let e = surface (fun () -> 6 + space + textWidth (label ()), 6 + linespace)
                    (fun () -> label (), value () = choice, disabled (), hovered.Value, Focus.isFocused id)
                    (fun r (s, selected, d, hover, focus) ->
                        let bg = face hover d
                        let x = (r.Width - textWidth s - space) / 2 + space
                        let left, top = x - space/2 - 6, r.Height/2 - 6
                        r.Rect(0,0,r.Width,r.Height,bg)
                        r.Text(x, baseline r.Height, s, ink d)
                        let dark = if bg = active then 0x8e8e8e else 0x828282
                        for y = 0 to 11 do
                            let row = radioTile[y]
                            let mutable i = 0
                            while i < row.Length do
                                let ch = row[i]
                                let mutable j = i + 1
                                while j < row.Length && row[j] = ch do j <- j + 1
                                let color =
                                    match ch with
                                    | 'd' -> dark | 'l' -> 0xffffff
                                    | 'o' when selected -> ink d
                                    | 'w' | 'o' when not d -> 0xffffff
                                    | _ -> bg
                                r.Rect(left+i,top+y,j-i,1,color)
                                i <- j
                        ring r focus)
    let choose () = changed choice
    let c = bind id e disabled (fun sym _ _ _ ->
        if sym = 0x20u || sym = 0xff0du || sym = 0xff8du then choose (); true else false) ignore
    e.OnHover <- Some(fun inside -> hovered.Value <- inside)
    e.OnPointer <- Some(fun kind _ _ -> if kind = Down && not (disabled ()) then c.Focus(); choose ())
    c

/// An option value need not be its display label. Disabled choices remain visible.
type Choice = { Value: string; Label: string; Enabled: bool }

/// A classic Tk option menu, posted in the containing viewport's overlay. Arrow keys,
/// Home/End, or the wheel browse; Return accepts and Escape cancels.
let select (overlays: AnchoredOverlays) columns (choices:unit -> Choice array) value disabled changed =
    let id, hovered = Focus.newId (), signal false
    let options = memo choices
    let cursor, first = signal -1, signal 0
    let rowH, indicatorW = linespace + 5, linespace + 3
    let indexOf (opts:Choice array) v = Array.tryFindIndex (fun o -> o.Value = v) opts |> Option.defaultValue -1
    let e =
        surface (fun () -> 31 + max 1 columns * zeroWidth, linespace + 10)
            (fun () -> options.Value, value (), hovered.Value, disabled (), Focus.isFocused id)
            (fun r (opts, v, hover, d, focus) ->
                let i = indexOf opts v
                let s = if i >= 0 then opts[i].Label else v
                let bg = face hover d
                r.Rect(0,0,r.Width,r.Height,bg)
                r.Text((r.Width - textWidth s - 19)/2, baseline r.Height, s, ink d)
                fillBevel r (r.Width-17) ((r.Height-4)/2) 11 4 bg false
                bevel r 1 1 (r.Width-2) (r.Height-2) bg false
                ring r focus)
    let mutable popup: Element option = None
    let mutable dragStart = ValueNone
    let close () = overlays.Dismiss e
    let rowCount h =
        if h > 2 then max 1 ((h-2)/rowH) else 0
    let topRow count visible start = min (max 0 (count-visible)) start
    let reveal count visible i =
        if visible > 0 && i >= 0 && i < count then
            let start = Math.Clamp(first.Peek(), max 0 (i-visible+1), i)
            first.Value <- topRow count visible start
    let enabledIndex (opts:Choice array) start delta =
        let mutable i = start
        while i >= 0 && i < opts.Length && not opts[i].Enabled do i <- i + delta
        if i >= 0 && i < opts.Length then i else -1
    let highlight i =
        let opts = options.Peek()
        cursor.Value <- if i >= 0 && i < opts.Length && opts[i].Enabled then i else -1
    let choose i =
        let opts = options.Peek()
        if not (disabled ()) && i >= 0 && i < opts.Length && opts[i].Enabled then
            close ()
            changed opts[i].Value
    let rowAt (view: Element) x y =
        if x >= 1. && x < view.Size.W-1. && y >= 1. && y < view.Size.H-1. then
            let visible = view.Children.Count
            topRow (options.Peek().Length) visible (first.Peek()) + (int y-1)/rowH
        else -1
    let rec openList point =
        let opts = options.Peek()
        let i = indexOf opts (value ())
        let start = if i >= 0 && opts[i].Enabled then i else enabledIndex opts 0 1
        if not (disabled ()) && start >= 0 then
            cursor.Value <- start
            first.Value <- 0
            let view, dispose =
                createDetachedRoot (fun dispose ->
                    let accelSpace = glyphWidth (int 'M')
                    let view =
                        surface (fun () ->
                            let opts = options.Value
                            let mutable widest = 0
                            for o in opts do widest <- max widest (textWidth o.Label)
                            widest + indicatorW + accelSpace + 8, 2 + opts.Length * rowH)
                            (fun () -> options.Value, value (), cursor.Value, first.Value)
                            (fun r (opts, selected, hi, scroll) ->
                                r.Rect(0,0,r.Width,r.Height,normal)
                                let visible = rowCount r.Height
                                let first = topRow opts.Length visible scroll
                                for i = first to min (opts.Length-1) (first+visible-1) do
                                    let o = opts[i]
                                    let y = 1 + (i-first)*rowH
                                    if i = hi && o.Enabled then fillBevel r 1 y (r.Width-2) rowH active false
                                    let fg = ink (not o.Enabled)
                                    r.Text(indicatorW+2, y+(rowH+2*ascent-linespace)/2, o.Label, fg)
                                    if o.Value = selected then
                                        // Tk's RADIO_MENU tile is the center 6×6 of the radio indicator.
                                        let cx, cy = 4+indicatorW/2, y+rowH/2
                                        r.Rect(cx-1,cy-2,2,1,fg)
                                        r.Rect(cx-2,cy-1,4,2,fg)
                                        r.Rect(cx-1,cy+1,2,1,fg)
                                bevel r 0 0 r.Width r.Height normal false)
                    let measure = view.LayoutFn
                    view.LayoutFn <- fun view c ->
                        let h = floor c.MaxH
                        let rows = int (h-2.) / rowH
                        let h = if rows > 0 then float (2+rows*rowH) else h
                        measure view (BoxConstraints.loose (floor c.MaxW) h)
                        let count = options.Peek().Length
                        let visible = min count (rowCount (int view.Size.H))
                        let slots = view.Children
                        if visible <> slots.Count then reveal count visible (cursor.Peek())
                        first.Value <- topRow count visible (first.Peek())
                        while slots.Count > visible do
                            slots[slots.Count-1].Parent <- None
                            slots.RemoveAt(slots.Count-1)
                        while slots.Count < visible do
                            let n = slots.Count
                            let hit = Element()
                            hit.Parent <- Some view
                            hit.OnHover <- Some(fun inside ->
                                if inside then highlight (topRow (options.Peek().Length) slots.Count (first.Peek()) + n))
                            slots.Add hit
                        for n = 0 to slots.Count-1 do
                            let slot = slots[n]
                            slot.X <- 1.
                            slot.Y <- float (1+n*rowH)
                            slot.Layout(BoxConstraints.tightWH (max 0. (view.Size.W-2.)) (min (float rowH) (view.Size.H-1.-slot.Y)))
                    view.OnPointer <- Some(fun kind x y ->
                        let i = rowAt view x y
                        match kind with
                        | Down | Move -> highlight i
                        | Up when x < 0. || y < 0. || x >= view.Size.W || y >= view.Size.H -> close ()
                        | Up -> choose i)
                    view.OnContextMenu <- Some(fun _ _ -> close ())
                    view.OnPreviewKeyDown <- Some(fun _ sym shift ctrl alt -> key sym shift ctrl alt)
                    view.OnScroll <- Some(fun dy ->
                        let limit = max 0 (options.Peek().Length-view.Children.Count)
                        first.Value <- Math.Clamp(first.Peek() + sign dy, 0, limit))
                    view, dispose)
            popup <- Some view
            dragStart <- point
            let place (anchor: Size) (pane: Size) =
                let visible = rowCount (int pane.H)
                let startRow = max 0 (start-visible+1)
                let row = max 0 (min (visible-1) (max 0 i-startRow))
                let top = float (1+row*rowH)
                match point with
                | ValueSome(struct (x,y)) -> struct (x-floor (pane.W/2.), y-float (linespace/2+2)-top)
                | ValueNone -> struct (floor ((anchor.W-pane.W)/2.), -top)
            overlays.Post e view place (fun () ->
                popup <- None
                dragStart <- ValueNone
                dispose ())
    and key sym _ _ _ =
        let move (view: Element) start delta =
            let opts = options.Peek()
            let i = enabledIndex opts start delta
            if i >= 0 then
                batch (fun () ->
                    cursor.Value <- i
                    reveal opts.Length view.Children.Count i)
        match sym, popup with
        | 0xff1bu, Some _ -> close (); true
        | (0xff0du | 0xff8du | 0x20u), Some _ -> choose (cursor.Peek()); true
        | (0xff52u | 0xff54u), Some view ->
            let dir = if sym = 0xff52u then -1 else 1
            let current = cursor.Peek()
            move view (if current >= 0 then current+dir elif dir = 1 then 0 else options.Peek().Length-1) dir
            true
        | (0xff50u | 0xff57u), _ ->
            if popup.IsNone then openList ValueNone
            match popup with
            | Some view when sym = 0xff50u -> move view 0 1
            | Some view -> move view (options.Peek().Length-1) -1
            | None -> ()
            true
        | (0xff0du | 0xff8du | 0x20u | 0xff52u | 0xff54u), None -> openList ValueNone; true
        | _ -> false
    let c = bind id e disabled key close
    e.OnHover <- Some(fun over -> hovered.Value <- over)
    e.OnPointer <- Some(fun kind x y ->
        if not (disabled ()) then
            match kind, dragStart with
            | Down, _ ->
                c.Focus()
                if popup.IsSome then close () else openList (ValueSome(struct (x,y)))
            | (Move | Up), ValueSome(struct (sx,sy)) ->
                if kind = Up then dragStart <- ValueNone
                if x <> sx || y <> sy then
                    match popup, overlays.PopupPoint e x y with
                    | Some view, ValueSome(struct (px,py)) ->
                        if kind = Move then highlight (rowAt view px py)
                        elif px >= 0. && py >= 0. && px < view.Size.W && py < view.Size.H then choose (rowAt view px py)
                        elif x < 0. || y < 0. || x >= e.Size.W || y >= e.Size.H then close ()
                    | _ -> ()
            | _ -> ())
    effect (fun () -> if disabled () || not (Focus.isFocused id) then close ()) |> ignore
    onCleanup close
    c

/// Horizontal Tk scale without its optional value label. The range is snapped
/// to `step` units relative to `minimum`; the endpoint is always reachable.
let scale length minimum maximum step (value:unit -> float) disabled changed =
    let span = maximum-minimum
    if not (Double.IsFinite span && Double.IsFinite step) || span <= 0. || step <= 0. || not (Double.IsFinite (span/step)) then
        invalidArg "step" "A scale needs a finite increasing range and a positive resolution."
    let id, hover = Focus.newId (), signal false
    let set v =
        let n =
            if v >= maximum then maximum
            elif v <= minimum then minimum
            else Math.Clamp(minimum + step * Math.Round((v-minimum)/step, MidpointRounding.AwayFromZero), minimum, maximum)
        if n <> value () then changed n
    let nudge direction increment =
        let current = value ()
        let current = if Double.IsNaN current then minimum else Math.Clamp(current, minimum, maximum)
        if direction < 0 && current = maximum && increment = step then
            // The upper endpoint can be between grid positions. Move to
            // its predecessor instead of subtracting then rounding twice.
            let previous = minimum + (Math.Ceiling(span/step)-1.) * step
            set (if previous < maximum then previous else maximum-step)
        else set (current + float direction * increment)
    let travel w = max 0 (w-36)
    let center w v =
        18 + int ((if Double.IsNaN v then 0. else Math.Clamp((v-minimum)/span,0.,1.)) * float (travel w) + 0.5)
    let e = surface (fun () -> max 30 length + 4, 21)
                    (fun () -> value (), hover.Value, disabled (), Focus.isFocused id)
                    (fun r (v,h,d,f) ->
                        r.Rect(0,0,r.Width,r.Height,normal)
                        bevel r 2 2 (r.Width-4) 17 normal true
                        r.Rect(3,3,r.Width-6,15,0xb3b3b3)
                        let x, bg = center r.Width v - 15, face h d
                        bevel r x 3 30 15 bg false
                        fillBevel r (x+1) 4 14 13 bg false
                        fillBevel r (x+15) 4 14 13 bg false
                        ring r f)
    let mutable grab = None
    let key sym _ ctrl _ =
        let increment = if ctrl then max step (span/10.) else step
        match sym with
        | 0xff51u | 0xff52u -> nudge -1 increment; true
        | 0xff53u | 0xff54u -> nudge 1 increment; true
        | 0xff50u -> set minimum; true
        | 0xff57u -> set maximum; true
        | _ -> false
    let c = bind id e disabled key (fun () -> grab <- None)
    e.OnHover <- Some(fun inside -> hover.Value <- inside)
    e.OnPointer <- Some(fun k x y ->
        if k = Up then grab <- None
        elif not (disabled ()) then
            let w = int (Math.Round e.Size.W)
            match k with
            | Down when y >= 2. && y < 19. ->
                c.Focus()
                let offset = x - float (center w (value ()))
                if offset >= -15. && offset < 15. then grab <- Some offset
                else nudge (sign offset) step
            | Move ->
                match grab with
                | Some offset when travel w > 0 -> set (minimum + span*(x-offset-18.) / float (travel w))
                | _ -> ()
            | _ -> ())
    e.OnScroll <- Some(fun dy -> if dy <> 0. && not (disabled ()) then nudge (-sign dy) step)
    c

/// Draft text can be incomplete while editing. Only a valid in-range decimal
/// reaches the model. Return commits; Escape or leaving invalid text restores it.
type NumericInput = { Control: Control; Draft: Signal<string>; Valid: unit -> bool; Commit: unit -> bool }

let spinbox columns (minimum:decimal) maximum step (value:unit -> decimal) disabled changed =
    if minimum > maximum || step <= 0M then invalidArg "step" "Invalid numeric range or increment."
    let format (v:decimal) = v.ToString("0.############################",CultureInfo.InvariantCulture)
    let draft, focused, held = signal (format (value ())), signal false, signal 0
    effect (fun () -> draft.Value <- format (value ())) |> ignore
    let parse (s:string) =
        match Decimal.TryParse(s,NumberStyles.AllowLeadingSign ||| NumberStyles.AllowDecimalPoint,CultureInfo.InvariantCulture) with
        | true, n when n >= minimum && n <= maximum -> Some n
        | _ -> None
    let cancel () = draft.Value <- format (value ())
    let apply n =
        if n <> value () then changed n
        cancel ()
    let commit () =
        match parse (draft.Peek()) with
        | Some n when not (disabled ()) -> apply n; true
        | _ -> false
    let adjust dir =
        let n = parse (draft.Peek()) |> Option.defaultWith value
        // Saturate even at Decimal.MinValue / MaxValue, without overflowing.
        let next =
            if dir > 0 then if n > Decimal.MaxValue-step then maximum else min maximum (n+step)
            else if n < Decimal.MinValue+step then minimum else max minimum (n-step)
        apply next
    let key sym _ ctrl alt _ insert =
        if disabled () || ctrl || alt then false else
        match sym with
        | 0xff52u | 0xff97u -> adjust 1; true
        | 0xff54u | 0xff99u -> adjust -1; true
        | 0xff0du | 0xff8du -> commit () |> ignore; true
        | 0xff1bu -> cancel (); true
        | 0xffaeu -> insert "."; true
        | 0xffadu -> insert "-"; true
        | 0xffabu -> insert "+"; true
        | k when k >= 0xffb0u && k <= 0xffb9u -> insert (string (char (0x30u + k - 0xffb0u))); true
        | _ -> false
    let blur () = focused.Value <- false; held.Value <- 0; if not (commit ()) then cancel ()
    let field = entryWithKeys columns draft disabled key blur
    let edit = field.Control.Element
    let fieldPointer = edit.OnPointer.Value
    edit.OnPointer <- Some(fun k x y ->
        if not (disabled ()) then
            if k = Down then focused.Value <- true
            fieldPointer k x y)
    let focus () = if not (disabled ()) then field.Control.Focus(); focused.Value <- true
    edit.TabFocus <- edit.TabFocus |> Option.map (fun (id, _) ->
        id, fun () -> if disabled () then false else focus (); true)
    let buttonW = max 11 (zeroWidth+4)
    let gutterW = buttonW+2
    let gutter = surface (fun () -> gutterW, linespace+6)
                     (fun () -> disabled (), focused.Value, held.Value)
                     (fun r (d,f,p) ->
                        let w,h = r.Width,r.Height
                        let bg = if d then normal else 0xffffff
                        r.Rect(0,0,w,h,bg)
                        // Extend the entry's bevel/ring horizontally, not as a second frame.
                        bevel r -1 1 (w) (h-2) bg true
                        let edge = if f then 0 else normal
                        r.Rect(0,0,w,1,edge); r.Rect(0,h-1,w,1,edge); r.Rect(w-1,0,1,h,edge)
                        let half = (h-4)/2
                        for i = 0 to 1 do
                            let up = i = 0
                            let dir, y = if up then 1, 2 else -1, 2+half
                            fillBevel r 0 y buttonW half normal (dir=p)
                            let width = (buttonW-4) ||| 1
                            let height = min ((width+1)/2) (half-4)
                            if height > 0 then
                                let space = (half-4-height)/2
                                let offset = if dir=p then 1 else 0
                                let x = 2+offset
                                // XFillPolygon's integer scanlines include the left but not right edge.
                                let triangle top bottom lx mx rx tipUp =
                                    for yy = top to bottom-1 do
                                        let u = float (yy-top)/float (bottom-top)
                                        let a = if tipUp then 1.-u else u
                                        let edge v = int (ceil (float v + float (mx-v)*a))
                                        let l, rr = edge lx, edge rx
                                        r.Rect(l,yy,rr-l,1,ink d)
                                if up then
                                    let bottom = y+half-2-space-1+offset
                                    triangle (bottom-height) bottom x (x+width/2) (x+width) true
                                else
                                    let top = y+2+space+offset
                                    triangle top (top+height-1-offset) (x+1) (x+width/2) (x+width-1) false)
    gutter.OnPointer <- Some(fun k x y ->
        if k = Up then
            let dir = held.Peek()
            held.Value <- 0
            if dir <> 0 && not (disabled ()) then adjust dir
        elif k = Down && x >= 0. && x < float buttonW && y >= 2. && y < gutter.Size.H-2. && not (disabled ()) then
            held.Value <- if int y < 2+(int gutter.Size.H-4)/2 then 1 else -1)
    let root = Element()
    edit.Parent <- Some root; gutter.Parent <- Some root
    root.Children.Add edit; root.Children.Add gutter
    let prefW,prefH = Tk86Entry.measure columns
    root.LayoutFn <- fun root c ->
        root.Size <- BoxConstraints.constrain c { W = float (prefW+buttonW); H = float prefH }
        let g = min root.Size.W (float gutterW)
        edit.Layout(BoxConstraints.tightWH (min root.Size.W (root.Size.W-g+2.)) root.Size.H)
        gutter.Layout(BoxConstraints.tightWH g root.Size.H)
        gutter.X <- root.Size.W-g
    root.PaintFn <- fun _ x y -> edit.Paint(x,y) @ gutter.Paint(x,y)
    { Control = { Element = root; Focus = focus }
      Draft = draft
      Valid = fun () -> parse draft.Value |> Option.isSome
      Commit = commit }

let private rgbHex (rgb:int) = sprintf "#%06X" (rgb &&& 0xffffff)
let private parseHex (s:string) =
    if isNull s || s.Length <> 7 || s[0] <> '#' then None else
    match Int32.TryParse(s.AsSpan(1), NumberStyles.AllowHexSpecifier, CultureInfo.InvariantCulture) with
    | true, rgb -> Some rgb | _ -> None

/// Raised color-well trigger, also useful as a palette cell or with an external dialog.
let colorWell width height rgb disabled invoke =
    let id, held = Focus.newId (), signal false
    let e = surface (fun () -> width,height) (fun () -> rgb (), Focus.isFocused id, held.Value, disabled ())
                    (fun r (color, focus, down, d) ->
                        fillBevel r 1 1 (r.Width-2) (r.Height-2) (if d then normal else color) down
                        ring r focus)
    let mutable captured = false
    let release () = captured <- false; held.Value <- false
    let key sym _ _ _ =
        if sym = 0x20u || sym = 0xff0du || sym = 0xff8du then invoke (); true else false
    let c = bind id e disabled key release
    e.OnPointer <- Some(fun k x y ->
        let inside = x >= 0. && x < e.Size.W && y >= 0. && y < e.Size.H
        match k with
        | Down when not (disabled ()) -> c.Focus(); captured <- true; held.Value <- true
        | Move when captured -> held.Value <- inside
        | Up ->
            let fire = captured && inside && not (disabled ())
            release ()
            if fire then invoke ()
        | _ -> ())
    c

/// Click the swatch to edit a private draft. Palette and #RRGGBB entry share
/// that draft; only Apply or Return publishes the color, Cancel discards it.
let colorChooser rgb disabled changed =
    let open', draft = signal false, signal ""
    let close () = open'.Value <- false
    let beginEdit () =
        if open'.Peek() then close ()
        else
            draft.Value <- rgbHex (rgb ())
            open'.Value <- true
    let well = colorWell 48 22 rgb disabled beginEdit
    let accept () =
        match parseHex (draft.Peek()) with
        | Some color when not (disabled ()) -> close (); well.Focus(); changed color
        | _ -> ()
    let dismiss () = close (); well.Focus()
    let editor = show (fun () -> open'.Value && not (disabled ())) (fun () ->
        let key sym _ _ _ _ _ =
            match sym with 0xff0du | 0xff8du -> accept (); true | 0xff1bu -> dismiss (); true | _ -> false
        let hex = entryWithKeys 9 draft disabled key ignore
        let palette = [0x000000; 0xffffff; 0x806147; 0xc74848; 0xc98919; 0x4b864a; 0x397aaf; 0x8250a1]
        let samples =
            [ for c in palette ->
                (colorWell 22 19 (fun () -> c) disabled (fun () ->
                    draft.Value <- rgbHex c
                    hex.Control.Focus())).Element ]
        let text = surface (fun () -> 145,linespace+2) (fun () -> parseHex draft.Value) (fun r chosen ->
                            r.Rect(0,0,r.Width,r.Height,normal)
                            r.Text(1,ascent+1,(if chosen.IsSome then "Color (#RRGGBB)" else "Enter six hex digits"),(if chosen.IsSome then 0 else 0x9a2020)))
        let apply = button (fun () -> "Apply") (fun () -> disabled () || Option.isNone (parseHex draft.Value)) accept
        let cancel = button (fun () -> "Cancel") (fun () -> false) dismiss
        let preview = colorWell 32 20 (fun () -> parseHex draft.Value |> Option.defaultWith rgb) disabled (fun () -> hex.Control.Focus())
        let content = columnA MStart CStart 3. [text; rowA MStart CCenter 1. samples; rowA MStart CCenter 5. [hex.Control.Element;preview.Element;apply.Element;cancel.Element]]
        hex.Control.Focus()
        padding 4. content)
    effect (fun () -> if disabled () then close ()) |> ignore
    let root = column [well.Element;editor]
    let rec owns id (e:Element) =
        match e.TabFocus with
        | Some (focusId, _) when focusId = id -> true
        | _ -> e.Children.Exists(fun child -> owns id child)
    root.OnPreviewKeyDown <- Some(fun _ sym _ _ _ ->
        if sym = 0xff1bu && open'.Peek() && owns (Focus.currentId.Peek()) root then dismiss (); true
        else false)
    { Element = root; Focus = well.Focus }
