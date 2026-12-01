module Wisp.Layout

// Flutter-style retained render tree + constraint layout, wired to the Wisp.Reactive core.
//
//   - Components run ONCE to build a tree of `Element`s. Reactive props (e.g. `textf`) set up an
//     `effect` that mutates an element field and marks it dirty — the component never re-runs.
//   - Layout is Flutter's protocol: constraints down, sizes up, parent positions children.
//   - A change marks the element `NeedsLayout` and bubbles to the nearest RELAYOUT BOUNDARY (a node
//     whose size is fixed by its incoming constraints), so only that subtree re-lays-out — never the
//     whole tree. `layoutPassCount` makes this observable for tests.

open Rbt.Renderer
open Wisp.Reactive

// ── geometry ─────────────────────────────────────────────
type Size = { W: float; H: float }
type BoxConstraints = { MinW: float; MaxW: float; MinH: float; MaxH: float }

module BoxConstraints =
    let tight (s: Size) = { MinW = s.W; MaxW = s.W; MinH = s.H; MaxH = s.H }
    let tightWH w h = { MinW = w; MaxW = w; MinH = h; MaxH = h }
    let loose w h = { MinW = 0.0; MaxW = w; MinH = 0.0; MaxH = h }
    let isTight c = c.MinW = c.MaxW && c.MinH = c.MaxH
    let constrain c (s: Size) =
        { W = max c.MinW (min c.MaxW s.W); H = max c.MinH (min c.MaxH s.H) }

let internal rectPath (r: Rect) : PathSeg list =
    let x0, y0 = float r.Pos.X, float r.Pos.Y
    let x1, y1 = x0 + float r.Size.X, y0 + float r.Size.Y
    [ MoveTo(vec2 x0 y0); LineTo(vec2 x1 y0); LineTo(vec2 x1 y1); LineTo(vec2 x0 y1); Close ]

type PointerKind = Down | Up | Move

type MainAxis = MStart | MCenter | MEnd | MSpaceBetween
type CrossAxis = CStart | CCenter | CEnd | CStretch

// ── the retained element ─────────────────────────────────
type Element() =
    member val Parent: Element option = None with get, set
    /// Optional owner-specific repaint callback; inherited by descendants.
    member val OnInvalidate: (unit -> unit) option = None with get, set
    member val Children: ResizeArray<Element> = ResizeArray() with get
    member val X = 0.0 with get, set     // offset within parent
    member val Y = 0.0 with get, set
    member val Size = { W = 0.0; H = 0.0 } with get, set
    member val Flex = 0 with get, set     // >0 => Expanded child of a row/column
    member val NeedsLayout = true with get, set
    member val LastConstraints = { MinW = 0.0; MaxW = 0.0; MinH = 0.0; MaxH = 0.0 } with get, set
    member val SizedByParent = false with get, set
    /// Given constraints, set `Size`, lay out + position children.
    member val LayoutFn: Element -> BoxConstraints -> unit =
        (fun e c -> e.Size <- { W = c.MinW; H = c.MinH }) with get, set
    /// Emit draw commands; (x,y) is this element's absolute top-left.
    member val PaintFn: Element -> float -> float -> Cmd list = (fun _ _ _ -> []) with get, set
    member val OnPointer: (PointerKind -> float -> float -> unit) option = None with get, set
    member val OnContextMenu: (float -> float -> unit) option = None with get, set
    /// Window-local accelerators. Later-painted children get first refusal.
    member val OnPreviewKeyDown: (int -> uint32 -> bool -> bool -> bool -> bool) option = None with get, set
    member val BlocksPreviewBehind = false with get, set
    /// Focus id and a traversal action; returns false for a disabled control.
    member val TabFocus: (int * (unit -> bool)) option = None with get, set
    member val OnScroll: (float -> unit) option = None with get, set
    member val OnHover: (bool -> unit) option = None with get, set

    member this.IsBoundary = BoxConstraints.isTight this.LastConstraints || this.SizedByParent

    member this.Layout(c: BoxConstraints) =
        if this.NeedsLayout || c <> this.LastConstraints then
            this.LastConstraints <- c
            Scheduler.layoutPassCount <- Scheduler.layoutPassCount + 1
            this.LayoutFn this c
            this.NeedsLayout <- false

    /// Paint at the element's absolute origin (parent passes its own absolute origin).
    member this.Paint(parentAbsX: float, parentAbsY: float) : Cmd list =
        this.PaintFn this (parentAbsX + this.X) (parentAbsY + this.Y)

// ── scheduler: relayout boundaries + a dirty set ─────────
and Scheduler =
    static member val layoutPassCount = 0 with get, set
    static member val requestFrame: unit -> unit = ignore with get, set
    static member val Dirty: System.Collections.Generic.HashSet<Element> =
        System.Collections.Generic.HashSet<Element>() with get

/// Total `LayoutFn` invocations since reset — lets tests assert relayout is localized.
let layoutPasses () = Scheduler.layoutPassCount
let resetLayoutPasses () = Scheduler.layoutPassCount <- 0

/// Request paint from the nearest owning element, or the standalone host.
let rec requestPaint (e: Element) =
    match e.OnInvalidate, e.Parent with
    | Some invalidate, _ -> invalidate ()
    | None, Some parent -> requestPaint parent
    | None, None -> Scheduler.requestFrame ()

/// Forget dirty boundaries belonging to a subtree that is leaving its parent.
let rec private detach (e: Element) =
    Scheduler.Dirty.Remove e |> ignore
    for child in e.Children do detach child
    e.Parent <- None

/// Mark an element needing layout; bubble to the nearest relayout boundary (or root), schedule it.
let markNeedsLayout (e: Element) =
    let rec mark (node: Element) =
        if not node.NeedsLayout then
            node.NeedsLayout <- true
            if node.IsBoundary || node.Parent.IsNone then
                Scheduler.Dirty.Add node |> ignore
                requestPaint e
            else
                mark node.Parent.Value
    mark e

/// Re-lay-out all dirty boundaries (each with its cached constraints — stable for a boundary).
let flushLayout () =
    if Scheduler.Dirty.Count > 0 then
        let nodes = Array.ofSeq Scheduler.Dirty
        Scheduler.Dirty.Clear()
        for n in nodes do
            if n.NeedsLayout then n.Layout n.LastConstraints

/// Raw focus target for high-throughput widgets such as terminals and editors.
type IRawInputSink =
    abstract KeyDown: keycode:int * keysym:uint32 * shift:bool * ctrl:bool * alt:bool -> bool
    abstract KeyUp: keycode:int * keysym:uint32 * shift:bool * ctrl:bool * alt:bool -> unit
    abstract TextInput: string -> unit
    abstract Blur: unit -> unit

/// Raw sinks that consume physical key events instead of compositor IME commits.
type IPhysicalKeySink =
    inherit IRawInputSink

type FocusBinding =
    | TextBinding of Signal<string> * (string -> bool -> bool)
    | RawBinding of IRawInputSink

module Focus =
    let currentId = signal 0
    let mutable binding: FocusBinding option = None
    let mutable private nextId = 0
    let newId () = nextId <- nextId + 1; nextId
    let focus (id: int) (v: Signal<string>) (onKey: string -> bool -> bool) =
        binding <- Some(TextBinding(v, onKey))
        currentId.Value <- id
    let focusRaw (id: int) (sink: IRawInputSink) =
        match binding with Some(RawBinding old) when not (obj.ReferenceEquals(old, sink)) -> old.Blur() | _ -> ()
        binding <- Some(RawBinding sink)
        currentId.Value <- id
    let blur () =
        match binding with Some(RawBinding sink) -> sink.Blur() | _ -> ()
        binding <- None
        currentId.Value <- 0
    let isFocused (id: int) = currentId.Value = id

// ── fonts ────────────────────────────────────────────────
module Font =
    let private cache = System.Collections.Generic.Dictionary<string, Text.FontData>()
    let load path =
        match cache.TryGetValue path with
        | true, f -> f
        | _ -> let f = Text.loadFontFile path in cache.[path] <- f; f
    let regular () = load "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
    let bold () = load "/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"

// ── element construction helper ──────────────────────────
let private mk (children: Element list) layoutFn paintFn : Element =
    let e = Element()
    for c in children do
        c.Parent <- Some e
        e.Children.Add c
    e.LayoutFn <- layoutFn
    e.PaintFn <- paintFn
    e

// ── leaves ───────────────────────────────────────────────
/// A fixed-size custom canvas; `draw x y w h` returns commands at the element's absolute rect.
let canvas (w: float) (h: float) (draw: float -> float -> float -> float -> Cmd list) : Element =
    mk [] (fun e c -> e.Size <- BoxConstraints.constrain c { W = w; H = h })
          (fun e x y -> draw x y e.Size.W e.Size.H)

/// A canvas that fills its incoming constraints; `draw x y w h` gets the absolute rect.
let canvasFill (draw: float -> float -> float -> float -> Cmd list) : Element =
    mk [] (fun e c -> e.Size <- { W = c.MaxW; H = c.MaxH })
          (fun e x y -> draw x y e.Size.W e.Size.H)

/// A fixed-size canvas whose `draw` works in LOCAL coordinates (origin 0,0) — the commands are
/// translated to the element's position for you. This is the idiom for icons and page content
/// authored at the origin (vs `canvas`, which hands you absolute coords).
let canvasAt (w: float) (h: float) (draw: unit -> Cmd list) : Element =
    canvas w h (fun x y _ _ -> [ Group(Matrix3x2.translate x y, 1.0, draw ()) ])

/// A zero-size, no-op element (placeholder).
let empty : Element = mk [] (fun e _ -> e.Size <- { W = 0.0; H = 0.0 }) (fun _ _ _ -> [])

/// A solid rectangle filling its incoming constraints.
let fill (color: Color) : Element =
    mk [] (fun e c -> e.Size <- { W = c.MaxW; H = c.MaxH })
          (fun e x y -> [ FillRect(rect x y e.Size.W e.Size.H, color) ])

/// A fixed-thickness horizontal rule that fills the available width (use in a column).
let hrule (thickness: float) (color: Color) : Element =
    mk [] (fun e c -> e.Size <- { W = c.MaxW; H = thickness })
          (fun e x y -> [ FillRect(rect x y e.Size.W thickness, color) ])
/// A fixed-thickness vertical rule that fills the available height (use in a row).
let vrule (thickness: float) (color: Color) : Element =
    mk [] (fun e c -> e.Size <- { W = thickness; H = c.MaxH })
          (fun e x y -> [ FillRect(rect x y thickness e.Size.H, color) ])

let private lineH (size: float) =
    let f = Font.regular () in Text.ascender f size - Text.descender f size

/// Reactive text: re-measures + repaints only when the thunk's signals change.
let textf (size: float) (color: Color) (bold: bool) (f: unit -> string) : Element =
    let str = ref ""
    let e = Element()
    let fontOf () = if bold then Font.bold () else Font.regular ()
    e.LayoutFn <- fun e c ->
        let fo = fontOf ()
        e.Size <- BoxConstraints.constrain c { W = Text.measureWidth fo size str.Value; H = lineH size }
    e.PaintFn <- fun e x y ->
        let fo = fontOf ()
        [ DrawGlyphs(vec2 x (y + Text.ascender fo size), Text.layout fo size str.Value, Solid color) ]
    effect (fun () ->
        let s = f ()
        if s <> str.Value then
            str.Value <- s
            markNeedsLayout e)
    |> ignore
    e

let text (size: float) (color: Color) (s: string) : Element = textf size color false (fun () -> s)
let textBold (size: float) (color: Color) (s: string) : Element = textf size color true (fun () -> s)

// ── single-child wrappers ────────────────────────────────
let sizedBox (w: float) (h: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout(BoxConstraints.tightWH w h)
            child.X <- 0.0; child.Y <- 0.0
            e.Size <- BoxConstraints.constrain c { W = w; H = h })
        (fun e x y -> child.Paint(x, y))


let padding (p: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            let inner = { MinW = max 0.0 (c.MinW - 2.0 * p); MaxW = max 0.0 (c.MaxW - 2.0 * p)
                          MinH = max 0.0 (c.MinH - 2.0 * p); MaxH = max 0.0 (c.MaxH - 2.0 * p) }
            child.Layout inner
            child.X <- p; child.Y <- p
            e.Size <- BoxConstraints.constrain c { W = child.Size.W + 2.0 * p; H = child.Size.H + 2.0 * p })
        (fun e x y -> child.Paint(x, y))

/// Asymmetric padding (horizontal `px`, vertical `py`).
let padXY (px: float) (py: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            let inner = { MinW = max 0.0 (c.MinW - 2.0 * px); MaxW = max 0.0 (c.MaxW - 2.0 * px)
                          MinH = max 0.0 (c.MinH - 2.0 * py); MaxH = max 0.0 (c.MaxH - 2.0 * py) }
            child.Layout inner
            child.X <- px; child.Y <- py
            e.Size <- BoxConstraints.constrain c { W = child.Size.W + 2.0 * px; H = child.Size.H + 2.0 * py })
        (fun e x y -> child.Paint(x, y))

let center (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout(BoxConstraints.loose c.MaxW c.MaxH)
            e.Size <- { W = c.MaxW; H = c.MaxH }
            child.X <- (e.Size.W - child.Size.W) / 2.0
            child.Y <- (e.Size.H - child.Size.H) / 2.0)
        (fun e x y -> child.Paint(x, y))

/// Fills the incoming constraints and paints a background; child laid out loose at top-left.
let filledBox (bg: Color) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            e.Size <- { W = c.MaxW; H = c.MaxH }
            child.Layout(BoxConstraints.loose c.MaxW c.MaxH); child.X <- 0.0; child.Y <- 0.0)
        (fun e x y -> FillRect(rect x y e.Size.W e.Size.H, bg) :: child.Paint(x, y))

/// Fixed width, fills the available height (for side panels / rails).
let widthBox (w: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout { MinW = w; MaxW = w; MinH = 0.0; MaxH = c.MaxH }
            child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = w; H = c.MaxH })
        (fun e x y -> child.Paint(x, y))

/// Fixed width, sizes HEIGHT to content (for cards/dialogs/panels that must not stretch to the
/// full overlay width). The child is laid out at a tight width `w`.
let fixedWidth (w: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout { MinW = w; MaxW = w; MinH = 0.0; MaxH = c.MaxH }
            child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = w; H = child.Size.H })
        (fun e x y -> child.Paint(x, y))

/// Fixed height, fills the available width (for menu / status bars).
let heightBox (h: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout { MinW = 0.0; MaxW = c.MaxW; MinH = h; MaxH = h }
            child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = c.MaxW; H = h })
        (fun e x y -> child.Paint(x, y))

/// Fixed height, sizes width to content.
let fixedHeight (h: float) (child: Element) : Element =
    mk [ child ]
        (fun e c ->
            child.Layout { MinW = 0.0; MaxW = c.MaxW; MinH = h; MaxH = h }
            child.X <- 0.0; child.Y <- 0.0; e.Size <- { W = child.Size.W; H = h })
        (fun e x y -> child.Paint(x, y))

/// Reports the laid-out size to `cb` whenever it changes (a size probe — e.g. to drive fit-to-width
/// from the viewport size). The callback must not subscribe reactively (it runs during layout).
let onResize (cb: float -> float -> unit) (child: Element) : Element =
    let last = ref (-1.0, -1.0)
    mk [ child ]
        (fun e c ->
            child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size
            if last.Value <> (e.Size.W, e.Size.H) then last.Value <- (e.Size.W, e.Size.H); cb e.Size.W e.Size.H)
        (fun e x y -> child.Paint(x, y))

/// Paint a background colour behind a child (sizes to the child).
let background (color: Color) (child: Element) : Element =
    mk [ child ]
        (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
        (fun e x y -> FillRect(rect x y e.Size.W e.Size.H, color) :: child.Paint(x, y))

/// Like `background` but the colour is read from a thunk at paint time (for reactive highlights in
/// reused list rows, whose captured values would otherwise go stale).
let backgroundf (colorThunk: unit -> Color) (child: Element) : Element =
    mk [ child ]
        (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
        (fun e x y -> FillRect(rect x y e.Size.W e.Size.H, colorThunk ()) :: child.Paint(x, y))

let roundedBackground (radius: float) (color: Color) (child: Element) : Element =
    mk [ child ]
        (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
        (fun e x y -> FillRoundedRect(rect x y e.Size.W e.Size.H, radius * 1.0<px>, color) :: child.Paint(x, y))

/// Reactive rounded background (colour read from a thunk at paint time) — for press/hover states.
let roundedBackgroundf (radius: float) (colorThunk: unit -> Color) (child: Element) : Element =
    mk [ child ]
        (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
        (fun e x y -> FillRoundedRect(rect x y e.Size.W e.Size.H, radius * 1.0<px>, colorThunk ()) :: child.Paint(x, y))

/// Expanded: take a `flex` share of the remaining main-axis space in a row/column.
let expanded (flex: int) (child: Element) : Element = child.Flex <- max 1 flex; child

let clickable (onClick: unit -> unit) (child: Element) : Element =
    let e =
        mk [ child ]
            (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
            (fun e x y -> child.Paint(x, y))
    e.OnPointer <- Some(fun kind _ _ -> match kind with Down -> onClick () | _ -> ())
    e

let hoverable (onHover: bool -> unit) (child: Element) : Element =
    let e =
        mk [ child ]
            (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
            (fun e x y -> child.Paint(x, y))
    e.OnHover <- Some onHover
    e

let pointerRegion (handler: PointerKind -> float -> float -> unit) (child: Element) : Element =
    let e =
        mk [ child ]
            (fun e c -> child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size)
            (fun e x y -> child.Paint(x, y))
    e.OnPointer <- Some handler
    e

// ── flex containers (column = vertical main axis, row = horizontal) ──
let columnA (main: MainAxis) (cross: CrossAxis) (gap: float) (children: Element list) : Element =
    mk children
        (fun e c ->
            let kids = e.Children
            let n = kids.Count
            let mutable totalFlex = 0
            for ch in kids do
                if ch.Flex > 0 then totalFlex <- totalFlex + ch.Flex
                else
                    let cw = if cross = CStretch then c.MaxW else 0.0
                    ch.Layout { MinW = cw; MaxW = c.MaxW; MinH = 0.0; MaxH = c.MaxH }
            let gaps = if n > 1 then gap * float (n - 1) else 0.0
            let nonFlexMain = (kids |> Seq.sumBy (fun ch -> if ch.Flex > 0 then 0.0 else ch.Size.H)) + gaps
            let avail = max 0.0 (c.MaxH - nonFlexMain)
            for ch in kids do
                if ch.Flex > 0 then
                    let share = if totalFlex > 0 then avail * float ch.Flex / float totalFlex else 0.0
                    let cw = if cross = CStretch then c.MaxW else 0.0
                    ch.Layout { MinW = cw; MaxW = c.MaxW; MinH = share; MaxH = share }
            let contentMain = (kids |> Seq.sumBy (fun ch -> ch.Size.H)) + gaps
            let crossSize = if cross = CStretch then c.MaxW else (kids |> Seq.fold (fun m ch -> max m ch.Size.W) 0.0)
            let mainSize = if totalFlex > 0 then c.MaxH else min contentMain c.MaxH
            e.Size <- BoxConstraints.constrain c { W = crossSize; H = mainSize }
            let free = max 0.0 (e.Size.H - contentMain)
            let start, between =
                match main with
                | MStart -> 0.0, gap
                | MCenter -> free / 2.0, gap
                | MEnd -> free, gap
                | MSpaceBetween -> 0.0, (if n > 1 then gap + free / float (n - 1) else gap)
            let mutable cur = start
            for ch in kids do
                ch.Y <- cur
                ch.X <- (match cross with
                         | CStart | CStretch -> 0.0
                         | CCenter -> (e.Size.W - ch.Size.W) / 2.0
                         | CEnd -> e.Size.W - ch.Size.W)
                cur <- cur + ch.Size.H + between)
        (fun e x y -> e.Children |> Seq.collect (fun ch -> ch.Paint(x, y)) |> List.ofSeq)

let rowA (main: MainAxis) (cross: CrossAxis) (gap: float) (children: Element list) : Element =
    mk children
        (fun e c ->
            let kids = e.Children
            let n = kids.Count
            let mutable totalFlex = 0
            for ch in kids do
                if ch.Flex > 0 then totalFlex <- totalFlex + ch.Flex
                else
                    let chh = if cross = CStretch then c.MaxH else 0.0
                    ch.Layout { MinW = 0.0; MaxW = c.MaxW; MinH = chh; MaxH = c.MaxH }
            let gaps = if n > 1 then gap * float (n - 1) else 0.0
            let nonFlexMain = (kids |> Seq.sumBy (fun ch -> if ch.Flex > 0 then 0.0 else ch.Size.W)) + gaps
            let avail = max 0.0 (c.MaxW - nonFlexMain)
            for ch in kids do
                if ch.Flex > 0 then
                    let share = if totalFlex > 0 then avail * float ch.Flex / float totalFlex else 0.0
                    let chh = if cross = CStretch then c.MaxH else 0.0
                    ch.Layout { MinW = share; MaxW = share; MinH = chh; MaxH = c.MaxH }
            let contentMain = (kids |> Seq.sumBy (fun ch -> ch.Size.W)) + gaps
            let crossSize = if cross = CStretch then c.MaxH else (kids |> Seq.fold (fun m ch -> max m ch.Size.H) 0.0)
            let mainSize = if totalFlex > 0 then c.MaxW else min contentMain c.MaxW
            e.Size <- BoxConstraints.constrain c { W = mainSize; H = crossSize }
            let free = max 0.0 (e.Size.W - contentMain)
            let start, between =
                match main with
                | MStart -> 0.0, gap
                | MCenter -> free / 2.0, gap
                | MEnd -> free, gap
                | MSpaceBetween -> 0.0, (if n > 1 then gap + free / float (n - 1) else gap)
            let mutable cur = start
            for ch in kids do
                ch.X <- cur
                ch.Y <- (match cross with
                         | CStart | CStretch -> 0.0
                         | CCenter -> (e.Size.H - ch.Size.H) / 2.0
                         | CEnd -> e.Size.H - ch.Size.H)
                cur <- cur + ch.Size.W + between)
        (fun e x y -> e.Children |> Seq.collect (fun ch -> ch.Paint(x, y)) |> List.ofSeq)

let column children = columnA MStart CStart 0.0 children
let row children = rowA MStart CStart 0.0 children

/// Stack: children share the box; size = the box's max constraints; later children paint on top.
let stack (children: Element list) : Element =
    mk children
        (fun e c ->
            e.Size <- { W = c.MaxW; H = c.MaxH }
            for ch in e.Children do
                ch.Layout(BoxConstraints.loose c.MaxW c.MaxH)
                ch.X <- 0.0; ch.Y <- 0.0)
        (fun e x y -> e.Children |> Seq.collect (fun ch -> ch.Paint(x, y)) |> List.ofSeq)

/// Posts one root-level overlay at a time. Placement receives the anchor and popup
/// sizes and returns the popup origin relative to the anchor; the host clamps it
/// to the viewport. Content is laid out loosely against the viewport before placement.
type AnchoredOverlays =
    { Post: Element -> Element -> (Size -> Size -> struct (float * float)) -> (unit -> unit) -> unit
      /// Match the anchor's width. Open below if it fits, otherwise above or in the larger space.
      PostBelow: Element -> Element -> (unit -> unit) -> unit
      Dismiss: Element -> unit
      /// Translate coordinates captured by the anchor into the active popup.
      PopupPoint: Element -> float -> float -> struct (float * float) voption }

type private OverlayPlacement =
    | Offset of (Size -> Size -> struct (float * float))
    | BelowAnchor

/// A finite viewport with a topmost paint and input layer. A press outside the
/// active overlay is consumed and dismisses it without activating the page behind it.
let anchoredOverlayHost (build: AnchoredOverlays -> Element) : Element =
    let root, layer = Element(), Element()
    let mutable active = ValueNone
    let rec locate (e: Element) x y =
        if obj.ReferenceEquals(e, root) then ValueSome(struct (x,y))
        else
            match e.Parent with
            | Some p -> locate p (x+e.X) (y+e.Y)
            | None -> ValueNone
    let dismiss () =
        match active with
        | ValueSome(struct (_, (popup: Element), _, onDismiss)) ->
            active <- ValueNone
            layer.Children.Clear()
            popup.Parent <- None
            layer.Layout(BoxConstraints.tightWH 0. 0.)
            onDismiss ()
            requestPaint root
        | ValueNone -> ()
    let position () =
        match active with
        | ValueSome(struct (anchor: Element, popup: Element, place, _)) ->
            let w,h = root.Size.W, root.Size.H
            match locate anchor 0. 0. with
            | ValueSome(struct (x,y)) when anchor.Size.W > 0. && anchor.Size.H > 0. &&
                                          x < w && y < h && x+anchor.Size.W > 0. && y+anchor.Size.H > 0. ->
                if layer.Size <> root.Size then layer.Layout(BoxConstraints.tight root.Size)
                let struct (dx,dy) =
                    match place with
                    | Offset offset ->
                        popup.Layout(BoxConstraints.loose w h)
                        offset anchor.Size popup.Size
                    | BelowAnchor ->
                        let below = max 0. (floor (h-y-anchor.Size.H))
                        let above = max 0. (floor y)
                        let width = min (floor w) (round anchor.Size.W)
                        popup.Layout { BoxConstraints.loose width (max below above) with MinW = width }
                        struct (0., if popup.Size.H <= below then anchor.Size.H else -popup.Size.H)
                popup.X <- max 0. (min (floor (w-popup.Size.W)) (round (x+dx)))
                popup.Y <- max 0. (min (floor (h-popup.Size.H)) (round (y+dy)))
            | _ -> dismiss ()
        | ValueNone -> ()
    let post anchor (popup: Element) place onDismiss =
        dismiss ()
        active <- ValueSome(struct (anchor, popup, place, onDismiss))
        popup.Parent <- Some layer
        layer.Children.Add popup
        position ()
        requestPaint root
    let controller =
        { Post = fun anchor popup place onDismiss -> post anchor popup (Offset place) onDismiss
          PostBelow = fun anchor popup onDismiss -> post anchor popup BelowAnchor onDismiss
          Dismiss = fun anchor ->
              match active with
              | ValueSome(struct (current, _, _, _)) when obj.ReferenceEquals(anchor, current) -> dismiss ()
              | _ -> ()
          PopupPoint = fun anchor x y ->
              match active with
              | ValueSome(struct (current, popup, _, _)) when obj.ReferenceEquals(anchor, current) ->
                  match locate anchor 0. 0. with
                  | ValueSome(struct (ax,ay)) -> ValueSome(struct (ax+x-popup.X, ay+y-popup.Y))
                  | ValueNone -> ValueNone
              | _ -> ValueNone }
    let client = build controller
    for child in [client; layer] do
        child.Parent <- Some root
        root.Children.Add child
    layer.OnPointer <- Some(fun kind _ _ -> if kind = Down then dismiss ())
    layer.OnContextMenu <- Some(fun _ _ -> dismiss ())
    layer.OnHover <- Some ignore
    layer.OnScroll <- Some ignore
    root.LayoutFn <- fun e c ->
        e.Size <- { W = c.MaxW; H = c.MaxH }
        client.X <- 0.; client.Y <- 0.
        client.Layout(BoxConstraints.tight e.Size)
        position ()
    root.PaintFn <- fun _ x y ->
        let body = client.Paint(x,y)
        // A scroll viewport may move the anchor while painting the page.
        position ()
        match active with
        | ValueSome(struct (_, popup, _, _)) -> body @ popup.Paint(x,y)
        | ValueNone -> body
    onCleanup dismiss
    root

// ── input hit-testing ────────────────────────────────────
let rec private hitRec accepts (e: Element) (ax: float) (ay: float) (px: float) (py: float)
                       (acc: (Element * float * float) option) =
    let mutable best = acc
    if px >= ax && px < ax + e.Size.W && py >= ay && py < ay + e.Size.H then
        if accepts e then best <- Some(e, px - ax, py - ay)
        for ch in e.Children do
            best <- hitRec accepts ch (ax + ch.X) (ay + ch.Y) px py best
    best

/// Deepest element with a pointer handler under (px,py), with point local to that element.
let hitTest (root: Element) (px: float) (py: float) : (Element * float * float) option =
    hitRec (fun e -> e.OnPointer.IsSome) root root.X root.Y px py None

/// Bubble from the topmost input target; a popup must not open a menu behind itself.
let dispatchContextMenu (root: Element) px py =
    let rec bubble (e: Element) x y =
        match e.OnContextMenu, e.Parent with
        | Some f, _ -> f x y
        | None, Some p -> bubble p (x + e.X) (y + e.Y)
        | None, None -> ()
    match hitRec (fun e -> e.OnContextMenu.IsSome || e.OnPointer.IsSome) root root.X root.Y px py None with
    | Some(e,x,y) -> bubble e x y
    | None -> ()

let rec private hoverRec (e: Element) (ax: float) (ay: float) (px: float) (py: float) (acc: (bool -> unit) option) =
    let mutable best = acc
    if px >= ax && px < ax + e.Size.W && py >= ay && py < ay + e.Size.H then
        if e.OnHover.IsSome then best <- e.OnHover
        for ch in e.Children do best <- hoverRec ch (ax + ch.X) (ay + ch.Y) px py best
    best

/// Deepest hover handler under (px,py).
let hoverTest (root: Element) (px: float) (py: float) : (bool -> unit) option =
    hoverRec root root.X root.Y px py None

let rec private scrollRec (e: Element) (ax: float) (ay: float) (px: float) (py: float) (acc: Element option) =
    let mutable best = acc
    if px >= ax && px < ax + e.Size.W && py >= ay && py < ay + e.Size.H then
        if e.OnScroll.IsSome then best <- Some e
        for ch in e.Children do best <- scrollRec ch (ax + ch.X) (ay + ch.Y) px py best
    best

/// Deepest element with a scroll handler under (px,py).
let scrollHitTest (root: Element) (px: float) (py: float) : Element option =
    scrollRec root root.X root.Y px py None

// ── reactive control flow (reconcilers) ──────────────────
/// A vertical list whose children track a reactive collection. Each item is rendered in its own
/// detached owner scope (so its effects dispose when the item leaves). Keyed by `key` for reuse.
let forEachCol (gap: float) (cross: CrossAxis) (items: unit -> 'a list) (key: 'a -> 'k)
               (render: 'a -> Element) : Element =
    let container = columnA MStart cross gap []
    let current = System.Collections.Generic.Dictionary<'k, Element * (unit -> unit)>()
    createRoot (fun _ ->
        onCleanup (fun () -> for e, dispose in current.Values do detach e; dispose ())
        effect (fun () ->
            let list = items ()
            let live = System.Collections.Generic.HashSet<'k>(list |> List.map key)
            for k in [ for kv in current -> kv.Key ] do
                if not (live.Contains k) then
                    let e, dispose = current.[k]
                    detach e
                    dispose ()
                    current.Remove k |> ignore
            let kids = ResizeArray<Element>()
            for item in list do
                let k = key item
                let el =
                    match current.TryGetValue k with
                    | true, (e, _) -> e
                    | _ ->
                        let mutable e = Unchecked.defaultof<Element>
                        let d = createDetachedRoot (fun dispose -> e <- render item; dispose)
                        current.[k] <- (e, d)
                        e
                kids.Add el
            container.Children.Clear()
            for el in kids do el.Parent <- Some container; container.Children.Add el
            markNeedsLayout container)
        |> ignore)
    |> ignore
    container

/// Conditionally render a child (built lazily in its own scope when the condition is true).
let show (cond: unit -> bool) (render: unit -> Element) : Element =
    let container =
        mk [] (fun e c ->
                  if e.Children.Count > 0 then
                      let ch = e.Children.[0]
                      ch.Layout c; ch.X <- 0.0; ch.Y <- 0.0; e.Size <- ch.Size
                  else e.Size <- { W = c.MinW; H = c.MinH })
              (fun e x y -> e.Children |> Seq.collect (fun ch -> ch.Paint(x, y)) |> List.ofSeq)
    let mutable child: (Element * (unit -> unit)) option = None
    createRoot (fun _ ->
        onCleanup (fun () -> match child with Some(e, d) -> detach e; d () | None -> ())
        effect (fun () ->
            match cond (), child with
            | true, None ->
                let mutable e = Unchecked.defaultof<Element>
                let d = createDetachedRoot (fun dispose -> e <- render (); dispose)
                e.Parent <- Some container
                container.Children.Add e
                child <- Some(e, d)
                markNeedsLayout container
            | false, Some(e, d) ->
                detach e; d (); container.Children.Clear(); child <- None
                markNeedsLayout container
            | _ -> ())
        |> ignore)
    |> ignore
    container

/// Render exactly one keyed child from a reactive value. Replaces and disposes the
/// subtree only when the key changes; ordinary signal updates stay inside that subtree.
let switchBy (value: unit -> 'a) (key: 'a -> 'k) (render: 'a -> Element) : Element =
    let container =
        mk [] (fun e c ->
                  if e.Children.Count > 0 then
                      let child = e.Children.[0]
                      child.Layout c; child.X <- 0.0; child.Y <- 0.0; e.Size <- child.Size
                  else e.Size <- { W = c.MinW; H = c.MinH })
              (fun e x y -> e.Children |> Seq.collect (fun child -> child.Paint(x, y)) |> List.ofSeq)
    let mutable current: ('k * Element * (unit -> unit)) option = None
    createRoot (fun _ ->
        onCleanup (fun () -> match current with Some(_, e, dispose) -> detach e; dispose () | None -> ())
        effect (fun () ->
            let item = value ()
            let itemKey = key item
            match current with
            | Some(existing, _, _) when System.Collections.Generic.EqualityComparer<'k>.Default.Equals(existing, itemKey) -> ()
            | previous ->
                match previous with Some(_, e, dispose) -> detach e; dispose () | None -> ()
                container.Children.Clear()
                let mutable child = Unchecked.defaultof<Element>
                let dispose = createDetachedRoot (fun stop -> child <- render item; stop)
                child.Parent <- Some container
                container.Children.Add child
                current <- Some(itemKey, child, dispose)
                markNeedsLayout container)
        |> ignore)
    |> ignore
    container

/// Position a child at (dx,dy) within an element that fills its constraints (for overlays/popovers).
let offset (dx: float) (dy: float) (child: Element) : Element =
    mk [ child ]
        (fun e c -> child.Layout(BoxConstraints.loose c.MaxW c.MaxH); child.X <- dx; child.Y <- dy; e.Size <- { W = c.MaxW; H = c.MaxH })
        (fun e x y -> child.Paint(x, y))

/// Rebuild a single child whenever `key`'s tracked signals change (a keyed swap — unlike `show`,
/// which only reacts to a true/false toggle). Each build runs in its own owner scope.
let dyn (key: unit -> 'k) (render: unit -> Element) : Element =
    let container =
        mk [] (fun e c ->
                  if e.Children.Count > 0 then
                      let ch = e.Children.[0] in ch.Layout c; ch.X <- 0.0; ch.Y <- 0.0; e.Size <- ch.Size
                  else e.Size <- { W = c.MinW; H = c.MinH })
              (fun e x y -> e.Children |> Seq.collect (fun ch -> ch.Paint(x, y)) |> List.ofSeq)
    let mutable cur: (unit -> unit) option = None
    createRoot (fun _ ->
        onCleanup (fun () ->
            for e in container.Children do detach e
            match cur with Some d -> d () | None -> ())
        effect (fun () ->
            key () |> ignore                       // subscribe to the key's signals
            (match cur with Some d -> d () | None -> ())
            for e in container.Children do detach e
            container.Children.Clear()
            let mutable e = Unchecked.defaultof<Element>
            let d = createDetachedRoot (fun disp -> e <- render (); disp)
            e.Parent <- Some container
            container.Children.Add e
            cur <- Some d
            markNeedsLayout container)
        |> ignore)
    |> ignore
    container

/// A 2-axis scroll viewport: fills its constraints, measures the child at its natural size, and
/// clips + offsets by (scrollX, scrollY). Centres the child on an axis where it's smaller than the
/// viewport (so a page sits top-centre); the wheel scrolls vertically.
let scrollArea (scrollX: Signal<float>) (scrollY: Signal<float>) (child: Element) : Element =
    let e =
        mk [ child ]
            (fun e c -> child.Layout { MinW = 0.0; MaxW = 1.0e7; MinH = 0.0; MaxH = 1.0e7 }; e.Size <- { W = c.MaxW; H = c.MaxH })
            (fun e x y ->
                let ch = e.Children.[0]
                let vw, vh = e.Size.W, e.Size.H
                let offX = if ch.Size.W <= vw then (vw - ch.Size.W) / 2.0 else -(max 0.0 (min (ch.Size.W - vw) (scrollX.Peek())))
                let offY = if ch.Size.H <= vh then 0.0 else -(max 0.0 (min (ch.Size.H - vh) (scrollY.Peek())))
                ch.X <- offX; ch.Y <- offY
                [ Cmd.Clip(rectPath (rect x y vw vh), NonZero, ch.Paint(x, y)) ])
    e.SizedByParent <- true
    e.OnScroll <- Some(fun dy -> scrollY.Value <- max 0.0 (scrollY.Peek() - dy); markNeedsLayout e)
    e

/// A vertical scroll viewport: fills its constraints, lays the child out tall, clips + offsets.
let scrollView (scrollY: Signal<float>) (child: Element) : Element =
    let e =
        mk [ child ]
            (fun e c ->
                child.Layout { MinW = c.MaxW; MaxW = c.MaxW; MinH = 0.0; MaxH = 1.0e7 }
                child.X <- 0.0
                e.Size <- { W = c.MaxW; H = c.MaxH })
            (fun e x y ->
                let maxScroll = max 0.0 (e.Children.[0].Size.H - e.Size.H)
                let sy = max 0.0 (min maxScroll (scrollY.Peek()))
                e.Children.[0].Y <- -sy
                [ Cmd.Clip(rectPath (rect x y e.Size.W e.Size.H), NonZero, e.Children.[0].Paint(x, y)) ])
    e.SizedByParent <- true
    e.OnScroll <- Some(fun dy -> scrollY.Value <- max 0.0 (scrollY.Peek() - dy); markNeedsLayout e)
    e
