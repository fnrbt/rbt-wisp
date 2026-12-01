module FormsParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Forms

let private options =
    [| { Value = "A4"; Label = "A4"; Enabled = true }
       { Value = "Letter"; Label = "Letter"; Enabled = true }
       { Value = "Legal"; Label = "Legal"; Enabled = true } |]

let private raw () =
    match Focus.binding with
    | Some(RawBinding sink) -> sink
    | _ -> failwith "Form control did not acquire focus"
let private key sym ctrl = (raw ()).KeyDown(0,sym,false,ctrl,false) |> ignore

// The face belongs to the form layout; the posted window belongs to its viewport.
let private optionScene columns choices value disabled changed arrange =
    let mutable face = Unchecked.defaultof<Wisp.Tk86Controls.Control>
    let root = anchoredOverlayHost (fun overlays ->
        face <- select overlays columns choices value disabled changed
        arrange face.Element)
    root, face

let private popupBounds (root: Element) =
    match List.last (root.Paint(0.,0.)) with
    | Blit(f, p, _) -> int p.X, int p.Y, f.W, f.H
    | _ -> failwith "Expected the posted option window in front of the form"

let control kind disabled selected : Wisp.Tk86Controls.Control =
    match kind with
    | "forms-radio" ->
        let s = signal (if selected then "landscape" else "portrait")
        radio (fun () -> "Landscape") "landscape" (fun () -> s.Value) disabled (fun v -> s.Value <- v)
    | "forms-select" ->
        let s = signal "Letter"
        let arrange e = padding 40. (columnA MStart CStart 0. [e])
        let root, face = optionScene 10 (fun () -> options) (fun () -> s.Value) disabled (fun v -> s.Value <- v) arrange
        if not selected then face
        else
            root.Layout(BoxConstraints.tightWH 240. 140.)
            face.Focus(); key 0xff54u false
            flushLayout ()
            let px, py, w, h = popupBounds root
            { face with Element = canvas (float w) (float h) (fun x y _ _ -> root.Paint(x-float px,y-float py)) }
    | "forms-spin" ->
        let s = signal 12M
        let c = (spinbox 5 1M 99M 1M (fun () -> s.Value) disabled (fun v -> s.Value <- v)).Control
        if selected then
            let e = c.Element
            e.Layout(BoxConstraints.loose 540. 420.)
            match hitTest e (e.Size.W-6.) 6. with
            | Some(target,lx,ly) -> target.OnPointer.Value Down lx ly
            | None -> failwith "Spinbox gutter was not laid out"
        c
    | "forms-scale" ->
        let s = signal (if selected then 100. else 25.)
        scale 150 0. 100. 1. (fun () -> s.Value) disabled (fun v -> s.Value <- v)
    | "forms-color" -> colorWell 48 22 (fun () -> 0x397aaf) disabled ignore
    | _ -> invalidArg "kind" kind

let private typeText value = key 0x61u true; (raw ()).TextInput value
let private check condition message = if not condition then failwith message
let private layout (e:Element) = e.Layout(BoxConstraints.loose 540. 420.); flushLayout ()
let private pointer (e:Element) kind x y =
    match hitTest e x y with
    | Some(target,lx,ly) -> target.OnPointer.Value kind lx ly
    | None -> failwith "No control at fixture coordinate"

// A real captured gesture: release goes to the original press target, even
// when Down dismisses the menu and exposes an unrelated control underneath.
let private click (root: Element) x y =
    match hitTest root x y with
    | Some(target,lx,ly) ->
        let send = target.OnPointer.Value
        send Down lx ly; send Up lx ly
        flushLayout ()
    | None -> failwith "No pointer target at option fixture coordinate"

let private optionInteraction () =
    let value = signal "A4"
    let mutable siblingPresses = 0
    let sibling = canvas 180. 80. (fun x y w h -> [FillRect(rect x y w h, Color.rgb 10uy 100uy 200uy)])
    sibling.OnPointer <- Some(fun k _ _ -> if k = Down then siblingPresses <- siblingPresses + 1)
    let opts = options |> Array.map (fun o -> { o with Enabled = o.Value <> "Letter" })
    let make columns = optionScene columns (fun () -> opts) (fun () -> value.Value) (fun () -> false) (fun v -> value.Value <- v)
    let root, face = make 10 (fun e -> columnA MStart CStart 0. [e; sibling])
    let viewport = BoxConstraints.tightWH 180. 120.
    root.Layout viewport
    let geometry () = face.Element.Size, sibling.X, sibling.Y, sibling.Size
    let before = geometry ()
    let pixel x y =
        let image = Scene.render (Raster.create ()) 180 120 (root.Paint(0.,0.))
        image.Px.Span[y*image.W+x]
    let underlay = pixel 30 51
    let post () = face.Focus(); key 0xff54u false; flushLayout ()
    post ()
    check (geometry () = before) "Posting the option menu moved or resized the form"
    check (pixel 30 51 <> underlay) "The open menu painted behind its overlapping sibling"
    click root 30. 51.
    check (value.Peek() = "Legal" && siblingPresses = 0) "The overlapping menu row did not receive the click"
    check (pixel 30 51 = underlay && geometry () = before) "Selecting did not restore the unchanged form"
    post (); key 0xff52u false; key 0xff1bu false
    click root 30. 51.
    check (value.Peek() = "Legal" && siblingPresses = 1) "Escape did not cancel and release the sibling"
    post (); key 0xff52u false; key 0xff0du false
    check (value.Peek() = "A4") "Keyboard navigation did not skip a disabled option"
    click root 50. 12.
    click root 160. 70.
    check (siblingPresses = 1 && value.Peek() = "A4") "Outside press leaked through or accepted an option"
    click root 160. 70.
    check (siblingPresses = 2) "Dismissed option menu still captured outside presses"
    // Native X11 flush posting near both edges (39×25 trigger at 141,95).
    let edge, trigger = make 1 (fun e -> columnA MEnd CEnd 0. [e])
    edge.Layout viewport
    trigger.Focus(); key 0x20u false; flushLayout ()
    check (popupBounds edge = (108,58,72,62)) "Bottom-right option menu did not fit the viewport at its native position"
    click edge 175. 109.
    check (value.Peek() = "Legal") "The last clamped option was not clickable"
    // Away from screen edges, Tk flush-posts the current entry at the face
    // for a keyboard invocation, but at the press point for a pointer invocation.
    let interior, field = make 10 (fun e -> padXY 40. 60. (columnA MStart CStart 0. [e]))
    interior.Layout(BoxConstraints.tightWH 240. 175.)
    field.Focus(); key 0x20u false; flushLayout ()
    check (popupBounds interior = (59,19,72,62)) "Keyboard post was not anchored at the current option"
    key 0xff1bu false
    click interior 49. 68.
    check (popupBounds interior = (13,18,72,62)) "Pointer post was not anchored at the press point"
    key 0xff1bu false

let interaction () =
    createRoot (fun dispose ->
        try
            let enabled () = false
            let selected, disabled = signal "Letter", signal false
            let setChoice v = selected.Value <- v
            let radio = radio (fun () -> "A4") "A4" (fun () -> selected.Value) (fun () -> disabled.Value) setChoice
            radio.Focus(); key 0x20u false
            check (selected.Peek() = "A4") "Space did not change radio group selection"
            selected.Value <- "Letter"
            disabled.Value <- true
            radio.Element.OnPointer.Value Down 1. 1.
            check (selected.Peek() = "Letter") "Disabled radio changed the group"
            disabled.Value <- false
            radio.Focus(); key 0xff0du false
            check (selected.Peek() = "A4") "Return did not invoke an enabled radio choice"
            optionInteraction ()
            let count = signal 12M
            let spin = spinbox 5 1M 20M 1M (fun () -> count.Value) enabled (fun v -> count.Value <- v)
            layout spin.Control.Element
            spin.Control.Focus(); typeText "21"; key 0xff0du false
            check (not (spin.Valid()) && count.Peek() = 12M) "Out-of-range text reached the numeric model"
            Focus.blur()
            check (spin.Draft.Peek() = "12") "Blur did not restore the last valid value"
            spin.Control.Focus(); typeText "19.5"; key 0xff0du false
            check (count.Peek() = 19.5M) "Valid decimal text did not commit"
            let x = spin.Control.Element.Size.W - 6.
            pointer spin.Control.Element Down x 6.
            check (count.Peek() = 19.5M) "Held spinbox arrow committed before release"
            pointer spin.Control.Element Up x 6.
            check (count.Peek() = 20M) "Spinbox arrow did not clamp the step to the upper bound"
            let level = signal 50.
            let slider = scale 150 0. 100. 3. (fun () -> level.Value) enabled (fun v -> level.Value <- v)
            layout slider.Element
            let send = slider.Element.OnPointer.Value
            send Down 77. 10.; send Move 1000. 10.; send Up 1000. 10.
            check (level.Peek() = 100.) "Dragging the scale failed to reach the upper endpoint"
            key 0xff51u false
            check (level.Peek() = 99.) "Left skipped the last grid position below the maximum"
            let color = signal 0x397aaf
            let chooser = colorChooser (fun () -> color.Value) enabled (fun c -> color.Value <- c)
            layout chooser.Element
            chooser.Focus(); key 0x20u false; typeText "#wrong!"; key 0xff0du false
            check (color.Peek() = 0x397aaf) "Malformed hex escaped the chooser"
            typeText "#AABB09"; key 0xff0du false
            check (color.Peek() = 0xaabb09) "Valid hex did not commit"
            chooser.Focus(); key 0x20u false; typeText "#112233"; key 0xff1bu false
            check (color.Peek() = 0xaabb09) "Escape applied a color draft"
        finally dispose ())
