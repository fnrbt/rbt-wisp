module ComboParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Combo
open Wisp.Tk86Controls

let private values = [| "50%"; "75%"; "85%"; "100%"; "125%" |]
let private scrollingValues = [| "25%"; "50%"; "60%"; "70%"; "75%"; "85%"; "90%"; "100%"; "125%"; "150%" |]
let private never () = false
let private custom = Editable (function "70" -> Some "70%" | _ -> None)

let private scene mode rows choices (value: Signal<string>) disabled changed arrange =
    let mutable combo = Unchecked.defaultof<ComboInput>
    let root = anchoredOverlayHost (fun overlays ->
        combo <- combobox overlays 12 rows mode choices (fun () -> value.Value) disabled changed
        arrange combo.Control.Element)
    root, combo

let private raw () =
    match Focus.binding with
    | Some (RawBinding sink) -> sink
    | _ -> failwith "Combobox did not acquire edit focus"
let private key sym = (raw ()).KeyDown(0,sym,false,false,false) |> ignore
let private selectAll () = (raw ()).KeyDown(0,0x61u,false,true,false) |> ignore
let private typeText s = selectAll (); (raw ()).TextInput s
let private layout width height (root: Element) = root.Layout(BoxConstraints.tightWH width height); flushLayout ()
let private check condition message = if not condition then failwith message

let private click root x y =
    match hitTest root x y with
    | Some(target,lx,ly) ->
        let send = target.OnPointer.Value
        send Down lx ly; send Up lx ly
        flushLayout ()
    | _ -> failwith "Combobox fixture coordinate had no pointer target"

let private popupBounds (root: Element) =
    match List.last (root.Paint(0.,0.)) with
    | Blit(f, p, _) -> int p.X, int p.Y, f.W, f.H
    | _ -> failwith "Expected a rasterized combobox"

let control kind disabled selected : Control =
    let value = signal "85%"
    let mode = if kind = "combo-readonly" then ReadOnly else custom
    let scrolling = kind = "combo-popup-scroll"
    let rows, opts = if scrolling then 4,scrollingValues else 10,values
    let root, combo =
        scene mode rows (fun () -> opts) value disabled (fun v -> value.Value <- v)
            (fun face -> padXY 30. 25. (column [face]))
    if selected then combo.Control.Focus(); selectAll ()
    if kind.StartsWith "combo-popup" then
        layout 240. 160. root
        combo.Control.Focus(); key 0xff54u
        if kind = "combo-popup-key" then key 0xff54u
        flushLayout ()
        let x,y,w,h = popupBounds root
        { combo.Control with Element = canvas (float w) (float h) (fun xx yy _ _ -> root.Paint(xx-float x,yy-float y)) }
    else
        if kind = "combo-pick-pointer" then
            layout 240. 160. root
            click root 137. 34.
            let x,y,_,_ = popupBounds root
            click root (float x+12.) (float y+60.)
        combo.Control

let private editAndSelect () =
    let value, disabled = signal "85%", signal false
    let choices = signal values
    let mutable underlyingPresses, commits = 0,0
    let sibling = canvas 200. 120. (fun x y w h -> [FillRect(rect x y w h, Color.rgb 10uy 100uy 200uy)])
    sibling.OnPointer <- Some(fun k _ _ -> if k = Down then underlyingPresses <- underlyingPresses + 1)
    let root, combo =
        scene custom 10 (fun () -> choices.Value) value (fun () -> disabled.Value)
            (fun v -> commits <- commits+1; value.Value <- v)
            (fun face -> column [face;sibling])
    layout 200. 145. root
    let focus () = combo.Control.Focus()
    let post () = key 0xff54u; flushLayout ()
    let current expected = value.Peek() = expected && combo.Draft.Peek() = expected
    let pixel x y =
        let image = Scene.render (Raster.create ()) 200 145 (root.Paint(0.,0.))
        image.Px.Span[y*image.W+x]
    click root 16. 8.
    typeText "70"
    check (combo.Valid() && value.Peek() = "85%" && commits = 0) "Typing custom text committed before acceptance"
    key 0xff0du
    check (current "70%" && commits = 1) "Return did not commit and normalize custom text"
    typeText "bad"; key 0xff0du
    check (not (combo.Valid()) && value.Peek() = "70%" && combo.Draft.Peek() = "bad") "Invalid draft was accepted or lost before correction"
    Focus.blur ()
    check (current "70%") "Blur did not restore the last committed value after invalid input"
    focus (); typeText "50%"; key 0xff1bu
    check (current "70%") "Escape committed a typed preset"
    typeText "75%"; post (); key 0xff54u; key 0xff1bu
    check (value.Peek() = "70%" && combo.Draft.Peek() = "75%") "Canceling the list changed the pending custom draft"
    Focus.blur ()
    check (current "75%") "A valid pending draft did not commit on blur"

    let siblingBounds = sibling.X,sibling.Y,sibling.Size
    let before = pixel 40 51
    focus (); post ()
    check (popupBounds root = (0,19,113,74) && (sibling.X,sibling.Y,sibling.Size) = siblingBounds) "The list did not open flush below its anchor without reflow"
    check (pixel 40 51 <> before) "The popup did not paint above the lower sibling"
    key 0xff54u; key 0xff0du
    check (current "85%" && pixel 40 51 = before) "Keyboard acceptance did not select the highlighted value and uncover the sibling"
    click root 107. 9.
    click root 12. 79.
    check (current "125%" && underlyingPresses = 0) "A list click was lost to the lower sibling"
    match hitTest root 107. 9. with
    | Some(trigger,x,y) ->
        let send = trigger.OnPointer.Value
        send Down x y; send Move 12. 35.; send Up 12. 35.
    | _ -> failwith "Combobox arrow was not reachable"
    check (current "75%") "A captured arrow-to-row drag did not select the released row"
    post (); click root 190. 54.
    check (current "75%" && underlyingPresses = 0) "An outside press escaped the popup or committed its provisional selection"
    click root 190. 54.
    check (underlyingPresses = 1) "The dismissed overlay continued to consume clicks"

    typeText "70"; post (); disabled.Value <- true
    click root 107. 9.
    check (current "75%" && not (combo.Commit()) && pixel 40 51 = before) "Disabling the combo left a visible or actionable draft or popup"
    disabled.Value <- false
    focus (); post (); choices.Value <- [| "50%"; "75%" |]
    check (pixel 40 51 = before) "The popdown was left with stale rows when its choices changed"
    typeText "70"; value.Value <- "50%"
    check (current "50%") "An external value change did not replace the previous draft"
    typeText "70"; post ()
    Focus.focus (Focus.newId()) (signal "") (fun _ _ -> false)
    check (current "70%" && pixel 40 51 = before) "Focusing a Wisp text input left the old combobox draft or popup active"
    Focus.blur ()

let private readOnlyAndScroll () =
    let value = signal "25%"
    let root, combo =
        scene ReadOnly 4 (fun () -> scrollingValues) value never (fun v -> value.Value <- v)
            (fun face -> column [face])
    layout 240. 160. root
    combo.Control.Focus(); typeText "unlisted"; key 0xff08u
    check (value.Peek() = "25%" && combo.Draft.Peek() = "25%") "A readonly combobox accepted typed or deleted content"
    click root 15. 8.
    check (popupBounds root = (0,19,113,60)) "Clicking the readonly field did not post a height-limited popup"
    match scrollHitTest root 12. 25. with
    | Some list -> list.OnScroll.Value 1.
    | _ -> failwith "The list did not receive the wheel"
    click root 12. 24.
    check (value.Peek() = "50%") "A wheel step did not expose the next list row"
    key 0xff54u; key 0xff57u; key 0xff0du
    check (value.Peek() = "150%") "End did not reach and select a row beyond the visible popup"
    key 0xff54u
    click root 103. 24.
    click root 12. 24.
    check (value.Peek() = "85%") "The popup scrollbar's upper arrow did not scroll by a row"

let private placement () =
    let value = signal "85%"
    let build align width height =
        let root, combo =
            scene custom 10 (fun () -> values) value never (fun v -> value.Value <- v)
                (fun face -> columnA align CEnd 0. [face])
        layout width height root
        combo.Control.Focus(); key 0xff54u
        flushLayout ()
        root
    let bottomRight = build MEnd 180. 120.
    check (popupBounds bottomRight = (67,27,113,74)) "A bottom-right anchor did not flip the full popup above the face"
    click bottomRight 75. 33.
    check (value.Peek() = "50%") "A flipped popup presented unusable row targets"
    let short = build MCenter 150. 92.
    let x,y,w,h = popupBounds short
    check (x = 37 && y >= 55 && w = 113 && h = 32 && y+h <= 92) "A short viewport clipped a list row or covered the face"
    key 0xff57u; key 0xff0du
    check (value.Peek() = "125%") "A height-constrained popdown lost hidden choices"

let interaction () =
    createRoot (fun dispose ->
        try
            editAndSelect ()
            readOnlyAndScroll ()
            placement ()
        finally dispose ())
