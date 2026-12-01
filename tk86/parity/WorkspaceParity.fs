module WorkspaceParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Workspace

let control kind disabled selected : Control =
    match kind with
    | "workspace-list" ->
        let items = [| "Overview"; "Project goals"; "Architecture" |]
        let e = listboxWithState (fun () -> items) (signal (if selected then 1 else -1)) (scrollModel()) disabled
        { Element = e; Focus = fun () -> let _, focus = e.TabFocus.Value in focus() |> ignore }
    | "workspace-vscroll" | "workspace-hscroll" | "workspace-vscroll-long" | "workspace-hscroll-long" ->
        let model = scrollModel()
        model.Extent.Value <- 100.; model.Viewport.Value <- 40.; model.Offset.Value <- 20.
        let vertical = kind = "workspace-vscroll" || kind = "workspace-vscroll-long"
        let bar = scrollbar vertical model
        let e = if kind.EndsWith("-long") then sizedBox (if vertical then 13. else 200.) (if vertical then 200. else 13.) bar else bar
        { Element = e; Focus = ignore }
    | _ -> invalidArg "kind" kind

let interaction () =
    createRoot (fun dispose ->
        try
            let items = signal [| "Alpha"; "Bravo"; "Charlie"; "Delta" |]
            let selection = signal -1
            let model = scrollModel()
            let list = listbox (fun () -> items.Value) selection model
            list.Layout(BoxConstraints.tightWH 120. 36.)
            list.OnPointer.Value Down 5. 5.
            match Focus.binding with
            | Some(RawBinding sink) ->
                if not (sink.KeyDown(0,0xff54u,false,false,false)) || selection.Peek() <> 1 then failwith "list keyboard selection"
                sink.KeyDown(0,0xff57u,false,false,false) |> ignore
                if selection.Peek() <> 3 || model.Offset.Peek() <= 0. then failwith "list keyboard reveal"
            | _ -> failwith "list focus"
            scrollTo model 0.
            list.OnScroll.Value 20.
            if model.Offset.Peek() <= 0. then failwith "list wheel direction"
            scrollTo model 0.
            let image () = Scene.render (Raster.create()) 120 36 (list.Paint(0.,0.))
            let before = (image()).Px.ToArray()
            items.Value <- [| "Omega"; "Bravo"; "Charlie"; "Delta" |]
            let after = (image()).Px.ToArray()
            if before = after then failwith "list content was not invalidated"
            let pos = signal 40.
            let left, right = canvas 10. 10. (fun _ _ _ _ -> []), canvas 10. 10. (fun _ _ _ _ -> [])
            let pane = splitPane pos left right
            pane.Layout(BoxConstraints.tightWH 200. 100.)
            pos.Value <- 70.
            flushLayout()
            if left.Size.W <> 70. || right.X <> 76. then failwith "programmatic splitter layout"
            let sm = scrollModel()
            sm.Extent.Value <- 1000.; sm.Viewport.Value <- 100.
            let bar = scrollbar true sm
            bar.Layout(BoxConstraints.tightWH 13. 200.)
            bar.OnPointer.Value Down 6. 14.
            bar.OnPointer.Value Move 6. 80.
            bar.OnPointer.Value Up 6. 80.
            if sm.Offset.Peek() <= 0. then failwith "scrollbar thumb drag"
        finally dispose())
