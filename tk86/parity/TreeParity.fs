module TreeParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Workspace
open Wisp.Tk86Tree

let private item key cells children = { Key=key; Cells=cells; Children=children }
let private data () =
    [| item "album" [|"Album"; ""; "Folder"|]
           [| item "trip" [|"Trip"; ""; "Folder"|]
                  [|item "photo" [|"Mountain sunrise"; "32 KiB"; "JPEG"|] [||]|]
              item "map" [|"Map"; "12 KiB"; "PNG"|] [||] |]
       item "notes" [|"Notes"; "165"; "Text"|] [||] |]

let control kind disabled selected : Control =
    let state = treeState()
    state.Expanded.Value <- if kind = "tree-closed" then Set.singleton "trip" else Set.ofList ["album";"trip"]
    if selected then state.Selected.Value <- Some "trip"
    let rows = data()
    let c = treeviewWithHeight 4 [|column "Name" 96; column "Size" 56; column "Type" 68|] (fun () -> rows) state disabled ignore
    if kind = "tree-scrolled" then scrollTo state.Vertical 20.
    if kind = "tree-resized" then
        c.Element.Layout(BoxConstraints.loose 1024. 768.)
        let send = c.Element.OnPointer.Value
        send Down 96. 8.; send Move 113. 8.; send Up 113. 8.
        Focus.blur()
    c

let interaction () =
    createRoot (fun dispose ->
        try
            let rows = signal (data())
            let state = treeState()
            let off = signal false
            let mutable invoked,headings = None,0
            let name = { column "Name" 96 with OnHeading = fun () -> headings <- headings+1 }
            let size = column "Size" 56
            let c = treeviewWithHeight 3 [|name;size|] (fun () -> rows.Value) state (fun () -> off.Value) (fun k -> invoked <- Some k)
            let e = c.Element
            e.Layout(BoxConstraints.tightWH 154. 77.)
            let send = e.OnPointer.Value
            let click x y = send Down x y; send Up x y
            let select key = if state.Selected.Peek() <> Some key then failwithf "tree selection expected %s" key
            let key sym =
                match Focus.binding with
                | Some(RawBinding sink) when sink.KeyDown(0,sym,false,false,false) -> ()
                | _ -> failwithf "tree did not consume key %x" sym
            click 8. 26.
            if not (state.Expanded.Peek().Contains "album") then failwith "tree disclosure click"
            select "album"
            key 0xff54u; select "trip"
            key 0xff53u; key 0xff54u; select "photo"
            key 0xff51u; select "trip"
            key 0xff51u
            if state.Expanded.Peek().Contains "trip" then failwith "tree Left did not collapse branch"
            key 0xff57u; select "notes"
            if state.Vertical.Offset.Peek() <> 20. then failwith "tree End did not reveal last row"
            key 0xff0du
            if invoked <> Some "notes" then failwith "tree activation lost key"
            let reordered = Array.rev (rows.Peek())
            rows.Value <- reordered
            key 0xff54u; select "album" // row that follows Notes after reorder
            e.OnScroll.Value -60.
            click 48. 8.
            send Down 45. 8.; send Move 120. 8.; send Up 120. 8.
            if headings <> 1 then failwith "tree heading invocation did not respect release target"
            send Down 96. 8.; send Move 240. 8.; send Move 115. 8.; send Up 115. 8.
            if name.Width.Peek() <> 114 || size.Width.Peek() <> 38 then failwith "tree divider drag did not redistribute columns"
            invoked <- None
            click 56. 26.; click 56. 26.
            if invoked <> Some "notes" || state.Selected.Peek() <> Some "notes" then failwith "tree double activation"
            e.Layout(BoxConstraints.tightWH 30. 57.)
            scrollTo state.Horizontal 50.
            if state.Horizontal.Offset.Peek() <= 0. then failwith "tree minimum widths did not expose horizontal scrolling"
            off.Value <- true
            click 22. 46.
            select "notes"
            match Focus.binding with
            | Some(RawBinding sink) when sink.KeyDown(0,0xff54u,false,false,false) -> failwith "disabled tree navigated"
            | _ -> ()
            let fixedState = treeState()
            let fixedColumn = { column "Size" 60 with Stretch=false }
            let table = treeview [|column "File" 100; fixedColumn|] (fun () -> rows.Value) fixedState (fun () -> false) ignore
            table.Element.Layout(BoxConstraints.tightWH 162. 100.)
            let drag = table.Element.OnPointer.Value
            drag Down 100. 8.; drag Move 131. 8.; drag Up 131. 8.
            scrollTo fixedState.Horizontal 100.
            if fixedState.Horizontal.Offset.Peek() <> 30. then failwith "fixed neighbor erased manual column resize"
        finally dispose())
