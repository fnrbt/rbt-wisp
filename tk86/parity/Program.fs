module Wisp.Tk86Parity

open System
open System.IO
open System.Text
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls

let private writeImage path (fb:Framebuffer) =
    use file = File.Create path
    file.Write(Encoding.ASCII.GetBytes(sprintf "P6\n%d %d\n255\n" fb.W fb.H))
    let row = Array.zeroCreate<byte> (3 * fb.W)
    for y = 0 to fb.H-1 do
        for x = 0 to fb.W-1 do
            let c = Pixel.toColor fb.Px.Span[y*fb.W+x]
            row[3*x] <- c.R; row[3*x+1] <- c.G; row[3*x+2] <- c.B
        file.Write row

let private render manifest output =
    Directory.CreateDirectory output |> ignore
    use geo = File.CreateText(Path.Combine(output, "geometry.txt"))
    for line in File.ReadLines manifest do
        let fields = line.Split(' ', StringSplitOptions.RemoveEmptyEntries)
        let name, kind = fields[0], fields[1]
        let flag i = fields[i] = "1"
        createRoot (fun dispose ->
            try
                let disabled () = flag 5
                let target (c:Control) = c.Element, Some c.Focus
                let e, focus =
                    match kind with
                    | "button" -> button (fun () -> "Sample") disabled ignore |> target
                    | "checkbutton" -> checkbutton (fun () -> "Sample") disabled (signal (flag 6 <> flag 3)) |> target
                    | "label" ->
                        Tk86Surfaces.labelWith 0xd9d9d9 0 disabled (fun () -> if flag 6 then "First line\nSecond" else "Sample"), None
                    | "frame" ->
                        Tk86Surfaces.frame (if flag 6 then Tk86Surfaces.Sunken else Tk86Surfaces.Raised) (sizedBox 46. 22. empty), None
                    | "progress" -> Tk86Surfaces.progressbar 100 (fun () -> if flag 6 then 0.5 else 0.), None
                    | s when s.StartsWith "forms-" -> FormsParity.control s disabled (flag 6) |> target
                    | s when s.StartsWith "workspace-" -> WorkspaceParity.control s disabled (flag 6) |> target
                    | s when s.StartsWith "editor-" -> EditorsParity.control s disabled (flag 7) |> target
                    | s when s.StartsWith "menus-" -> MenusParity.control s disabled (flag 6), None
                    | s when s.StartsWith "tree-" -> TreeParity.control s disabled (flag 6) |> target
                    | s when s.StartsWith "combo-" -> ComboParity.control s disabled (flag 6) |> target
                    | "entry" ->
                        let e = entry 12 (signal "Sample") disabled
                        if flag 7 then e.Select 1 4
                        target e.Control
                    | _ -> invalidArg "manifest" kind
                e.Layout(BoxConstraints.loose 1024. 768.)
                if flag 2 then e.OnHover.Value true
                if flag 3 then e.OnPointer.Value Down 1. 1.
                if flag 4 then (Option.get focus) ()
                flushLayout ()
                let w, h = int e.Size.W, int e.Size.H
                geo.WriteLine(sprintf "%s %d %d" name w h)
                let image = Scene.render (Raster.create ()) w h (e.Paint(0.,0.))
                writeImage (Path.Combine(output, name + ".ppm")) image
            finally dispose ())

let private interaction () =
    createRoot (fun dispose ->
        try
            let n, disabled = signal 0, signal false
            let label () = if n.Value = 0 then "Add" else "Add another"
            let b = button label (fun () -> disabled.Value) (fun () -> n.Update ((+) 1))
            let e = b.Element
            let c = BoxConstraints.loose 400. 200.
            e.Layout c
            let before = e.Size.W
            let send = e.OnPointer.Value
            send Down 2. 2.; send Move -1. 2.; send Up -1. 2.
            if n.Peek() <> 0 then failwith "release outside invoked button"
            send Down 2. 2.; send Move -1. 2.; send Move 2. 2.; send Up 2. 2.
            flushLayout ()
            if n.Peek() <> 1 || e.Size.W <= before then failwith "rearmed button or reactive label layout failed"
            disabled.Value <- true
            send Down 2. 2.; send Up 2. 2.
            if n.Peek() <> 1 then failwith "disabled button invoked"
            let value = signal "sample"
            let field = entry 12 value (fun () -> false)
            field.Control.Focus(); field.Select 1 4
            match Focus.binding with
            | Some(RawBinding sink) -> sink.TextInput "X"
            | _ -> failwith "entry failed to acquire focus"
            if value.Peek() <> "sXle" then failwith "entry did not replace its selection"
        finally dispose ())

[<EntryPoint>]
let main args =
    match args with
    | [| "--window" |] ->
        Wisp.Host.run "Wisp · classic Tk 8.6" 320 150 (fun () ->
            let checked' = signal false
            let value = signal "Sample"
            let off () = false
            let b = button (fun () -> "Reset") off (fun () -> value.Value <- "Sample"; checked'.Value <- false)
            let ch = checkbutton (fun () -> "Sample") off checked'
            let ed = entry 12 value off
            background (Color.rgb 217uy 217uy 217uy) (padding 8. (columnA MStart CStart 4. [b.Element; ed.Control.Element; ch.Element])))
        0
    | [| manifest; output |] ->
        interaction ()
        FormsParity.interaction ()
        WorkspaceParity.interaction ()
        EditorsParity.interaction ()
        MenusParity.interaction ()
        TreeParity.interaction ()
        ComboParity.interaction ()
        PickerParity.interaction ()
        render manifest output
        0
    | _ -> eprintfn "usage: Parity MANIFEST OUTPUT_DIR | --window"; 2
