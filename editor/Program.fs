module EditorApp

open System
open System.IO
open System.Diagnostics
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Editor

// Headless GL render (EGL pbuffer, llvmpipe) → PNG, so --shotgl shows the real ShaderFill wash + frost.
let private writePng (fb: Framebuffer) (outPath: string) =
    let n = fb.W * fb.H
    let bytes = Array.zeroCreate<byte> (n * 4)
    let span = fb.Px.Span
    for i in 0 .. n - 1 do
        let cc = Color.fromPremul (Pixel.toColor span.[i])
        let o = i * 4
        bytes.[o] <- cc.B; bytes.[o + 1] <- cc.G; bytes.[o + 2] <- cc.R; bytes.[o + 3] <- cc.A
    let psi = ProcessStartInfo("ffmpeg")
    psi.UseShellExecute <- false; psi.RedirectStandardInput <- true; psi.RedirectStandardError <- true
    [ "-y"; "-f"; "rawvideo"; "-pixel_format"; "bgra"; "-video_size"; sprintf "%dx%d" fb.W fb.H; "-i"; "pipe:0"; "-frames:v"; "1"; outPath ]
    |> List.iter psi.ArgumentList.Add
    let p = Process.Start psi
    p.StandardInput.BaseStream.Write(bytes, 0, bytes.Length); p.StandardInput.BaseStream.Flush(); p.StandardInput.Close()
    p.StandardError.ReadToEnd() |> ignore; p.WaitForExit()

let private shotGl (w: int) (h: int) (root: unit -> Element) (outPath: string) =
    Scheduler.requestFrame <- ignore
    let mutable rootEl = Unchecked.defaultof<Element>
    createRoot (fun _ -> rootEl <- root ()) |> ignore
    rootEl.Layout(BoxConstraints.tightWH (float w) (float h))
    flushLayout ()
    let cmds = Clear Color.black :: rootEl.Paint(0.0, 0.0)
    writePng (Rbt.Renderer.Scene.render (GlBackend.create ()) w h cmds) outPath

[<EntryPoint>]
let main argv =
    let state = EditorState.create ()
    // Wire the editor shim's redraw request to Wisp's scheduler (marshalled onto the UI thread).
    Editor.Shim.requestRedraw <- fun () -> Wisp.Host.uiPost.Value (fun () -> Scheduler.requestFrame ())

    // Open a file if one is given (a non-flag argument).
    (match argv |> Array.tryFind (fun (a: string) -> not (a.StartsWith "--") && not (a.EndsWith ".png")) with
     | Some path when File.Exists path -> EditorState.openFile state path
     | _ -> ())

    // Global key handler: translate the keycode, intercept Escape-closes-menu, else hand to the editor.
    // (When a find/transform field is focused, Wisp routes typing to it; only here for the code area.)
    Wisp.Host.keyHandler.Value <- fun kc shift ctrl alt ->
        match KeyMap.translate kc shift with
        | Some key ->
            let ev : EditorView.KeyEvent = { Key = key; Shift = shift; Ctrl = ctrl; Alt = alt }
            if ev.Key = "Escape" && EditorView.menuOpenSig.Peek() >= 0 then EditorView.menuOpenSig.Value <- -1
            else EditorView.handleKey state EditorView.viewportH ev |> ignore
        | None -> ()

    match Array.tryFindIndex ((=) "--shotgl") argv with
    | Some i when i + 1 < argv.Length ->
        shotGl 1100 760 (fun () -> EditorView.view state) argv.[i + 1]
        printfn "wrote %s (GL)" argv.[i + 1]; 0
    | _ ->
        match Array.tryFindIndex ((=) "--shot") argv with
        | Some i when i + 1 < argv.Length ->
            Wisp.Host.shot 1100 760 (fun () -> EditorView.view state) argv.[i + 1]
            printfn "wrote %s" argv.[i + 1]; 0
        | _ ->
            Wisp.Host.run "Editor — Wisp" 1100 760 (fun () -> EditorView.view state)
            0
