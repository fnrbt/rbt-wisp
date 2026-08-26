module ThemesApp

open System.IO
open System.Diagnostics
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout

// ── headless PNG writer (raw BGRA → ffmpeg), with optional downscale for supersampling ──
let private writePng (fb: Framebuffer) (outW: int) (outH: int) (outPath: string) =
    let dir = Path.GetDirectoryName outPath
    if not (System.String.IsNullOrEmpty dir) then Directory.CreateDirectory dir |> ignore
    let n = fb.W * fb.H
    let bytes = Array.zeroCreate<byte> (n * 4)
    let span = fb.Px.Span
    for i in 0 .. n - 1 do
        let cc = Color.fromPremul (Pixel.toColor span.[i])
        let o = i * 4
        bytes.[o] <- cc.B; bytes.[o + 1] <- cc.G; bytes.[o + 2] <- cc.R; bytes.[o + 3] <- cc.A
    let psi = ProcessStartInfo("ffmpeg")
    psi.UseShellExecute <- false
    psi.RedirectStandardInput <- true
    psi.RedirectStandardError <- true
    [ "-y"; "-f"; "rawvideo"; "-pixel_format"; "bgra"; "-video_size"; sprintf "%dx%d" fb.W fb.H
      "-i"; "pipe:0"; "-vf"; sprintf "scale=%d:%d:flags=lanczos" outW outH; "-frames:v"; "1"; outPath ]
    |> List.iter psi.ArgumentList.Add
    let p = Process.Start psi
    p.StandardInput.BaseStream.Write(bytes, 0, bytes.Length)
    p.StandardInput.BaseStream.Flush(); p.StandardInput.Close()
    p.StandardError.ReadToEnd() |> ignore
    p.WaitForExit()

/// Render a Wisp root via the GL/GLES backend (headless EGL pbuffer) to a PNG.
let private shotGl (w: int) (h: int) (root: unit -> Element) (outPath: string) =
    Scheduler.requestFrame <- ignore
    let mutable rootEl = Unchecked.defaultof<Element>
    createRoot (fun _ -> rootEl <- root ()) |> ignore
    rootEl.Layout(BoxConstraints.tightWH (float w) (float h))
    flushLayout ()
    let cmds = Clear Color.black :: rootEl.Paint(0.0, 0.0)
    let fb = Scene.render (GlBackend.create ()) w h cmds
    writePng fb w h outPath

[<EntryPoint>]
let main argv =
    let w, h = 560, 760
    match Array.tryFindIndex ((=) "--shot-all") argv with
    | Some i when i + 1 < argv.Length ->
        let dir = argv.[i + 1]
        // Raster themes (supersampled via AntiAlias in gallery)…
        Themes.all
        |> List.iteri (fun idx t ->
            let out = Path.Combine(dir, sprintf "%02d-%s.png" idx (t.Name.ToLower()))
            Wisp.Host.shot w h (fun () -> Themes.gallery t) out
            printfn "wrote %s" out)
        // …and the GL/glass themes (shader bg + backdrop blur). Multiple in-process GL renders are
        // now safe (renderer's per-context text-atlas/shader state is reset on each context init).
        Themes.fancyAll
        |> List.iteri (fun idx f ->
            let out = Path.Combine(dir, sprintf "g%d-%s.png" idx (f.Base.Name.ToLower()))
            shotGl w h (fun () -> Themes.fancyGallery f) out
            printfn "wrote %s (GL)" out)
        Themes.austereAll
        |> List.iteri (fun idx t ->
            let out = Path.Combine(dir, sprintf "a%d-%s.png" idx (t.Name.ToLower()))
            Wisp.Host.shot w h (fun () -> Themes.gallery t) out
            printfn "wrote %s" out)
        Themes.frostAll
        |> List.iteri (fun idx f ->
            let out = Path.Combine(dir, sprintf "f%d-%s.png" idx (f.Base.Name.ToLower()))
            shotGl w h (fun () -> Themes.frostGallery f) out
            printfn "wrote %s (GL)" out)
        0
    | _ ->
        Wisp.Host.run "Wisp — theme gallery" 1180 800 Themes.view
        0
