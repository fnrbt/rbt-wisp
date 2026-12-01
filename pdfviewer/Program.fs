module PdfViewerApp

open System
open System.IO
open System.Diagnostics
open Rbt.Pdf
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout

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
    match argv |> Array.tryFind (fun (a: string) -> a.EndsWith ".pdf") with
    | None -> eprintfn "usage: pdfviewer <file.pdf> [--shot out.png | --shotgl out.png]"; 1
    | Some path ->
        let doc = Pdf.openData (File.ReadAllBytes path)
        let name = Path.GetFileName path
        let argAfter flag = match Array.tryFindIndex ((=) flag) argv with Some i when i + 1 < argv.Length -> Some argv.[i + 1] | _ -> None
        match argAfter "--shotgl", argAfter "--shot" with
        | Some out, _ ->
            shotGl 1100 800 (fun () -> PdfViewer.view doc name) out
            printfn "wrote %s (GL)" out; 0
        | _, Some out ->
            Wisp.Host.shot 1100 800 (fun () -> PdfViewer.view doc name) out
            printfn "wrote %s" out; 0
        | _ ->
            Wisp.Host.run "PdfViewer — Wisp" 1100 800 (fun () -> PdfViewer.view doc name)
            0
