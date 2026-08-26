module Wisp.Host

// Hosts a Wisp app on a Platform window. The root component runs ONCE (inside an owner scope) to
// build the retained element tree; thereafter only reactive bindings update it. Each frame:
// (re)constrain the root to the window, flush dirty relayout boundaries, paint the whole tree.

open System
open System.IO
open System.Diagnostics
open System.Runtime.InteropServices
open Rbt.Renderer
open Rbt.Widgets.Platform
open Rbt.Widgets.Platform.X11Window
open Rbt.Widgets.Platform.WaylandWindow
open Wisp.Reactive
open Wisp.Layout

/// App-level key handler: (keycode, shift, ctrl, alt). The app sets this before `run`.
let keyHandler : (int -> bool -> bool -> bool -> unit) ref = ref (fun _ _ _ _ -> ())

/// Marshal a callback onto the UI/event-loop thread (for background work — e.g. async rendering).
/// Defaults to running inline (headless); `run` wires it to the window's timer queue.
let uiPost : ((unit -> unit) -> unit) ref = ref (fun f -> f ())

/// Schedule a callback on the UI thread after `ms` (for animation pumps driven on-thread, so the
/// window's non-thread-safe timer list is only touched from the loop). Defaults to inline (headless).
let setTimeout : (int -> (unit -> unit) -> unit) ref = ref (fun _ f -> f ())

let createWindow (title: string) (w: int) (h: int) : IWindow =
    let wayland = Environment.GetEnvironmentVariable "WAYLAND_DISPLAY"
    if not (String.IsNullOrEmpty wayland) then
        try WaylandWindow.Create(title, w, h)
        with _ -> X11Window.Create(title, w, h)
    else X11Window.Create(title, w, h)

/// Minimal keycode→character map (letters, digits, space) for text input.
let private keyChar (kc: int) (shift: bool) : string option =
    let l c = Some(if shift then string (System.Char.ToUpper c) else string c)
    match kc with
    | 24 -> l 'q' | 25 -> l 'w' | 26 -> l 'e' | 27 -> l 'r' | 28 -> l 't' | 29 -> l 'y' | 30 -> l 'u'
    | 31 -> l 'i' | 32 -> l 'o' | 33 -> l 'p' | 38 -> l 'a' | 39 -> l 's' | 40 -> l 'd' | 41 -> l 'f'
    | 42 -> l 'g' | 43 -> l 'h' | 44 -> l 'j' | 45 -> l 'k' | 46 -> l 'l' | 52 -> l 'z' | 53 -> l 'x'
    | 54 -> l 'c' | 55 -> l 'v' | 56 -> l 'b' | 57 -> l 'n' | 58 -> l 'm' | 65 -> Some " "
    | 10 -> Some "1" | 11 -> Some "2" | 12 -> Some "3" | 13 -> Some "4" | 14 -> Some "5"
    | 15 -> Some "6" | 16 -> Some "7" | 17 -> Some "8" | 18 -> Some "9" | 19 -> Some "0"
    | 20 -> Some(if shift then "_" else "-")
    | 21 -> Some(if shift then "+" else "=")
    | 34 -> Some(if shift then "{" else "[")
    | 35 -> Some(if shift then "}" else "]")
    | 47 -> Some(if shift then ":" else ";")
    | 48 -> Some(if shift then "\"" else "'")
    | 49 -> Some(if shift then "~" else "`")
    | 51 -> Some(if shift then "|" else "\\")
    | 59 -> Some(if shift then "<" else ",")
    | 60 -> Some(if shift then ">" else ".")
    | 61 -> Some(if shift then "?" else "/")
    | _ -> None

let rec private absPos (e: Element) : float * float =
    match e.Parent with
    | Some p -> let px, py = absPos p in px + e.X, py + e.Y
    | None -> e.X, e.Y

/// Build the root once and run the window loop. Accelerated mode keeps a persistent
/// GLES backend; current platform windows still present its readback through SHM.
let private runWith (accelerated: bool) (title: string) (w: int) (h: int) (root: unit -> Element) =
    let win = createWindow title w h
    Scheduler.requestFrame <- fun () -> win.RequestRedraw()
    uiPost.Value <- fun f -> win.SetTimeout(0, f) |> ignore
    setTimeout.Value <- fun ms f -> win.SetTimeout(ms, f) |> ignore
    let mutable rootEl = Unchecked.defaultof<Element>
    createRoot (fun _ -> rootEl <- root ()) |> ignore
    let mutable curW, curH = w, h
    let mutable captured: Element option = None
    let mutable mx, my = 0.0, 0.0
    let mutable shift = false
    let mutable ctrl = false
    let mutable alt = false
    let mutable lastHover: (bool -> unit) option = None
    let mutable gl: GlBackend.PersistentGlBackend option = None
    let mutable glW, glH = 0, 0

    let ensureGl rw rh =
        if accelerated && (gl.IsNone || rw <> glW || rh <> glH) then
            match gl with Some old -> old.Destroy() | None -> ()
            gl <- Some (GlBackend.createPersistent rw rh)
            glW <- rw
            glH <- rh
    match win with
    | :? WaylandWindow as wayland ->
        wayland.OnTextEvent <- Some(fun kind text _cursor ->
            if kind = "commit" && text <> "" then
                match Focus.binding with
                | Some(RawBinding sink) -> sink.TextInput text
                | Some(TextBinding(value, _)) -> value.Value <- value.Peek() + text
                | None -> ()
                win.RequestRedraw())
    | _ -> ()

    let dispatch (kind: PointerKind) (x: float) (y: float) =
        match kind, captured with
        | Down, _ ->
            match hitTest rootEl x y with
            | Some(e, lx, ly) ->
                captured <- Some e
                match e.OnPointer with Some handler -> handler Down lx ly | None -> ()
            | None -> captured <- None
        | (Move | Up), Some e ->
            let ax, ay = absPos e
            match e.OnPointer with Some handler -> handler kind (x - ax) (y - ay) | None -> ()
            if kind = Up then captured <- None
        | _ -> ()

    let onInput (ev: InputEvent) =
        match ev with
        | MouseButton(0, pressed, x, y) ->
            mx <- x; my <- y; dispatch (if pressed then Down else Up) x y
            if pressed then
                match win with
                | :? WaylandWindow as wayland -> wayland.EnableTextInput(int x, int y, 1, 1)
                | _ -> ()
            win.RequestRedraw()
        | MouseMove(x, y) ->
            mx <- x; my <- y
            let mutable dirty = false
            if captured.IsSome then dispatch Move x y; dirty <- true
            // Hover dispatch runs even while a button is held, so menus follow on drag (press a
            // trigger, drag across the bar) — not only after a menu is clicked open.
            let h = hoverTest rootEl x y
            if not (System.Object.ReferenceEquals(h, lastHover)) then
                (match lastHover with Some f -> f false | None -> ())
                (match h with Some f -> f true | None -> ())
                lastHover <- h
                dirty <- true
            if dirty then win.RequestRedraw()
        | MouseScroll(_, dy) ->
            match scrollHitTest rootEl mx my with
            | Some e -> (match e.OnScroll with Some h -> h (dy * 40.0); win.RequestRedraw() | None -> ())
            | None -> ()
        | KeyDown(kc, keysym) ->
            if kc = 50 || kc = 62 then shift <- true
            elif kc = 37 || kc = 105 then ctrl <- true
            elif kc = 64 || kc = 108 then alt <- true
            else
                match Focus.binding with
                | Some(RawBinding sink) ->
                    sink.KeyDown(kc, keysym, shift, ctrl, alt) |> ignore
                    win.RequestRedraw()
                | Some(TextBinding(v, onKey)) when not ctrl ->
                    let keyName =
                        match kc with
                        | 22 -> "Backspace" | 36 -> "Enter" | 9 -> "Escape" | 23 -> "Tab" | 119 -> "Delete"
                        | 110 -> "Home" | 115 -> "End" | 111 -> "ArrowUp" | 116 -> "ArrowDown"
                        | 113 -> "ArrowLeft" | 114 -> "ArrowRight"
                        | _ -> (match keyChar kc shift with Some c -> c | None -> "")
                    if keyName <> "" then
                        if not (onKey keyName shift) then
                            match keyName with
                            | "Backspace" -> if v.Peek().Length > 0 then v.Value <- v.Peek().Substring(0, v.Peek().Length - 1)
                            | "Escape" -> Focus.blur ()
                            | c when c.Length = 1 -> v.Value <- v.Peek() + c
                            | _ -> ()
                        win.RequestRedraw()
                | _ -> keyHandler.Value kc shift ctrl alt; win.RequestRedraw()
        | KeyUp(kc, keysym) ->
            match Focus.binding with
            | Some(RawBinding sink) -> sink.KeyUp(kc, keysym, shift, ctrl, alt)
            | _ -> ()
            if kc = 50 || kc = 62 then shift <- false
            elif kc = 37 || kc = 105 then ctrl <- false
            elif kc = 64 || kc = 108 then alt <- false
        | Resize(nw, nh) -> curW <- nw; curH <- nh; rootEl.NeedsLayout <- true; win.RequestRedraw()
        | Close -> win.Close()
        | _ -> ()

    let onRender (rw: int) (rh: int) : Cmd list =
        if rw <> curW || rh <> curH then curW <- rw; curH <- rh; rootEl.NeedsLayout <- true
        rootEl.Layout(BoxConstraints.tightWH (float rw) (float rh))
        flushLayout ()
        let cmds = Clear Wisp.Theme.Palette.bg :: rootEl.Paint(0.0, 0.0)
        if accelerated then
            ensureGl rw rh
            let backend = gl.Value
            backend.Backend.Init rw rh
            backend.Backend.Submit cmds
            backend.Backend.Finish() |> ignore
            [ Blit(backend.Readback(), vec2 0.0 0.0, 1.0) ]
        else cmds

    try win.Run(onInput, onRender)
    finally match gl with Some backend -> backend.Destroy() | None -> ()

let run title w h root = runWith false title w h root
let runAccelerated title w h root = runWith true title w h root

// ── headless screenshot (layout+paint to PNG, no window) ──
let private writePng (fb: Framebuffer) (outPath: string) =
    let dir = Path.GetDirectoryName outPath
    if not (String.IsNullOrEmpty dir) then Directory.CreateDirectory dir |> ignore
    let n = fb.W * fb.H
    let bytes = Array.zeroCreate<byte> (n * 4)
    let span = fb.Px.Span
    for i in 0 .. n - 1 do
        let c = Color.fromPremul (Pixel.toColor span.[i])
        let o = i * 4
        bytes.[o] <- c.B; bytes.[o + 1] <- c.G; bytes.[o + 2] <- c.R; bytes.[o + 3] <- c.A
    let psi = ProcessStartInfo("ffmpeg")
    psi.UseShellExecute <- false
    psi.RedirectStandardInput <- true
    psi.RedirectStandardError <- true
    [ "-y"; "-f"; "rawvideo"; "-pixel_format"; "bgra"; "-video_size"; sprintf "%dx%d" fb.W fb.H
      "-i"; "pipe:0"; "-frames:v"; "1"; outPath ] |> List.iter psi.ArgumentList.Add
    let p = Process.Start psi
    p.StandardInput.BaseStream.Write(bytes, 0, bytes.Length)
    p.StandardInput.BaseStream.Flush(); p.StandardInput.Close()
    p.StandardError.ReadToEnd() |> ignore
    p.WaitForExit()

/// Build the root once, layout+paint at w×h, and write a PNG — for headless verification.
let shot (w: int) (h: int) (root: unit -> Element) (outPath: string) =
    Scheduler.requestFrame <- ignore
    let mutable rootEl = Unchecked.defaultof<Element>
    createRoot (fun _ -> rootEl <- root ()) |> ignore
    rootEl.Layout(BoxConstraints.tightWH (float w) (float h))
    flushLayout ()
    let cmds = Clear Wisp.Theme.Palette.bg :: rootEl.Paint(0.0, 0.0)
    writePng (Rbt.Renderer.Scene.render (Raster.create ()) w h cmds) outPath

/// Same as shot, but exercises retained GLES layers and the accelerated renderer.
let shotGl (w: int) (h: int) (root: unit -> Element) (outPath: string) =
    Scheduler.requestFrame <- ignore
    let mutable rootEl = Unchecked.defaultof<Element>
    createRoot (fun _ -> rootEl <- root ()) |> ignore
    rootEl.Layout(BoxConstraints.tightWH (float w) (float h))
    flushLayout ()
    let cmds = Clear Wisp.Theme.Palette.bg :: rootEl.Paint(0.0, 0.0)
    writePng (Rbt.Renderer.Scene.render (GlBackend.create ()) w h cmds) outPath
