module Wisp.Host

// Hosts a Wisp app on a Platform window. The root component runs ONCE (inside an owner scope) to
// build the retained element tree; thereafter only reactive bindings update it. Each frame:
// (re)constrain the root to the window, flush dirty relayout boundaries, paint the whole tree.

open System
open System.IO
open System.Diagnostics
open System.Runtime.InteropServices
open Rbt.Renderer
open Rbt.Platform
open Rbt.Platform.X11Window
open Rbt.Platform.WaylandWindow
open Wisp.Reactive
open Wisp.Layout

/// App-level key handler: (keycode, shift, ctrl, alt). The app sets this before `run`.
let keyHandler : (int -> bool -> bool -> bool -> unit) ref = ref (fun _ _ _ _ -> ())

/// Whether the hosted window currently has keyboard focus.
let windowFocused = signal true

/// Marshal a callback onto the UI/event-loop thread (for background work — e.g. async rendering).
/// Defaults to running inline (headless); window hosts drain posts on the UI thread.
let uiPost : ((unit -> unit) -> unit) ref = ref (fun f -> f ())

/// Schedule a callback on the UI thread after `ms` (for animation pumps driven on-thread, so the
/// window's non-thread-safe timer list is only touched from the loop). Defaults to inline (headless).
let setTimeout : (int -> (unit -> unit) -> unit) ref = ref (fun _ f -> f ())

let createWindow (title: string) (w: int) (h: int) : IWindow =
    let wayland = Environment.GetEnvironmentVariable "WAYLAND_DISPLAY"
    if not (String.IsNullOrEmpty wayland) then
        WaylandWindow.Create(title, w, h)
    else X11Window.Create(title, w, h)


let rec private absPos (e: Element) : float * float =
    match e.Parent with
    | Some p -> let px, py = absPos p in px + e.X, py + e.Y
    | None -> e.X, e.Y

/// Returns true only when the command tree requires a GLES context (retained GLES layer,
/// GPU shader fill, or external GL texture blit) and cannot be rendered directly into SHM.
let rec private needsOffscreenGl (cmds: Cmd list) : bool =
    let rec anyCmd = function
        | [] -> false
        | RetainedGlesLayer _ :: _ | ShaderFill _ :: _
        | BlitExternalTexture _ :: _ | BlitTexture _ :: _ -> true
        | Group (_, _, children) :: rest
        | Group3D (_, _, children) :: rest
        | WithShape (_, children) :: rest
        | Clip (_, _, children) :: rest
        | Filtered (_, children) :: rest
        | Mask (_, children) :: rest
        | SaveRestore children :: rest
        | Blend (_, children) :: rest
        | AntiAlias (_, children) :: rest
        | BackdropFilter (_, _, _, children) :: rest
        | TransparencyGroup (_, _, _, _, _, children) :: rest
        | ColorManagedGroup (_, _, _, _, _, _, children) :: rest
        | ColorManagedGroup4 (_, _, _, _, _, _, children) :: rest -> anyCmd children || anyCmd rest
        | _ :: rest -> anyCmd rest
    anyCmd cmds

/// Build the root once and run the window loop. Accelerated mode requests zero-copy
/// GL-direct DMABUF presentation on WaylandWindow and avoids full-frame CPU readback
/// + staging Blit copies whenever the window can present cmds directly.
let private runWith (accelerated: bool) (win: IWindow) (w: int) (h: int) (root: unit -> Element) =
    if accelerated then
        match win with
        | :? WaylandWindow as wayland -> wayland.RequestGlDirect(true)
        | _ -> ()
    use symbols = new Keyboard.X11Symbols()
    let resolve kc sym shift ctrl alt =
        match win with
        | :? X11Window -> symbols.Resolve(kc, sym, shift, ctrl, alt)
        | _ -> sym
    Scheduler.requestFrame <- fun () -> win.RequestRedraw()
    // SetTimeout mutates the native event loop; it cannot be registered by a PTY reader thread.
    let posted = System.Collections.Concurrent.ConcurrentQueue<unit -> unit>()
    uiPost.Value <- fun f -> posted.Enqueue f; win.RequestRedraw()
    setTimeout.Value <- fun ms f -> win.SetTimeout(ms, f) |> ignore
    let rootEl, disposeRoot = createRoot (fun dispose -> root (), dispose)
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
                | Some(RawBinding (:? IPhysicalKeySink)) -> ()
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

    // X11 uses button detail minus one; Wayland uses BTN_* minus BTN_LEFT.
    let secondaryButton = match win with :? WaylandWindow -> 1 | _ -> 2
    let onInput (ev: InputEvent) =
        match ev with
        | MouseButton(0, pressed, x, y) ->
            mx <- x; my <- y; dispatch (if pressed then Down else Up) x y
            if pressed then
                match win, Focus.binding with
                | (:? WaylandWindow as wayland), Some(RawBinding (:? IPhysicalKeySink)) -> wayland.DisableTextInput()
                | (:? WaylandWindow as wayland), Some _ -> wayland.EnableTextInput(int x, int y, 1, 1)
                | (:? WaylandWindow as wayland), None -> wayland.DisableTextInput()
                | _ -> ()
            win.RequestRedraw()
        | MouseButton(b, true, x, y) when b = secondaryButton ->
            mx <- x; my <- y
            dispatchContextMenu rootEl x y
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
            let keysym = resolve kc keysym shift ctrl alt
            let wayland = match win with :? WaylandWindow -> true | _ -> false
            if not wayland && (kc = 50 || kc = 62) then shift <- true
            elif not wayland && (kc = 37 || kc = 105) then ctrl <- true
            elif not wayland && (kc = 64 || kc = 108) then alt <- true
            elif wayland && keysym >= 0xffe1u && keysym <= 0xffeeu then ()
            elif Keyboard.preview rootEl kc keysym shift ctrl alt then win.RequestRedraw()
            elif (keysym = 0xff09u || keysym = 0xfe20u) && Keyboard.traverse rootEl shift then win.RequestRedraw()
            else
                match Focus.binding with
                | Some(RawBinding sink) ->
                    sink.KeyDown(kc, keysym, shift, ctrl, alt) |> ignore
                    win.RequestRedraw()
                | Some(TextBinding(v, onKey)) when not ctrl ->
                    let keyName =
                        match keysym with
                        | 0xff08u -> "Backspace" | 0xff0du -> "Enter" | 0xff1bu -> "Escape"
                        | 0xff09u | 0xfe20u -> "Tab" | 0xffffu -> "Delete"
                        | 0xff50u -> "Home" | 0xff57u -> "End" | 0xff52u -> "ArrowUp"
                        | 0xff54u -> "ArrowDown" | 0xff51u -> "ArrowLeft" | 0xff53u -> "ArrowRight"
                        | _ -> defaultArg (Keyboard.textOfKeysym keysym) ""
                    if keyName <> "" then
                        if not (onKey keyName shift) then
                            match keyName with
                            | "Backspace" -> if v.Peek().Length > 0 then v.Value <- v.Peek().Substring(0, v.Peek().Length - 1)
                            | "Escape" -> Focus.blur ()
                            | c when c.Length = 1 || Keyboard.textOfKeysym keysym = Some c -> v.Value <- v.Peek() + c
                            | _ -> ()
                        win.RequestRedraw()
                | _ -> keyHandler.Value kc shift ctrl alt; win.RequestRedraw()
        | KeyUp(kc, keysym) ->
            let keysym = resolve kc keysym shift ctrl alt
            match Focus.binding with
            | Some(RawBinding sink) -> sink.KeyUp(kc, keysym, shift, ctrl, alt)
            | _ -> ()
            if (match win with :? WaylandWindow -> false | _ -> true) then
                if kc = 50 || kc = 62 then shift <- false
                elif kc = 37 || kc = 105 then ctrl <- false
                elif kc = 64 || kc = 108 then alt <- false
        | ModifiersChanged(s, c, a) -> shift <- s; ctrl <- c; alt <- a
        | FocusChange focused ->
            windowFocused.Value <- focused
            if not focused then shift <- false; ctrl <- false; alt <- false
        | Resize(nw, nh) -> curW <- nw; curH <- nh; rootEl.NeedsLayout <- true; win.RequestRedraw()
        | Close -> win.Close()
        | _ -> ()

    let onRender (rw: int) (rh: int) : Cmd list =
        let mutable action = Unchecked.defaultof<unit -> unit>
        let mutable budget = 128
        while budget > 0 && posted.TryDequeue(&action) do
            action ()
            budget <- budget - 1
        if not posted.IsEmpty then win.RequestRedraw()
        if rw <> curW || rh <> curH then curW <- rw; curH <- rh; rootEl.NeedsLayout <- true
        rootEl.Layout(BoxConstraints.tightWH (float rw) (float rh))
        flushLayout ()
        let cmds = Clear Wisp.Theme.Palette.bg :: rootEl.Paint(0.0, 0.0)
        if accelerated then
            let glDirect =
                match win with
                | :? WaylandWindow as wayland -> wayland.GlDirectActive
                | _ -> false
            if glDirect || not (needsOffscreenGl cmds) then
                // Zero-copy present: WaylandWindow.RenderFrameGlDirect renders straight to
                // GBM/DMABUF, and SHM windows render straight into the mapped SHM pool via InitInto.
                cmds
            else
                // Only fall back to offscreen pbuffer GL when a non-GL-direct window actually
                // contains RetainedGlesLayer/ShaderFill commands.
                ensureGl rw rh
                let backend = gl.Value
                backend.Backend.Init rw rh
                backend.Backend.Submit cmds
                backend.Backend.Finish() |> ignore
                [ Blit(backend.Readback(), vec2 0.0 0.0, 1.0) ]
        else cmds

    try win.Run(onInput, onRender)
    finally
        disposeRoot ()
        match gl with Some backend -> backend.Destroy() | None -> ()

/// Software Wisp host for an application which owns its native window lifetime.
let runWindow win w h root = runWith false win w h root
let run title w h root = runWindow (createWindow title w h) w h root
let runAccelerated title w h root = runWith true (createWindow title w h) w h root

// ── headless screenshot (layout+paint to PNG, no window) ──
let private writePng (fb: Framebuffer) (outPath: string) =
    let dir = Path.GetDirectoryName outPath
    if not (String.IsNullOrEmpty dir) then Directory.CreateDirectory dir |> ignore
    let n = fb.W * fb.H
    let byteLen = n * 4
    let bytes = System.Buffers.ArrayPool<byte>.Shared.Rent(byteLen)
    try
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
        use p = Process.Start psi
        p.StandardInput.BaseStream.Write(bytes, 0, byteLen)
        p.StandardInput.BaseStream.Flush(); p.StandardInput.Close()
        p.StandardError.ReadToEnd() |> ignore
        p.WaitForExit()
    finally
        System.Buffers.ArrayPool<byte>.Shared.Return(bytes)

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
