module VideoEditApp

open System
open System.Diagnostics
open System.Threading.Tasks
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open VideoEdit
open VideoEdit.EditorUi

[<EntryPoint>]
let main argv =
    Fx.install (); Templates.install (); Theme.useBoldFont Theme.defaultBoldFontPath
    let docPath = argv |> Array.tryFind (fun (a: string) -> a.EndsWith ".sexp") |> Option.defaultValue "docs/features.sexp"
    let cfg, clip = Sexp.loadDoc (IO.File.ReadAllText docPath)
    let sourceLines = (IO.File.ReadAllText docPath).Replace("\t", "  ").Split('\n')
    let pw, ph = cfg.W, cfg.H
    let geom : Frame = { W = float pw; H = float ph }
    let total = float (duration clip)

    // Video frame renderer: persistent GL (fast), falling back to software raster. Called from the
    // preview canvas paint (UI thread); the editor window itself runs on raster, so there's one GL ctx.
    let renderFrame, backendName =
        let mk (t: float) = Clear cfg.Background :: eval geom clip (t * 1.0<s>)
        try
            let pb = GlBackend.createPersistent pw ph
            let r (t: float) = pb.Backend.Init pw ph; pb.Backend.Submit(mk t); pb.Backend.Finish() |> ignore; pb.Readback()
            r 0.0 |> ignore
            r, "GLES"
        with _ ->
            let bk = Raster.create ()
            (fun (t: float) -> Rbt.Renderer.Scene.render bk pw ph (mk t)), "sw"

    let doRender (st: VState) =
        if not (st.Rendering.Peek()) then
            let _, (rw, rh) = st.ResPresets.[st.DRes.Peek()]
            let _, fps = st.FpsPresets.[st.DFps.Peek()]
            let _, (crf, preset) = st.QualPresets.[st.DQual.Peek()]
            let outp = "out/" + IO.Path.GetFileNameWithoutExtension st.DocPath + ".mp4"
            let rc : RenderConfig = { W = rw; H = rh; Fps = fps; Background = st.Cfg.Background; Output = outp; Crf = crf; Preset = preset }
            st.Rendering.Value <- true
            st.RenderMsg.Value <- sprintf "Rendering  %d×%d  %dfps …" rw rh fps
            IO.Directory.CreateDirectory "out" |> ignore
            Task.Run(fun () ->
                (try renderToMp4 rc st.Clip; st.RenderMsg.Value <- "✓  wrote " + outp
                 with e -> st.RenderMsg.Value <- "✗  " + e.Message)
                st.Rendering.Value <- false
                Wisp.Host.uiPost.Value (fun () -> Scheduler.requestFrame ())) |> ignore

    let state : VState =
        { Cfg = cfg; Clip = clip; Total = total; Geom = geom; DocPath = docPath; SourceLines = sourceLines
          TlRoot = TimelineView.build clip; BackendName = backendName; Pw = pw; Ph = ph
          RenderFrame = renderFrame; DoRender = doRender
          ResPresets = [| "Source", (cfg.W, cfg.H); "1080p", (1920, 1080); "720p", (1280, 720); "480p", (854, 480) |]
          FpsPresets = [| "Source", cfg.Fps; "30", 30; "60", 60 |]
          QualPresets = [| "High", (18, "slow"); "Medium", (20, "medium"); "Fast", (23, "veryfast") |]
          Collapsed = signal (TimelineView.initialCollapsed 1 (TimelineView.build clip))
          Playhead = signal 0.0; Playing = signal false; Zoom = signal 0.0; Pan = signal 0.0
          Tab = signal 0; Input = signal ""
          Messages =
              refSignal
                  [ { Role = "you"; Body = "make the opening punchier"; Diff = None }
                    { Role = "assistant"; Body = "Tightened the intro crossfade and added a flash on the title card."; Diff = Some "~ crossfade 0.7s → 0.4s    + THE DEEP  fx:flash" }
                    { Role = "you"; Body = "the grid section should pop more"; Diff = None }
                    { Role = "assistant"; Body = "Bumped its saturation and switched the accent to cyan."; Diff = Some "~ THE GRID.accent #FFD200 → #00EAFF    ~ fx:saturate 1.12 → 1.4" } ]
          ChatScroll = signal 0.0; SrcScroll = signal 0.0
          Dialog = signal false; DRes = signal 0; DFps = signal 0; DQual = signal 0
          RenderMsg = signal ""; Rendering = signal false; MenuOpen = signal -1
          LastTimelineW = 1000.0; Dragging = signal 0; DragLastX = signal 0.0
          TogglePlay = ignore }

    // ── headless shot (raster window + GL frame) ──
    match Array.tryFindIndex ((=) "--shot") argv with
    | Some si ->
        let out = argv.[si + 1]
        let t = (if argv.Length > si + 2 then (match Double.TryParse argv.[si + 2] with true, v -> v | _ -> 6.0) else 6.0)
        state.Playhead.Value <- max 0.0 (min (total - 0.001) t)
        if Array.contains "--dialog" argv then state.Dialog.Value <- true
        Wisp.Host.shot 1500 940 (fun () -> EditorUi.view state) out
        printfn "wrote %s" out
        0
    | None ->

    // ── playback clock: a UI-thread pump (self-reschedules via the host's setTimeout while playing,
    // so the window's non-thread-safe timer list is only touched from the event loop) ──
    let sw = Stopwatch.StartNew()
    let mutable lastWall = 0.0
    let period = max 8 (1000 / cfg.Fps)
    let rec pump () =
        if state.Playing.Peek() then
            let now = sw.Elapsed.TotalSeconds
            let dt = now - lastWall
            lastWall <- now
            let nh = state.Playhead.Peek() + dt
            state.Playhead.Value <- (if nh >= total then 0.0 else nh)
            Wisp.Host.setTimeout.Value period pump
    let togglePlay () =
        let np = not (state.Playing.Peek())
        state.Playing.Value <- np
        if np then lastWall <- sw.Elapsed.TotalSeconds; pump ()
    state.TogglePlay <- togglePlay

    // ── keyboard (transport + dialog; chat typing is routed to the focused field by Wisp) ──
    Wisp.Host.keyHandler.Value <- fun kc shift ctrl _alt ->
        if state.Dialog.Peek() then
            if kc = 9 then state.Dialog.Value <- false
            elif kc = 36 then doRender state
        elif kc = 27 && ctrl then state.Dialog.Value <- true                                            // Ctrl+R
        elif kc = 65 then togglePlay ()                                                                 // Space
        elif kc = 113 then state.Playhead.Value <- max 0.0 (state.Playhead.Peek() - 1.0 / float cfg.Fps) // ←
        elif kc = 114 then state.Playhead.Value <- min (total - 0.001) (state.Playhead.Peek() + 1.0 / float cfg.Fps) // →
        elif kc = 110 then state.Playhead.Value <- 0.0                                                   // Home

    eprintfn "[videoedit] %s  backend=%s  %.1fs" docPath backendName total
    Wisp.Host.run "VideoEdit — Wisp" 1500 940 (fun () -> EditorUi.view state)
    0
