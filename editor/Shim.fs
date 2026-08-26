module Editor.Shim

// Tiny platform shim for the ported editor: the bits FSharpService/EditorState relied on from
// Composit's `Platform` (a monotonic clock, a one-shot timer for debounced background F# checking,
// and a redraw request). Wired to Wisp by the host (`requestRedraw`).

open System.Collections.Generic

/// Monotonic seconds since process start (replaces Composit's `Rbt.Widgets.Platform.now`).
let private sw = System.Diagnostics.Stopwatch.StartNew()
let now () : float = sw.Elapsed.TotalSeconds

/// Request a UI repaint. The host wires this to Wisp's scheduler (marshalled onto the UI thread).
let mutable requestRedraw : unit -> unit = ignore

// One-shot timers (replaces Composit's `Rbt.Widgets.Platform.setTimeout`/`clearTimeout`). The callback fires on a
// thread-pool thread; callers already do their heavy work on the pool and only touch signals + redraw.
let private gate = obj ()
let private timers = Dictionary<int, System.Threading.Timer>()
let mutable private nextId = 1

let setTimeout (ms: int) (cb: unit -> unit) : int =
    lock gate (fun () ->
        let id = nextId
        nextId <- nextId + 1
        let t = new System.Threading.Timer((fun _ -> lock gate (fun () -> timers.Remove id |> ignore); cb ()), null, ms, System.Threading.Timeout.Infinite)
        timers.[id] <- t
        id)

let clearTimeout (id: int) =
    lock gate (fun () ->
        match timers.TryGetValue id with
        | true, t -> t.Dispose(); timers.Remove id |> ignore
        | _ -> ())
