module Wisp.Reactive

// A from-scratch SolidJS-style fine-grained reactive core.
//
//   - `signal`   : a readable/writable reactive value (equality-gated).
//   - `refSignal`: a reactive cell that always notifies on set (for reference/structural values
//                  where structural equality is undesirable — e.g. the document or a framebuffer).
//   - `memo`     : a cached derived value; recomputed lazily on read when a dependency changed.
//   - `effect`   : a side effect that re-runs when a dependency changes.
//   - `batch`    : coalesce many writes into a single effect flush.
//   - `untrack`  : read without subscribing.
//   - `createRoot` / `onCleanup` : an OWNER tree — disposing an owner tears down its child
//                  computations and runs their cleanups (so `show`/`forEach` can dispose subtrees).
//
// Components run ONCE: they read signals to set up `effect`/`memo` bindings; afterwards only those
// bindings re-run, never the whole tree. Memos are pull (recompute on read when stale); effects are
// push (scheduled when a source changes, run after ALL observers of that write are notified).

open System.Collections.Generic

/// A reactive source (signal or memo) a computation can subscribe to.
type ISource =
    abstract RemoveObserver: Node -> unit

/// A reactive computation (effect or memo). SolidJS "owner": tracks the sources it read (to
/// unsubscribe before re-running), its cleanups, and the child computations it owns.
and Node() =
    member val Run: unit -> unit = ignore with get, set
    member val Notify: unit -> unit = ignore with get, set
    member val Sources: ResizeArray<ISource> = ResizeArray() with get
    member val Cleanups: ResizeArray<unit -> unit> = ResizeArray() with get
    member val Owned: ResizeArray<Node> = ResizeArray() with get
    member val Disposed = false with get, set

[<AutoOpen>]
module private Runtime =
    let mutable currentListener: Node option = None
    let mutable currentOwner: Node option = None
    let mutable batchDepth = 0
    let pendingEffects = HashSet<Node>()
    let mutable flushing = false

    let rec dispose (n: Node) =
        if not n.Disposed then
            n.Disposed <- true
            for c in n.Owned do dispose c
            n.Owned.Clear()
            for c in n.Cleanups do c ()
            n.Cleanups.Clear()
            for s in n.Sources do s.RemoveObserver n
            n.Sources.Clear()

    /// Re-run a computation: drop old subscriptions/cleanups/children, then run `fn` with this node
    /// as the tracking listener + owner so its reads re-subscribe and its children re-nest.
    let runNode (n: Node) (fn: unit -> unit) =
        if not n.Disposed then
            for s in n.Sources do s.RemoveObserver n
            n.Sources.Clear()
            for c in n.Cleanups do c ()
            n.Cleanups.Clear()
            for c in n.Owned do dispose c
            n.Owned.Clear()
            let pl, po = currentListener, currentOwner
            currentListener <- Some n
            currentOwner <- Some n
            try fn ()
            finally
                currentListener <- pl
                currentOwner <- po

    /// Run scheduled effects until the queue drains (guarded against re-entrancy so a write made
    /// inside an effect just enqueues and is picked up by the running loop).
    let flush () =
        if not flushing then
            flushing <- true
            try
                while pendingEffects.Count > 0 do
                    let batch = Array.ofSeq pendingEffects
                    pendingEffects.Clear()
                    for n in batch do
                        if not n.Disposed then n.Run ()
            finally
                flushing <- false

    let subscribe (observers: HashSet<Node>) (src: ISource) =
        match currentListener with
        | Some l -> if observers.Add l then l.Sources.Add src
        | None -> ()

    let untrackWith (fn: unit -> 'a) : 'a =
        let prev = currentListener
        currentListener <- None
        try fn () finally currentListener <- prev

// ── signal ───────────────────────────────────────────────
type Signal<'T when 'T: equality>(initial: 'T) =
    let observers = HashSet<Node>()
    let mutable v = initial
    interface ISource with
        member _.RemoveObserver n = observers.Remove n |> ignore
    member this.Value
        with get () = subscribe observers (this :> ISource); v
        and set nv =
            if not (EqualityComparer<'T>.Default.Equals(v, nv)) then
                v <- nv
                for o in Array.ofSeq observers do o.Notify ()
                if batchDepth = 0 then flush ()
    member _.Peek() = v
    member this.Update(f: 'T -> 'T) = this.Value <- f v

/// A reactive cell that ALWAYS notifies on set (no equality gate) — for structural/reference values.
type RefSignal<'T>(initial: 'T) =
    let observers = HashSet<Node>()
    let mutable v = initial
    interface ISource with
        member _.RemoveObserver n = observers.Remove n |> ignore
    member this.Value
        with get () = subscribe observers (this :> ISource); v
        and set nv =
            v <- nv
            for o in Array.ofSeq observers do o.Notify ()
            if batchDepth = 0 then flush ()
    member _.Peek() = v
    member this.Update(f: 'T -> 'T) = this.Value <- f v

// ── memo (pull: recompute lazily on read when a dependency changed) ──
type Memo<'T when 'T: equality>(compute: unit -> 'T) =
    let observers = HashSet<Node>()
    let node = Node()
    let value = ref Unchecked.defaultof<'T>
    let mutable dirty = true
    do node.Notify <- fun () ->
        if not dirty then
            dirty <- true
            for o in Array.ofSeq observers do o.Notify ()   // propagate staleness downstream
    interface ISource with
        member _.RemoveObserver n = observers.Remove n |> ignore
    member private this.Recompute() =
        dirty <- false
        runNode node (fun () -> value.Value <- compute ())
    member this.Value =
        subscribe observers (this :> ISource)
        if dirty then this.Recompute()
        value.Value
    member this.Peek() =
        if dirty then untrackWith (fun () -> this.Recompute())
        value.Value

// ── public API ───────────────────────────────────────────
let signal (initial: 'T) = Signal<'T>(initial)
let refSignal (initial: 'T) = RefSignal<'T>(initial)
let memo (f: unit -> 'T) = Memo<'T>(f)

let untrack (fn: unit -> 'a) : 'a = untrackWith fn

let batch (fn: unit -> 'a) : 'a =
    batchDepth <- batchDepth + 1
    try fn ()
    finally
        batchDepth <- batchDepth - 1
        if batchDepth = 0 then flush ()

let onCleanup (fn: unit -> unit) =
    match currentOwner with Some o -> o.Cleanups.Add fn | None -> ()

/// Run a side effect now and re-run it whenever a signal/memo it read changes. Returns a disposer.
let effect (fn: unit -> unit) : unit -> unit =
    let node = Node()
    node.Notify <- fun () -> pendingEffects.Add node |> ignore   // flush is driven by the writer
    node.Run <- fun () -> runNode node fn
    match currentOwner with Some o -> o.Owned.Add node | None -> ()
    node.Run ()
    fun () -> dispose node

/// Establish an owner scope; `fn` receives a disposer that tears down everything created inside.
let createRoot (fn: (unit -> unit) -> 'a) : 'a =
    let node = Node()
    match currentOwner with Some o -> o.Owned.Add node | None -> ()
    let pl, po = currentListener, currentOwner
    currentListener <- None
    currentOwner <- Some node
    try fn (fun () -> dispose node)
    finally
        currentListener <- pl
        currentOwner <- po

/// Like `createRoot` but NOT registered under the current owner — its lifetime is managed manually
/// via the disposer. Used by list/conditional reconcilers (`forEach`/`show`) so per-item scopes
/// survive the reconciling effect's re-runs and are disposed only when their item is removed.
let createDetachedRoot (fn: (unit -> unit) -> 'a) : 'a =
    let node = Node()
    let pl, po = currentListener, currentOwner
    currentListener <- None
    currentOwner <- Some node
    try fn (fun () -> dispose node)
    finally
        currentListener <- pl
        currentOwner <- po
