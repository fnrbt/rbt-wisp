module Wisp.Tests

open Wisp.Reactive
open Wisp.Layout

let mutable passed = 0
let mutable failed = 0
let check name cond =
    if cond then passed <- passed + 1; printfn "  ok   %s" name
    else failed <- failed + 1; printfn "  FAIL %s" name

[<EntryPoint>]
let main _ =
    // 1. effect runs once initially, re-runs on dependency change
    (   let a = signal 1
        let runs = ref 0
        let seen = ref 0
        effect (fun () -> incr runs; seen.Value <- a.Value) |> ignore
        check "effect runs initially" (runs.Value = 1 && seen.Value = 1)
        a.Value <- 2
        check "effect re-runs on dep change" (runs.Value = 2 && seen.Value = 2)
        a.Value <- 2
        check "effect does NOT re-run when value unchanged (equality gate)" (runs.Value = 2))

    // 2. fine-grained: an effect reading only `a` must NOT re-run when unrelated `b` changes
    (   let a = signal 0
        let b = signal 0
        let runs = ref 0
        effect (fun () -> incr runs; a.Value |> ignore) |> ignore
        b.Value <- 99
        check "fine-grained: unrelated signal does not re-run effect" (runs.Value = 1)
        a.Value <- 1
        check "fine-grained: subscribed signal does re-run effect" (runs.Value = 2))

    // 3. memo caches: recomputes only when a dependency changed
    (   let a = signal 2
        let computeCount = ref 0
        let m = memo (fun () -> incr computeCount; a.Value * 10)
        check "memo not computed until read" (computeCount.Value = 0)
        check "memo value" (m.Value = 20 && computeCount.Value = 1)
        check "memo cached on repeat read" (m.Value = 20 && computeCount.Value = 1)
        a.Value <- 3
        check "memo recomputes after dep change (on read)" (m.Value = 30 && computeCount.Value = 2))

    // 4. memo + effect: effect re-runs with the memo's new value; diamond runs effect once
    (   let a = signal 1
        let b = memo (fun () -> a.Value + 1)
        let c = memo (fun () -> a.Value * 2)
        let effRuns = ref 0
        let sum = ref 0
        effect (fun () -> incr effRuns; sum.Value <- b.Value + c.Value) |> ignore
        check "diamond effect initial" (effRuns.Value = 1 && sum.Value = (1 + 1) + (1 * 2))
        a.Value <- 5
        check "diamond effect runs once per write" (effRuns.Value = 2)
        check "diamond effect sees consistent values" (sum.Value = (5 + 1) + (5 * 2)))

    // 5. batch coalesces writes into one flush
    (   let a = signal 0
        let b = signal 0
        let runs = ref 0
        effect (fun () -> incr runs; a.Value + b.Value |> ignore) |> ignore
        runs.Value <- 0
        batch (fun () -> a.Value <- 1; b.Value <- 1)
        check "batch coalesces into a single effect run" (runs.Value = 1))

    // 6. effect cleanup runs on re-run and on dispose; disposed effect stops reacting
    (   let a = signal 0
        let cleanups = ref 0
        let runs = ref 0
        let d = effect (fun () -> incr runs; a.Value |> ignore; onCleanup (fun () -> incr cleanups))
        a.Value <- 1
        check "cleanup runs before re-run" (cleanups.Value = 1 && runs.Value = 2)
        d ()
        check "cleanup runs on dispose" (cleanups.Value = 2)
        a.Value <- 2
        check "disposed effect does not re-run" (runs.Value = 2))

    // 7. owner tree: disposing the root tears down nested effects + runs their cleanups
    (   let a = signal 0
        let innerRuns = ref 0
        let innerCleanups = ref 0
        let d = createRoot (fun dispose ->
                    effect (fun () -> incr innerRuns; a.Value |> ignore; onCleanup (fun () -> incr innerCleanups)) |> ignore
                    dispose)
        a.Value <- 1
        check "nested effect reacts before root dispose" (innerRuns.Value = 2)
        // cleanup already ran once (before the re-run), per SolidJS semantics
        check "cleanup ran before re-run" (innerCleanups.Value = 1)
        d ()
        check "root dispose runs nested cleanup (total 2)" (innerCleanups.Value = 2)
        a.Value <- 2
        check "root dispose stops nested effect" (innerRuns.Value = 2))

    // 8. untrack reads without subscribing
    (   let a = signal 0
        let runs = ref 0
        effect (fun () -> incr runs; untrack (fun () -> a.Value) |> ignore) |> ignore
        a.Value <- 1
        check "untrack read does not subscribe" (runs.Value = 1))

    // Dirty layout and explicit paint requests must stay with their owning root.
    (   let a, b, child = Element(), Element(), Element()
        let mutable paintsA, paintsB, fallback = 0, 0, 0
        a.OnInvalidate <- Some(fun () -> paintsA <- paintsA + 1)
        b.OnInvalidate <- Some(fun () -> paintsB <- paintsB + 1)
        Scheduler.requestFrame <- fun () -> fallback <- fallback + 1
        child.Parent <- Some a
        a.Children.Add child
        a.Layout(BoxConstraints.tightWH 10. 10.)
        b.Layout(BoxConstraints.tightWH 10. 10.)
        child.Layout(BoxConstraints.tightWH 1. 1.)
        markNeedsLayout child
        requestPaint b
        check "independent roots receive only their own invalidations" (paintsA = 1 && paintsB = 1 && fallback = 0)
        flushLayout ()
        child.Parent <- None
        requestPaint child
        check "unowned paint uses standalone scheduler" (fallback = 1)
        Scheduler.requestFrame <- ignore)

    (   let visible = signal true
        let container = show (fun () -> visible.Value) Element
        container.Layout(BoxConstraints.tightWH 10. 10.)
        let child = container.Children.[0]
        markNeedsLayout child
        visible.Value <- false
        check "removed child cannot leave a dirty boundary" (child.Parent.IsNone && not (Scheduler.Dirty.Contains child))
        flushLayout ())

    printfn ""
    printfn "Wisp.Reactive: %d passed, %d failed" passed failed
    if failed = 0 then 0 else 1
