module WispDemo

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Widgets
open Wisp.Theme

// A build counter proves components run ONCE (never re-invoked on state change).
let builds = ref 0

let private counterRow (n: Signal<int>) : Element =
    incr builds
    rowA MStart CCenter Spacing.md [
        button "-" (fun () -> n.Value <- n.Value - 1)
        roundedBackground Radius.md Palette.surfaceHigh
            (sizedBox 90.0 40.0 (center (textf FontSize.lg Palette.text false (fun () -> string n.Value))))
        button "+" (fun () -> n.Value <- n.Value + 1)
    ]

let app (a: Signal<int>) (b: Signal<int>) : Element =
    background Palette.bg
        (padding Spacing.xl
            (columnA MStart CStretch Spacing.lg [
                title "Wisp — SolidJS reactivity + Flutter layout"
                divider ()
                panel (columnA MStart CStretch Spacing.md [ label "Counter A"; counterRow a ])
                panel (columnA MStart CStretch Spacing.md [ label "Counter B"; counterRow b ])
                labelDim "Incrementing A relayouts only A's value box — not the whole tree."
            ]))

// ── headless verification of the model ───────────────────
let mutable passed = 0
let mutable failed = 0
let check name cond =
    if cond then passed <- passed + 1; printfn "  ok   %s" name
    else failed <- failed + 1; printfn "  FAIL %s" name

let runTests () =
    let a = signal 0
    let b = signal 0
    builds.Value <- 0
    let mutable root = Unchecked.defaultof<Element>
    createRoot (fun _ -> root <- app a b) |> ignore
    check "components built once each (A + B)" (builds.Value = 2)

    root.Layout(BoxConstraints.tightWH 900.0 600.0)
    flushLayout ()                       // drain any construction-time dirties
    let initialPasses = layoutPasses ()
    check "initial layout touches the whole tree" (initialPasses >= 10)

    // a no-op frame must do zero layout work
    resetLayoutPasses ()
    root.Layout(BoxConstraints.tightWH 900.0 600.0)
    flushLayout ()
    check "idle frame does no layout" (layoutPasses () = 0)

    // changing A must relayout only A's value box (its relayout boundary), not the whole tree
    resetLayoutPasses ()
    a.Value <- 1
    flushLayout ()
    let afterA = layoutPasses ()
    check "A change updates something" (afterA > 0)
    check (sprintf "A change is localized (%d passes, expected <=3)" afterA) (afterA <= 3)

    // components were NOT re-invoked by the state change
    check "components still built only twice after change" (builds.Value = 2)

    // changing A again is equally cheap (B untouched)
    resetLayoutPasses ()
    a.Value <- 2
    flushLayout ()
    check (sprintf "second A change equally localized (%d)" (layoutPasses ())) (layoutPasses () <= 3)

    printfn ""
    printfn "Wisp Phase 1: %d passed, %d failed" passed failed
    if failed = 0 then 0 else 1

[<EntryPoint>]
let main argv =
    match Array.toList argv with
    | "--shot" :: path :: _ ->
        let w, h = 900, 600
        Wisp.Host.shot w h (fun () -> app (signal 0) (signal 7)) path
        printfn "wrote %s" path
        0
    | "--window" :: _ ->
        Wisp.Host.run "Wisp Demo" 900 600 (fun () -> app (signal 0) (signal 0))
        0
    | _ -> runTests ()
