module Wisp.Tk86Controls

open System
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout

/// A retained Wisp control; focus can be assigned by the containing shell's tab order.
type Control = { Element: Element; Focus: unit -> unit }
type EntryControl = { Control: Control; Select: int -> int -> unit }

// Paints depend on state and final constrained pixel size. Reuse the opaque image
// across parent redraws (including movement); do not round the layout constraints.
let internal surface measure state draw =
    let e = Element()
    let mutable requested = 0, 0
    let mutable image : Framebuffer option = None
    let mutable current = Unchecked.defaultof<_>
    effect (fun () ->
        let size = measure ()
        if size <> requested then
            requested <- size
            markNeedsLayout e) |> ignore
    effect (fun () ->
        current <- state ()
        image <- None
        requestPaint e) |> ignore
    e.LayoutFn <- fun e c ->
        let w, h = requested
        e.Size <- BoxConstraints.constrain c { W = float w; H = float h }
    e.PaintFn <- fun e x y ->
        let w, h = int (Math.Round e.Size.W), int (Math.Round e.Size.H)
        if w <= 0 || h <= 0 then [] else
        let fb =
            match image with
            | Some fb when fb.W = w && fb.H = h -> fb
            | _ ->
                use r = new Tk86Raster.Raster(w, h)
                draw r current
                let fb = r.ToFramebuffer()
                image <- Some fb
                fb
        [ Blit(fb, vec2 (Math.Round x) (Math.Round y), 1.0) ]
    e

let private focusControl id (e:Element) sink disabled =
    let focus () = Focus.focusRaw id sink
    e.TabFocus <- Some(id, fun () -> if disabled () then false else focus (); true)
    onCleanup (fun () -> if Focus.currentId.Peek() = id then Focus.blur ())
    { Element = e; Focus = focus }

let private push check label disabled selected invoke =
    let hover, held = signal false, signal false
    let id = Focus.newId ()
    let e =
        surface (fun () -> Tk86Button.measure (label ()) check)
            (fun () -> label (), hover.Value, held.Value, Focus.isFocused id, disabled (), selected ())
            (fun r (s, h, p, f, d, v) -> Tk86Button.paint r s check h (p && h) f d v)
    e.OnHover <- Some(fun inside -> hover.Value <- inside)
    e.OnPointer <- Some(fun k x y ->
        let inside = x >= 0. && y >= 0. && x < e.Size.W && y < e.Size.H
        batch (fun () ->
            hover.Value <- inside
            match k with
            | Down -> held.Value <- inside && not (disabled ()); if held.Peek() && check then invoke ()
            | Up ->
                let fire = held.Peek() && inside && not check && not (disabled ())
                held.Value <- false
                if fire then invoke ()
            | Move -> ()))
    let sink =
        { new IRawInputSink with
            member _.KeyDown(_, sym, _, _, _) =
                if sym = 0x20u && not (disabled ()) then invoke (); true else false
            member _.KeyUp(_, _, _, _, _) = ()
            member _.TextInput _ = ()
            member _.Blur() = held.Value <- false }
    focusControl id e sink disabled

let button label disabled invoke = push false label disabled (fun () -> false) invoke
let checkbutton label disabled (value: Signal<bool>) =
    push true label disabled (fun () -> value.Value) (fun () -> value.Update not)

// The edit bindings are shared by classic Entry and themed editable fields.
let internal entryWithSurface makeView indexAt (value: Signal<string>) disabled readOnly onKey onBlur =
    let id = Focus.newId ()
    let caret = signal (value.Peek().Length)
    let mutable anchor = caret.Peek()
    let range = signal None
    let clamp (i:int) = Math.Clamp(i, 0, value.Peek().Length)
    let select a b =
        let a, b = clamp a, clamp b
        anchor <- a
        range.Value <- if a = b then None else Some(min a b, max a b)
    let selection () = range.Value |> Option.map (fun (a,b) -> clamp a, clamp b)
    let e = makeView (fun () -> value.Value, Focus.isFocused id, disabled (), clamp caret.Value, selection ())
    let editable () = not (disabled () || readOnly ())
    let move i extend =
        batch (fun () ->
            select (if extend then anchor else i) i
            caret.Value <- clamp i)
    let replace a b (s:string) =
        batch (fun () ->
            value.Value <- value.Peek().Remove(a, b-a).Insert(a,s)
            move (a+s.Length) false)
    let insert s =
        if editable () then
            let c = clamp (caret.Peek())
            let a,b = selection () |> Option.defaultValue (c,c)
            replace a b s
    let selectedText () =
        selection () |> Option.map (fun (a,b) -> value.Peek().Substring(a, b-a))
    let sink =
        { new IRawInputSink with
            member _.TextInput s = insert s
            member _.Blur() = onBlur ()
            member _.KeyUp(_, _, _, _, _) = ()
            member _.KeyDown(_, sym, shift, ctrl, alt) =
                let s = value.Peek()
                let c = clamp (caret.Peek())
                let prev = if c > 1 && Char.IsSurrogatePair(s,c-2) then c-2 else max 0 (c-1)
                let next = if c+1 < s.Length && Char.IsSurrogatePair(s,c) then c+2 else min s.Length (c+1)
                match sym with
                | _ when onKey sym shift ctrl alt selectedText insert -> true
                | 0xff51u -> move prev shift; true
                | 0xff53u -> move next shift; true
                | 0xff50u -> move 0 shift; true
                | 0xff57u -> move s.Length shift; true
                | 0x61u | 0x41u when ctrl -> select 0 s.Length; true
                | 0xff08u | 0xffffu when editable () ->
                    let bounds = if sym = 0xff08u then prev,c else c,next
                    let a,b = selection () |> Option.defaultValue bounds
                    replace a b ""; true
                | _ when not ctrl && not alt && sym >= 0x20u && sym <= 0xffu -> insert (string (char sym)); true
                | _ when not ctrl && not alt && sym >>> 24 = 1u && System.Text.Rune.IsValid(int (sym &&& 0xffffffu)) ->
                    insert (Char.ConvertFromUtf32(int (sym &&& 0xffffffu))); true
                | _ -> false }
    let control = focusControl id e sink disabled
    e.OnPointer <- Some(fun kind x _ ->
        let i = indexAt (int (Math.Round e.Size.W)) (value.Peek()) (clamp (caret.Peek())) (int x)
        match kind with
        | Down -> control.Focus(); move i false
        | Move -> move i true
        | Up -> ())
    { Control = control; Select = select }, fun i -> move i false

/// An entry can handle shell commands before its normal edit bindings. The handler
/// can read the selection or replace it (replacement honors the disabled state).
let entryWithKeys columns value disabled onKey onBlur =
    let makeView state =
        surface (fun () -> Tk86Entry.measure columns) state
            (fun r (s, f, d, c, sel) -> Tk86Entry.paint r columns s f d c sel)
    entryWithSurface makeView Tk86Entry.indexAt value disabled (fun () -> false) onKey onBlur |> fst

/// Fixed-width entry, measured in zero glyphs. Selection endpoints are UTF-16 indices.
let entry columns value disabled =
    entryWithKeys columns value disabled (fun _ _ _ _ _ _ -> false) ignore
