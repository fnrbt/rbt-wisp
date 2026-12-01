module Wisp.Tk86Surfaces

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Raster

let face = Color.rgb 217uy 217uy 217uy

/// Classic label with its default 1px border and 1px internal padding.
let labelWith background foreground disabled get =
    let content = memo (fun () -> let s = get () in s, Tk86Button.layoutText s)
    Tk86Controls.surface
        (fun () -> let _,l = content.Value in l.Width+4,l.Height+4)
        (fun () -> content.Value, disabled ())
        (fun r ((s,layout),d) ->
            r.Rect(0,0,r.Width,r.Height,background)
            Tk86Button.drawLabel r layout s ((r.Width-layout.Width)/2) ((r.Height-layout.Height)/2+ascent) (if d then 0xa3a3a3 else foreground))

let label get = labelWith 0xd9d9d9 0 (fun () -> false) get

type Relief = Flat | Raised | Sunken

/// A one-pixel Tk frame around a retained child. Geometry (including the border)
/// is negotiated by padding, not inferred from the size of a cached image.
let frame relief child =
    let e = background face (if relief = Flat then child else padding 1. child)
    if relief <> Flat then
        let paint = e.PaintFn
        e.PaintFn <- fun e x y ->
            let w,h = e.Size.W,e.Size.H
            let light,dark = Color.white,Color.rgb 130uy 130uy 130uy
            let nw,se = if relief = Raised then light,dark else dark,light
            let cmds = paint e x y
            if w < 2. || h < 2. then cmds else
            cmds @ [FillRect(rect x y w 1.,nw); FillRect(rect x (y+1.) 1. (h-1.),nw)
                    FillRect(rect (x+w-1.) (y+1.) 1. (h-1.),se); FillRect(rect (x+1.) (y+h-1.) (w-2.) 1.,se)]
    e

/// Determinate horizontal ttk::progressbar, X11 "default" theme.
let progressbar length fraction =
    Tk86Controls.surface (fun () -> length,19) fraction (fun r value ->
        r.Rect(0,0,r.Width,r.Height,0xc3c3c3)
        Tk86Button.bevel r 0 0 r.Width r.Height 0xc3c3c3 true
        let w = int (max 0. (min 1. value) * float (max 0 (r.Width-2)))
        let h = r.Height-2
        if w > 0 && h > 0 then
            r.Rect(1,1,w,h,0x4a6984)
            Tk86Button.bevel r 1 1 w h 0x4a6984 false)

/// Surface a toolbar button's help in a status line after the pointer settles.
/// A detached or already-left target may not overwrite the next target's hint.
let statusHint (status: Signal<string>) message (element: Element) =
    let previous = element.OnHover
    let mutable generation = 0
    let mutable showing = false
    let reset () =
        generation <- generation + 1
        if showing && status.Peek() = message then status.Value <- ""
        showing <- false
    onCleanup reset
    element.OnHover <- Some(fun entered ->
        previous |> Option.iter (fun f -> f entered)
        reset ()
        if entered then
            let token = generation
            Host.setTimeout.Value 450 (fun () ->
                if generation = token then showing <- true; status.Value <- message))
    element
