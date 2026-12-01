module FormsDemo

open System
open System.Globalization
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Forms
open Wisp.Tk86Combo

let private color (rgb:int) = Color.rgb (byte (rgb >>> 16)) (byte (rgb >>> 8)) (byte rgb)

let demo overlays : Element =
    let paper = signal "Letter"
    let orientation = signal "Portrait"
    let margin = signal 12M
    let zoom = signal "85%"
    let accent = signal 0x397aaf
    let applied = signal None
    let status = signal "Ready to apply print settings."
    let enabled () = false
    let ink, hint, gray = color 0x202020, color 0x555555, color 0xd9d9d9
    let mark field (s:Signal<_>) v = s.Value <- v; status.Value <- field + " changed — apply to keep the new settings."
    let formats =
        [| { Value = "Letter"; Label = "US Letter"; Enabled = true }
           { Value = "A4"; Label = "A4"; Enabled = true }
           { Value = "Legal"; Label = "US Legal"; Enabled = true }
           { Value = "A3"; Label = "A3 (not loaded)"; Enabled = false } |]
    let format = select overlays 14 (fun () -> formats) (fun () -> paper.Value) enabled (mark "Paper" paper)
    let orient name = radio (fun () -> name) name (fun () -> orientation.Value) enabled (mark "Orientation" orientation)
    let portrait, landscape = orient "Portrait", orient "Landscape"
    let offset = spinbox 5 5M 30M 0.5M (fun () -> margin.Value) enabled (mark "Margin" margin)
    let percent (n:int) = n.ToString(CultureInfo.InvariantCulture) + "%"
    let parseZoom (s:string) =
        let s = s.Trim().AsSpan()
        let digits = if s.EndsWith("%".AsSpan()) then s.Slice(0,s.Length-1) else s
        match Int32.TryParse(digits,NumberStyles.None,CultureInfo.InvariantCulture) with
        | true, n when n >= 25 && n <= 100 -> Some (percent n)
        | _ -> None
    let zoomLevels = [| "25%"; "50%"; "75%"; "85%"; "100%" |]
    let size = combobox overlays 10 10 (Editable parseZoom) (fun () -> zoomLevels) (fun () -> zoom.Value) enabled (mark "Scaling" zoom)
    let zoomScale = memo (fun () ->
        let z = zoom.Value
        float (Int32.Parse(z.AsSpan(0,z.Length-1),CultureInfo.InvariantCulture)) / 100.)
    let theme = colorChooser (fun () -> accent.Value) enabled (mark "Cover color" accent)
    let apply = button (fun () -> "Apply settings") (fun () -> not (offset.Valid() && size.Valid())) (fun () ->
        if offset.Commit() && size.Commit() then
            applied.Value <- Some(paper.Peek(), orientation.Peek(), margin.Peek(), zoom.Peek(), accent.Peek())
            status.Value <- "Print settings applied.")
    let reset = button (fun () -> "Restore defaults") enabled (fun () ->
        batch (fun () ->
            paper.Value <- "Letter"; orientation.Value <- "Portrait"; margin.Value <- 12M
            offset.Draft.Value <- "12"; zoom.Value <- "85%"; size.Cancel(); accent.Value <- 0x397aaf
            status.Value <- "Defaults restored — apply to use them."))
    let label name = fixedWidth 95. (text 12. ink name)
    let field name e = rowA MStart CCenter 8. [label name; e]
    let options =
        columnA MStart CStart 8. [
            textBold 20. ink "Print setup"
            text 12. hint "Q4 Planning Brief / Layout and output"
            field "Paper size" format.Element
            field "Orientation" (rowA MStart CCenter 4. [portrait.Element;landscape.Element])
            field "Margin (mm)" (rowA MStart CCenter 8. [
                offset.Control.Element
                textf 12. hint false (fun () -> if offset.Valid() then "5–30 mm" else "Enter a margin from 5 to 30 mm") ])
            field "Scaling" (rowA MStart CCenter 7. [
                padXY 0. 1. size.Control.Element
                textf 12. hint false (fun () -> if size.Valid() then "25–100%" else "Enter a zoom from 25% to 100%") ])
            field "Cover color" theme.Element
            rowA MStart CCenter 7. [apply.Element;reset.Element] ]
    let drawText x y point c bold s =
        let font = if bold then Font.bold () else Font.regular ()
        DrawGlyphs(vec2 x (y + Text.ascender font point), Text.layout font point s, Solid c)
    let preview = canvas 335. 352. (fun x y w h ->
        let p, o, a, m = paper.Peek(), orientation.Peek(), accent.Peek(), float (margin.Peek())
        let summary =
            match applied.Peek() with
            | Some (paper, orientation, margin, scale, accent) ->
                sprintf "Applied: %s · %s · %M mm · %s · #%06X" paper orientation margin scale accent
            | None -> "No settings applied yet."
        let landscape = o = "Landscape"
        let paperW, paperH =
            match p,landscape with
            | "Legal", true -> 258.,163. | "Legal", false -> 163.,258.
            | "A4", true -> 245.,174. | "A4", false -> 174.,245.
            | _, true -> 238.,183. | _, false -> 183.,238.
        let px,py = x+(w-paperW)*0.5, y+45.+(266.-paperH)*0.5
        let scale = zoomScale.Peek()
        let inset = 8. + m * 0.65
        let bodyW = (paperW-2.*inset) * scale
        let lineH = 11.*scale
        [ yield FillRect(rect x y w h, color 0xbdbdbd)
          yield drawText (x+12.) (y+11.) 12. ink true "Page preview"
          yield FillRect(rect (px+4.) (py+4.) paperW paperH, color 0x949494)
          yield FillRect(rect px py paperW paperH, color 0xffffff)
          yield FillRect(rect (px+inset) (py+inset) bodyW (21.*scale), color a)
          yield drawText (px+inset) (py+inset+7.+21.*scale) (max 5. (15.*scale)) ink true "Q4 Planning Brief"
          for i in 0 .. 6 do
              yield FillRect(rect (px+inset) (py+inset+27.+29.*scale+float i*lineH) (bodyW*(if i%3=2 then 0.61 else 1.)) 2., color 0xc7c7c7)
          yield drawText (x+12.) (y+h-42.) 11. ink false (sprintf "%s  ·  %s  ·  %g mm margins" p o m)
          yield drawText (x+12.) (y+h-24.) 11. hint false summary ])
    effect (fun () ->
        let _ = paper.Value, orientation.Value, zoom.Value, accent.Value, margin.Value, applied.Value
        Scheduler.requestFrame()) |> ignore
    background gray (padding 14. (columnA MStart CStart 12. [
        rowA MStart CStart 25. [fixedWidth 430. options; preview]
        textf 12. ink false (fun () -> status.Value) ]))
