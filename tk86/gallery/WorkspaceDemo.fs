module WorkspaceDemo

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Tk86Workspace
open Wisp.Tk86Raster

let demo () : Element =
    let page = signal 0
    let openSection = signal true
    let outlineSelection = signal 0
    let pageScroll = scrollModel ()
    let outlineScroll = scrollModel ()
    let xScroll, yScroll = scrollModel (), scrollModel ()
    let sections = ReviewDocument.titles
    let rows () =
        [| yield { Label = "Document outline"; Depth = 0; HasChildren = true; Expanded = openSection.Value }
           if openSection.Value then
               for name in sections do
                   yield { Label = name; Depth = 1; HasChildren = false; Expanded = false } |]
    let choose n =
        page.Value <- n
        scrollTo yScroll (float n * 720.)
    let tree = outline rows outlineSelection outlineScroll (fun _ -> openSection.Update not)
    effect (fun () ->
        let selected = outlineSelection.Value
        if selected > 0 then choose (min (sections.Length-1) (selected-1))) |> ignore
    effect (fun () ->
        let visible = int (yScroll.Offset.Value / 720.)
        page.Value <- min (sections.Length-1) (max 0 visible)) |> ignore
    let thumbnails =
        rowList 72 (fun () -> sections.Length) page pageScroll
            (fun r i y _ selected ->
                ReviewDocument.drawThumbnail r i 10 (y+7)
                r.Text(58,y+26,"Page " + string (i+1),0)
                r.Text(58,y+44,sections[i],if selected then 0 else 0x555555))
            (fun i _ -> choose i)
    let ink = Color.rgb 0uy 0uy 0uy
    let sidebar =
        columnA MStart CStretch 5. [
            text 12. ink "Outline"
            expanded 1 (scrolled None (Some outlineScroll) tree)
            text 12. ink "Pages"
            expanded 2 (scrolled None (Some pageScroll) thumbnails) ]
        |> padXY 8. 7.
    let gray = Color.rgb 175uy 175uy 175uy
    let document =
        documentCanvas 900. (720. * float sections.Length) xScroll yScroll (fun x y w h ->
            [ yield FillRect(rect x y w h, Color.rgb 0xb8uy 0xb8uy 0xb8uy)
              let top = yScroll.Offset.Peek()
              let bottom = top + yScroll.Viewport.Peek()
              for i in 0 .. sections.Length-1 do
                  let pageTop = float i * 720. + 18.
                  if pageTop < bottom && pageTop + 684. > top then
                      let px, py = x+90., y+pageTop
                      yield FillRect(rect (px+4.) (py+4.) 700. 680., gray)
                      yield ReviewDocument.drawPage i px py ])
    let status = textf 12. ink false (fun () -> "Page " + string (page.Value+1) + " of " + string sections.Length + "   •   Drag page to pan")
    let workspace = splitPane (signal 235.) sidebar (scrolled (Some xScroll) (Some yScroll) document)
    columnA MStart CStretch 0. [ expanded 1 workspace; padXY 8. 6. status ]
