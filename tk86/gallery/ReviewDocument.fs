module ReviewDocument

open Rbt.Pdf
open Rbt.Pdf.Render.Render
open Rbt.Renderer

// Author a small document with the production PDF writer, reopen its bytes with the
// parser and render on demand. Thumbnails and the viewport read the same PDF pages.
let titles = [| "Overview"; "Layout"; "Reactivity"; "Input"; "Verification" |]
let private copy = [|
    "One toolkit for three workspaces.", "Document navigation, editing and review use the same retained controls.", [|"01   PDF reader"; "02   Office editor"; "03   Browser shell"|]
    "The parent places the child.", "Constraints travel down the tree. Each child returns its measured size.", [|"01   Constrain"; "02   Measure"; "03   Position"|]
    "Update the binding, not the page.", "A signal changes only the bindings that read it. Layout can reuse other subtrees.", [|"01   Signal"; "02   Effect"; "03   Invalidate"|]
    "Follow the input target.", "Hit testing, pointer capture and focus route input into the active control.", [|"01   Hit test"; "02   Capture"; "03   Dispatch"|]
    "Measure the pixels.", "Compare requested size and every RGB pixel to real Tk on a pinned X11 display.", [|"01   Reference"; "02   Candidate"; "03   Compare"|] |]
let topics page = let _, _, steps = copy[page] in steps
module P = Rbt.Pdf.Color
let private rgb r g b = P.rgb (float r/255.) (float g/255.) (float b/255.)
let private ink = rgb 27 48 66
let private accent = rgb 11 111 108
let private text x y font sz color s =
    [Draw.BeginText; Draw.SetFont(font,sz); Draw.SetFillColor color; Draw.TextMatrix(1.,0.,0.,1.,x,680.-y); Draw.ShowText s; Draw.EndText]
let private fill x y w h color = [Draw.SetFillColor color; Draw.Rect(x,680.-y-h,w,h); Draw.Fill]
let private pdf = lazy (
    let doc = Doc.create()
    for i = 0 to titles.Length-1 do
        let title, lead, steps = copy[i]
        let ops = [
            yield! fill 0. 0. 700. 9. accent
            yield! text 42. 51. "Helvetica-Bold" 12. accent "FIELDNOTES  /  NATIVE INTERFACES"
            yield! text 578. 51. "Helvetica" 11. ink (sprintf "BRIEF  %02d" (i+1))
            yield! text 40. 112. "Helvetica-Bold" 39. ink titles[i]
            yield! fill 42. 138. 616. 1. (rgb 164 183 184)
            yield! text 42. 188. "Helvetica-Bold" 23. ink title
            yield! text 42. 216. "Helvetica" 14. ink lead
            for j in 0..2 do
                let x = 42.+float j*211.
                yield! fill x 265. 194. 88. (rgb (223+j*4) (237-j*2) (233+j))
                yield! fill x 265. 194. 3. accent
                yield! text (x+13.) 316. "Helvetica-Bold" 16. ink steps[j]
            yield! text 42. 414. "Helvetica-Bold" 12. accent "REVIEW NOTES"
            yield! text 42. 446. "Helvetica" 14. ink "Use the outline or the page thumbnails to navigate this field guide."
            yield! text 42. 470. "Helvetica" 14. ink "The document pane can be resized, scrolled, or panned independently."
            yield! fill 42. 625. 616. 1. (rgb 164 183 184)
            yield! text 42. 652. "Helvetica" 11. ink "WISP   /   ENGINEERING FIELD GUIDE"
            yield! text 622. 652. "Helvetica-Bold" 11. ink (sprintf "%d / 5" (i+1)) ]
        Doc.addPage doc (700.,680.) ["Helvetica";"Helvetica-Bold"] [] ops |> ignore
    Pdf.openData (Doc.toBytes doc))

// The review document uses the same installed DejaVu Sans as the pinned gallery.
let private options = lazy {
    FallbackFont = Rbt.Renderer.Text.loadFontFile "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf"
    DecodeJpeg = Rbt.Pdf.Render.ImageDecode.decode }
let private image i scale =
    match renderPage options.Value pdf.Value (i+1) scale with
    | None -> failwithf "Cannot render review document page %d" (i+1)
    | Some (cmds,w,h,_) -> Scene.render (Raster.create()) (int (ceil w)) (int (ceil h)) (Clear Color.white :: cmds)
let private pages = Array.init titles.Length (fun i -> lazy (image i 1.))
let private thumbs = Array.init titles.Length (fun i -> lazy (image i (38./700.)))
let drawPage i x y = Blit(pages[i].Value,vec2 x y,1.)
let drawThumbnail (r:Wisp.Tk86Raster.Raster) i x y =
    let fb = thumbs[i].Value
    let pixels = fb.Px.Span
    for row = 0 to fb.H-1 do
        let mutable col = 0
        while col < fb.W do
            let pixel = pixels[row*fb.W+col]
            let mutable stop = col+1
            while stop < fb.W && pixels[row*fb.W+stop] = pixel do stop <- stop+1
            r.Rect(x+col,y+row,stop-col,1,int (pixel &&& 0xffffffu))
            col <- stop
