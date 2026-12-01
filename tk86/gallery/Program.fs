module WidgetStudio

open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Tk86Controls
open Wisp.Tk86Surfaces

let private sections overlays = [|
    "PDF workspace", "Review document  /  page navigation and scrolling", WorkspaceDemo.demo
    "Office form", "Formatting  /  bound values and validation", (fun () -> FormsDemo.demo overlays)
    "Browser tabs", "Editing  /  navigation, tabs and text selection", EditorsDemo.demo
    "Menus and dialogs", "Commands  /  shortcuts, context menus and modal focus", MenusDemo.demo
    "Files", "Open and save  /  directories, filters and columns", FilesDemo.demo
    "Review tree", "Document review  /  hierarchy and keyed selection", ReviewTreeDemo.demo |]

let private studio overlays =
    let sections = sections overlays
    let current = signal 0
    let hint = signal ""
    let ink = Color.rgb 25uy 48uy 62uy
    let muted = Color.rgb 177uy 201uy 203uy
    let empty = canvas 1. 1. (fun _ _ _ _ -> [])
    let tab i (name,_,_) =
        let b = button (fun () -> name) (fun () -> false) (fun () ->
            if i <> current.Peek() then Focus.blur(); hint.Value <- ""; current.Value <- i)
        let line = canvasFill (fun x y w h ->
            let selected = current.Peek() = i
            [FillRect(rect x y w h, if selected then Color.rgb 16uy 111uy 106uy else face)])
        columnA MStart CStretch 2. [fixedWidth 140. (statusHint hint name b.Element); heightBox 3. line]
    // Outer rail uses a fixed cell width but gives the panel the actual remaining constraints.
    let tabs = sections |> Array.mapi (fun i item -> fixedWidth 140. (tab i item)) |> List.ofArray
    let header =
        let display = if System.String.IsNullOrEmpty(System.Environment.GetEnvironmentVariable "WAYLAND_DISPLAY") then "X11" else "WAYLAND"
        heightBox 58. (background ink (padXY 18. 0. (rowA MStart CCenter 16. [
            textBold 22. Color.white "Wisp"; text 13. muted "Native controls"; expanded 1 empty
            text 12. muted ("CLASSIC TK   /   " + display) ])))
    let panel = switchBy (fun () -> current.Value) id (fun i -> let _,_,build = sections[i] in build ())
    let footer =
        heightBox 30. (background ink (padXY 16. 0. (rowA MStart CCenter 12. [
            textf 12. Color.white false (fun () -> let _,s,_ = sections[current.Value] in if hint.Value = "" then s else hint.Value)
            expanded 1 (canvas 1. 1. (fun _ _ _ _ -> [])); textf 11. muted false (fun () -> sprintf "%02d   /   %02d" (current.Value + 1) sections.Length) ])))
    background face (columnA MStart CStretch 0. [ header
                                                  heightBox 48. (padXY 10. 7. (rowA MStart CCenter 6. tabs))
                                                  expanded 1 (padXY 10. 3. (frame Sunken panel))
                                                  footer ])

let root () = anchoredOverlayHost studio

[<EntryPoint>]
let main _ =
    Wisp.Host.run "Wisp Native Controls" 960 620 root
    0
