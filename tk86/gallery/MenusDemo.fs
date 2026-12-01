module MenusDemo

open System
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Menus

let demo () : Element =
    let white = Color.rgb 255uy 255uy 255uy
    let black = Color.rgb 15uy 15uy 15uy
    let ink = Color.rgb 52uy 52uy 52uy
    let gray = Color.rgb 217uy 217uy 217uy
    let blue = Color.rgb 203uy 224uy 246uy
    let pages =
        [| "Briefing", "workspace://review/briefing", "Quarterly review", "Project status, decisions and the next review milestones."
           "Agenda", "workspace://review/agenda", "Review agenda", "0:00 Updates  ·  0:15 Open decisions  ·  0:35 Next steps"
           "Sources", "workspace://review/sources", "Reference material", "Metrics workbook, release notes and customer interview summaries."
           "Archive", "workspace://review/archive", "Prior review", "The prior quarter's decisions and completed action items." |]
    let name, url, title, summary = (fun (n,_,_,_) -> n), (fun (_,a,_,_) -> a), (fun (_,_,t,_) -> t), (fun (_,_,_,d) -> d)
    let selected = signal 0
    let location = signal (url pages[0])
    let status = signal "Ready · open a menu or right-click the page"
    let outline = signal true
    let notes = Array.init pages.Length (fun _ -> signal "")
    let saved = Array.init pages.Length (fun _ -> signal "")
    let names = Array.init pages.Length (fun i -> signal (name pages[i]))
    let history = ResizeArray<int>([0])
    let cursor = signal 0
    let canBack () = cursor.Value > 0
    let canForward () = cursor.Value < history.Count-1
    let dirty () = let i = selected.Value in notes[i].Value <> saved[i].Value
    let visit i =
        batch (fun () ->
            selected.Value <- i
            location.Value <- url pages[i]
            status.Value <- "Opened " + names[i].Peek())
    let navigate i =
        batch (fun () ->
            let old = cursor.Peek()
            if selected.Peek() <> i then
                history.RemoveRange(old+1, history.Count-old-1)
                history.Add i
                cursor.Value <- old+1
            visit i)
    let moveHistory step () =
        batch (fun () ->
            let i = cursor.Peek()+step
            if i >= 0 && i < history.Count then
                cursor.Value <- i
                visit history[i])
    let go () =
        match pages |> Array.tryFindIndex (fun p -> String.Equals(url p, location.Peek().Trim(), StringComparison.OrdinalIgnoreCase)) with
        | Some p -> navigate p
        | None -> status.Value <- "Unknown address · choose a page from the outline"
    let refresh () =
        let i = selected.Peek()
        location.Value <- url pages[i]
        status.Value <- "Reloaded " + names[i].Peek()
    let annotate () =
        let i = selected.Peek()
        if notes[i].Peek() = "" then notes[i].Value <- "Review marker: follow up at the next meeting."
        status.Value <- "Review marker added · save to keep your changes"
    let undo () =
        let i = selected.Peek()
        notes[i].Value <- saved[i].Peek()
        status.Value <- "Reverted uncommitted changes"
    let save () =
        let i = selected.Peek()
        saved[i].Value <- notes[i].Peek()
        status.Value <- "Saved " + names[i].Peek()
    let mutable showSaveAs = ignore
    let mutable focusAddress = ignore
    let menuLabel text = { label text with Underline = Some 0 }
    let named text action = Command (menuLabel text, action)
    let shortcut text chord key enabled action =
        Command ({ menuLabel text with Enabled = enabled; Shortcut = Some { Text = chord; KeySym = uint32 key; Ctrl = true; Shift = false; Alt = false } }, action)
    let always () = true
    let back = Command ({ menuLabel "Back" with Enabled = canBack }, moveHistory -1)
    let forward = Command ({ menuLabel "Forward" with Enabled = canForward }, moveHistory 1)
    let showOutline = Check (menuLabel "Show outline", outline, fun enabled -> status.Value <- if enabled then "Outline shown" else "Outline hidden")
    let recent i = named (name pages[i]) (fun () -> navigate i)
    let menus =
        [ menu (menuLabel "File")
            [ Cascade (menuLabel "Open recent", [recent 0; recent 1; Cascade (menuLabel "Review folder", [recent 2; recent 3])])
              Separator
              shortcut "Save" "Ctrl+S" 's' dirty save
              named "Save as…" (fun () -> showSaveAs ()) ]
          menu (menuLabel "Edit")
            [ Command ({ menuLabel "Undo changes" with Enabled = dirty }, undo)
              named "Insert review marker" annotate ]
          menu (menuLabel "View")
            [ showOutline; Separator
              shortcut "Reload" "Ctrl+R" 'r' always refresh ]
          menu (menuLabel "Navigate")
            [ back; forward; Separator
              shortcut "Location bar" "Ctrl+L" 'l' always (fun () -> focusAddress ()) ] ]
    shell menus (fun host ->
        showSaveAs <- fun () ->
            host.ShowDialog(fun () ->
                let i = selected.Peek()
                let fileName = signal (names[i].Peek())
                let entry = Wisp.Tk86Controls.entry 30 fileName (fun () -> false)
                let accept () =
                    let name = fileName.Peek().Trim()
                    if name.Length > 0 then
                        host.Dismiss ()
                        names[i].Value <- name
                        save ()
                let cancel () = status.Value <- "Save as canceled"
                let ok = Wisp.Tk86Controls.button (fun () -> "Save") (fun () -> String.IsNullOrWhiteSpace(fileName.Value)) accept
                let no = Wisp.Tk86Controls.button (fun () -> "Cancel") (fun () -> false) (fun () -> host.Dismiss (); cancel ())
                let body = columnA MStart CStart 6. [ text 12. ink "Document name"; entry.Control.Element ]
                { Content = dialogCard "Save document as" body [ok.Element; no.Element]
                  FocusOrder = [entry.Control; ok; no]; OnAccept = Some accept; OnDismiss = cancel })
        let tool caption disabled invoke = Wisp.Tk86Controls.button (fun () -> caption) disabled invoke
        let enabledTool caption invoke = tool caption (fun () -> false) invoke
        let address = Wisp.Tk86Controls.entry 42 location (fun () -> false)
        focusAddress <- fun () -> address.Control.Focus (); address.Select 0 (location.Peek().Length)
        let pageActions = [ named "Reload" refresh; named "Insert review marker" annotate; Separator; showOutline ]
        let mutable postPageMenu = ignore
        let mutable showPageInfo = ignore
        let perPage = enabledTool "Page menu" (fun () -> postPageMenu ())
        let info = enabledTool "Page info" (fun () -> showPageInfo ())
        postPageMenu <- fun () -> host.PostMenu (Below perPage.Element) pageActions
        showPageInfo <- fun () ->
            host.ShowPopover (Below info.Element) (fun () ->
                let close = enabledTool "Close" host.Dismiss
                let i = selected.Peek()
                let body = columnA MStart CStart 6. [ text 12. ink (url pages[i]); text 12. ink (if dirty () then "Changes pending" else "No unsaved changes") ]
                { Content = dialogCard (names[i].Peek()) body [ close.Element ]
                  FocusOrder = [ close ]; OnAccept = Some host.Dismiss; OnDismiss = ignore })
        let chrome = toolbar
                        [ (tool "Back" (fun () -> not (canBack ())) (moveHistory -1)).Element
                          (tool "Forward" (fun () -> not (canForward ())) (moveHistory 1)).Element
                          (enabledTool "Reload" refresh).Element
                          expanded 1 address.Control.Element
                          (enabledTool "Go" go).Element
                          toolbarSeparator ()
                          perPage.Element; info.Element ]
        chrome.OnPreviewKeyDown <- Some(fun _ key shift ctrl alt ->
            match address.Control.Element.TabFocus with
            | Some(id,_) when (key = 0xff0du || key = 0xff8du) && not (shift || ctrl || alt)
                              && Focus.currentId.Peek() = id -> go (); true
            | _ -> false)
        let outlineView () =
            widthBox 140. (background gray (padding 10. (columnA MStart CStretch 4.
                [ yield textBold 12. ink "Outline"
                  for i = 0 to pages.Length-1 do
                      let item = padding 5. (textf 12. black false (fun () -> names[i].Value))
                      yield clickable (fun () -> navigate i) (backgroundf (fun () -> if selected.Value = i then blue else gray) item) ])))
        let pageBody =
            columnA MStart CStart 12.
                [ textf 22. black true (fun () -> title pages[selected.Value])
                  textf 13. ink false (fun () -> summary pages[selected.Value])
                  show (fun () -> notes[selected.Value].Value <> "")
                      (fun () -> background blue (padding 8. (textf 12. black false (fun () -> notes[selected.Value].Value))))
                  text 12. ink "Try right-clicking this page, or browse File → Open recent → Review folder."
                  text 12. ink "F10 or Alt+F opens File; use the arrows, Return and Escape to navigate." ]
        let page = expanded 1 (filledBox white (padding 22. pageBody))
        page.OnContextMenu <- Some(fun x y -> host.PostMenu (At(page,x,y)) pageActions)
        let contents = expanded 1 (rowA MStart CStretch 0. [show (fun () -> outline.Value) outlineView; page])
        let footer =
            statusBar [ { Text = (fun () -> status.Value); Width = None }
                        { Text = (fun () -> if dirty () then "Modified" else "Saved"); Width = Some 105. }
                        { Text = (fun () -> sprintf "Page %d of %d" (selected.Value+1) pages.Length); Width = Some 115. } ]
        columnA MStart CStretch 0. [ chrome; contents; footer ])
