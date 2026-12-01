module EditorsParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Editors
open Wisp.Tk86Raster

let control kind disabled selection =
    match kind with
    | "editor-query" ->
        let q = queryField 20 (signal "library:brief") disabled ignore ignore
        if selection then q.Select 8 13
        q.Control
    | "editor-text" | "editor-wrap" ->
        let s = if kind="editor-text" then "Draft\nmore text" else "Wrapping a longer paragraph.\n\tIndented"
        let editor = textEditor 14 4 (signal s) disabled
        if selection then editor.Select 1 8
        editor.Control
    | "editor-notebook" ->
        let page title =
            { Key=title; Title=(fun () -> title); Closable=false
              Build=(fun () -> sizedBox 200. 12. (fill Color.white)) }
        (notebook [page "General"; page "Privacy"] None).Control
    | _ -> invalidArg "kind" kind

let interaction () =
    createRoot (fun dispose ->
        try
            let off () = false
            let text = signal "one\ntwo\nthree\nfour"
            let locked = signal false
            let mutable copied = None
            let clipboard = { Write=(fun s -> copied <- Some s); Read=(fun () -> copied) }
            let editor = textEditorWithClipboard clipboard 12 2 text (fun () -> locked.Value)
            let e = editor.Control.Element
            e.Layout(BoxConstraints.loose 400. 200.)
            // Scroll, then select "two\nth" by dragging from the first visible line.
            editor.ScrollLines 1
            e.OnPointer.Value Down 3. 3.
            e.OnPointer.Value Move (3.+float (textWidth "th")) (3.+float linespace)
            e.OnPointer.Value Up (3.+float (textWidth "th")) (3.+float linespace)
            let sink () = match Focus.binding with Some(RawBinding s) -> s | _ -> failwith "Missing editor focus"
            let key sym shift ctrl = (sink()).KeyDown(0,sym,shift,ctrl,false) |> ignore
            key 0x63u false true
            if copied <> Some "two\nth" then failwithf "Wrong multiline clipboard: %A" copied
            locked.Value <- true
            key 0xffffu false false
            if text.Peek() <> "one\ntwo\nthree\nfour" then failwith "Read-only text was edited"
            locked.Value <- false
            (sink()).TextInput "X\r\nY"
            if text.Peek() <> "one\nX\nYree\nfour" then failwith "Failed to replace dragged selection"
            editor.Select 0 0
            (sink()).TextInput "🙂"
            key 0xff08u false false
            if text.Peek() <> "one\nX\nYree\nfour" then failwith "Backspace split a surrogate pair"
            let draft = signal "address"
            let mutable submitted = ""
            let field = queryFieldWithClipboard clipboard 12 draft off (fun s -> submitted <- s) (fun () -> draft.Value <- submitted)
            field.Control.Focus(); field.Select 0 7
            key 0x76u false true // newlines flatten in single-line fields
            key 0xff0du false false
            (sink()).TextInput "?"
            key 0xff1bu false false
            if submitted <> "two th" || draft.Peek() <> submitted then failwith "Query paste/submit/cancel failed"
            // A detached tab retains its selection and is disposed only when closed.
            let mutable opened, closed = 0,0
            let page k closable build = { Key=k; Title=(fun () -> k); Closable=closable; Build=build }
            let draftTab = page "Draft" true (fun () -> opened <- opened+1; onCleanup (fun () -> closed <- closed+1); e)
            let fixedTab = page "Settings" false Element
            let book = notebook [draftTab;fixedTab] (Some(fun () -> page "New" true Element))
            editor.Select 4 7
            book.Control.Element.Layout(BoxConstraints.tightWH 290. 160.)
            let shortcut = book.Control.Element.OnPreviewKeyDown.Value
            if shortcut 0 0x74u false true false then failwith "Inactive notebook intercepted an unrelated field's shortcut"
            editor.Control.Focus()
            if not (shortcut 0 0xff09u true true false) || book.Active() <> Some "Settings" then
                failwith "Reverse Ctrl-Tab from a page did not wrap"
            book.Control.Focus(); key 0xff53u false false; key 0xff51u false false
            if book.Active() <> Some "Draft" || editor.Selection() <> (4,7) || opened <> 1 || closed <> 0 then
                failwith "Tab switch lost retained page state"
            key 0xff63u false false
            if book.Active() <> Some "New" then failwith "Adding tab didn't activate it"
            key 0xffffu false false
            if book.Active() <> Some "Settings" || book.Close "Settings" then failwith "Closing the last tab failed to preserve the protected page"
            if not (book.Close "Draft") || closed <> 1 then failwith "Closed tab was not disposed"
        finally dispose ())
