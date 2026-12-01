module EditorsDemo

open System
open Rbt.Renderer
open Wisp.Reactive
open Wisp.Layout
open Wisp.Tk86Controls
open Wisp.Tk86Editors

let demo () : Element =
    let pages =
        [| "library:brief", "Project brief", "Prepare the public reading room for its autumn reopening.\n\nDecisions\n• Keep the north entrance open during building works.\n• Reserve two desks for accessible study.\n• Order the short-list of reference books.\n\nReview checklist\nCheck the floor plan against the lighting survey.\nConfirm delivery times with the bookseller.\nBook the accessibility walkthrough.\nSend the revised plan for approval.\n\nQuestions for the next review\nWhat should visitors see first when they arrive?\nWhich desks need additional lighting?\nWho will lead the opening weekend tour?\n"
           "library:minutes", "Meeting minutes", "Reading room planning group\nTuesday, 10:00–10:45\n\nPresent: Alex, Lin and Sam.\n\nThe group reviewed the proposed floor plan and agreed to test the west aisle with a loaded book cart.\n\nAction: add the revised measurements before the next meeting."
           "library:sources", "Source list", "Reading room reference shelf\n\n1. Accessible Library Design — planning notes\n2. Lighting for Readers — field survey\n3. The Community Collection — acquisitions list\n\nAdd a source with its title and the shelf or catalog number." |]
    let disabled () = false
    let ink = Color.rgb 0uy 0uy 0uy
    let gray = Color.rgb 0xd9uy 0xd9uy 0xd9uy
    let label s = text 12. ink s
    let caption f = textf 12. ink false f
    let action title f = (button (fun () -> title) disabled f).Element
    let home = signal 0
    let editorRows = signal 14
    let locked = signal false
    let mutable serial = 0
    let normalize (s:string) = s.Trim().ToLowerInvariant()
    let exact input = pages |> Array.tryFindIndex (fun (url,_,_) -> url = normalize input)
    let find input =
        match exact input with
        | Some i -> Some i
        | None ->
            let q = normalize input
            if q = "" then None else
            pages |> Array.tryFindIndex (fun (_,name,s) -> name.Contains(q,StringComparison.OrdinalIgnoreCase) || s.Contains(q,StringComparison.OrdinalIgnoreCase))
    let readingTab () : NotebookPage =
        serial <- serial+1
        let initial = home.Peek()
        let url,title,_ = pages[initial]
        let name = signal title
        { Key="reader-"+string serial; Title=(fun () -> name.Value); Closable=true
          Build=fun () ->
            let current = signal initial
            let drafts = pages |> Array.map (fun (_,_,s) -> s)
            let doc = signal drafts[initial]
            let draft = signal url
            let message = signal "Local library • Enter an address or search the collection."
            let editor = textEditor 88 (editorRows.Peek()) doc (fun () -> locked.Value)
            let submit query =
                match find query with
                | None -> message.Value <- "No local match. Try library:brief, library:minutes or library:sources."
                | Some i ->
                    drafts[current.Peek()] <- doc.Peek()
                    let addr,title,_ = pages[i]
                    batch (fun () ->
                        current.Value <- i; draft.Value <- addr; name.Value <- title
                        doc.Value <- drafts[i]; editor.Select 0 0
                        message.Value <- "Opened " + addr + " • Notes stay in this tab.")
            let cancel () =
                let addr,_,_ = pages[current.Peek()]
                draft.Value <- addr
                message.Value <- "Address edit cancelled."
            let field = queryField 48 draft disabled submit cancel
            let selectAddress () = field.Control.Focus(); field.Select 0 (draft.Peek().Length)
            columnA MStart CStretch 7. [
                rowA MStart CCenter 5. [ action "Location" selectAddress; expanded 1 field.Control.Element; action "Go" (fun () -> submit (draft.Peek())) ]
                caption (fun () -> "Reading room   /   " + name.Value + "   /   Working notes")
                editor.Control.Element
                caption (fun () ->
                    let a,b = editor.Selection()
                    let count = if a=b then string doc.Value.Length + " characters" else string (b-a) + " selected"
                    count + (if locked.Value then "   |   Read-only" else "   |   Editable") + "   |   " + message.Value)
            ] |> padding 8. }
    let settings =
        { Key="settings"; Title=(fun () -> "Preferences"); Closable=false
          Build=fun () ->
            let startAddr () = let url,_,_ = pages[home.Peek()] in url
            let homeDraft = signal (startAddr())
            let rowDraft = signal (string (editorRows.Peek()))
            let status = signal "Preferences apply to this workspace."
            let setHome s =
                match exact s with
                | Some i -> home.Value <- i; homeDraft.Value <- startAddr(); status.Value <- "New tabs will open " + homeDraft.Peek()
                | None -> status.Value <- "Unknown address. Choose library:brief, library:minutes or library:sources."
            let setRows (s:string) =
                match Int32.TryParse s with
                | true,n when n >= 4 && n <= 17 ->
                    editorRows.Value <- n; rowDraft.Value <- string n; status.Value <- "New editors will show " + string n + " rows."
                | _ -> status.Value <- "Enter a whole number from 4 to 17."
            let reset f () = f (); status.Value <- "Edit cancelled."
            let hf = queryField 30 homeDraft disabled setHome (reset (fun () -> homeDraft.Value <- startAddr()))
            let rf = queryField 5 rowDraft disabled setRows (reset (fun () -> rowDraft.Value <- string (editorRows.Peek())))
            columnA MStart CStart 10. [
                label "Reading room preferences"
                rowA MStart CCenter 6. [ label "Home address"; hf.Control.Element; action "Apply" (fun () -> setHome (homeDraft.Peek())) ]
                label "Available addresses: library:brief, library:minutes, library:sources"
                rowA MStart CCenter 6. [ label "Visible rows in new tabs"; rf.Control.Element; action "Apply" (fun () -> setRows (rowDraft.Peek())) ]
                (checkbutton (fun () -> "Protect notes from editing in every tab") disabled locked).Element
                caption (fun () -> status.Value)
            ] |> padding 12. }
    let book = notebook [readingTab(); settings] (Some readingTab)
    background gray (padXY 8. 7. book.Control.Element)
