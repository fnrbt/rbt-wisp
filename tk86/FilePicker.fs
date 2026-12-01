module Wisp.Tk86FilePicker

open System
open System.IO
open System.IO.Enumeration
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Menus
open Wisp.Tk86Tree
open Wisp.Tk86Workspace

/// A filter contains shell-style wildcard patterns, for example [| "*.txt"; "*.md" |].
type FileFilter = { Label: string; Patterns: string array }
type Mode = Open | Save
type Options = { InitialDirectory: string; InitialName: string; Filters: FileFilter array }
let defaults = { InitialDirectory = Environment.CurrentDirectory; InitialName = ""; Filters = [||] }

type FileItem = { Path: string; Name: string; Directory: bool; Size: int64; Modified: DateTime }

/// The picker never opens, creates, truncates, or writes a selected file.
type PickerState =
    { Directory: Signal<string>; Name: Signal<string>; Filter: Signal<int>
      Items: Signal<FileItem array>; Error: Signal<string>; ConfirmOverwrite: Signal<string option>
      Refresh: unit -> unit; Navigate: string -> unit; Parent: unit -> unit
      Accept: unit -> string option; Confirm: unit -> string option }

let createState mode options =
    let directory = signal (Path.GetFullPath options.InitialDirectory)
    let name = signal options.InitialName
    let filter = signal 0
    let items = signal [||]
    let error = signal ""
    let confirm = signal None
    let report (ex:exn) = error.Value <- ex.Message
    let mutable previousName = name.Peek()
    effect (fun () ->
        let currentName = name.Value
        if currentName <> previousName then
            previousName <- currentName
            confirm.Value <- None) |> ignore
    let listing path =
        let pattern = if options.Filters.Length = 0 then [|"*"|] else options.Filters[Math.Clamp(filter.Peek(),0,options.Filters.Length-1)].Patterns
        Directory.EnumerateFileSystemEntries(path) |> Seq.choose (fun path ->
            try
                let attr = File.GetAttributes path
                let isDir = attr.HasFlag FileAttributes.Directory
                let n = Path.GetFileName path
                if isDir || (pattern |> Array.exists (fun p -> FileSystemName.MatchesSimpleExpression(p,n,false))) then
                    let info = FileInfo path
                    Some { Path=path; Name=n; Directory=isDir; Size=(if isDir then 0L else info.Length); Modified=File.GetLastWriteTime path }
                else None
            with :? IOException | :? UnauthorizedAccessException -> None)
        |> Seq.sortWith (fun a b ->
            let d = compare b.Directory a.Directory
            if d <> 0 then d else StringComparer.OrdinalIgnoreCase.Compare(a.Name,b.Name)) |> Seq.toArray
    let refresh () =
        try
            items.Value <- listing (directory.Peek())
            error.Value <- ""
        with :? IOException as ex -> report ex | :? UnauthorizedAccessException as ex -> report ex
    let navigate path =
        try
            let path = Path.GetFullPath(path, directory.Peek())
            if not (Directory.Exists path) then error.Value <- "Folder does not exist."
            else
                let contents = listing path
                batch (fun () ->
                    directory.Value <- path; name.Value <- ""; confirm.Value <- None
                    items.Value <- contents; error.Value <- "")
        with :? IOException as ex -> report ex | :? UnauthorizedAccessException as ex -> report ex | :? ArgumentException as ex -> report ex
    let accept () =
        try
            let draft = name.Peek()
            if String.IsNullOrWhiteSpace draft then error.Value <- "Enter a file name."; None
            else
                let path = Path.GetFullPath(draft, directory.Peek())
                if Directory.Exists path then navigate path; None
                elif mode = Open && not (File.Exists path) then error.Value <- "File does not exist."; None
                elif not (Directory.Exists(Path.GetDirectoryName path)) then error.Value <- "Parent folder does not exist."; None
                elif mode = Save && File.Exists path then confirm.Value <- Some path; None
                else error.Value <- ""; Some path
        with :? IOException as ex -> report ex; None | :? UnauthorizedAccessException as ex -> report ex; None | :? ArgumentException as ex -> report ex; None | :? NotSupportedException as ex -> report ex; None
    let confirmOverwrite () =
        try
            match confirm.Peek() with
            | Some path when File.Exists path && Path.GetFullPath(name.Peek(), directory.Peek()) = path -> confirm.Value <- None; Some path
            | Some _ -> confirm.Value <- None; error.Value <- "The file or name changed. Please choose again."; None
            | None -> None
        with :? ArgumentException as ex -> confirm.Value <- None; report ex; None
           | :? NotSupportedException as ex -> confirm.Value <- None; report ex; None
    refresh ()
    { Directory=directory; Name=name; Filter=filter; Items=items; Error=error; ConfirmOverwrite=confirm
      Refresh=refresh; Navigate=navigate; Parent=(fun () -> let p = Directory.GetParent(directory.Peek()) in if not (isNull p) then navigate p.FullName)
      Accept=accept; Confirm=confirmOverwrite }

/// Opens a modal picker. The callback receives None on cancel, or the accepted absolute path.
let show (host:Shell) mode options completed =
    host.ShowDialog(fun () ->
        let state = createState mode options
        let treeState = treeState ()
        let mutable accepted = false
        let finish path =
            accepted <- true
            host.Dismiss ()
            completed (Some path)
        let submit () =
            match state.ConfirmOverwrite.Peek() with
            | Some path ->
                let same =
                    try Path.GetFullPath(state.Name.Peek(), state.Directory.Peek()) = path
                    with :? ArgumentException | :? NotSupportedException -> false
                if same then state.Confirm() |> Option.iter finish
                else
                    state.ConfirmOverwrite.Value <- None
                    state.Accept() |> Option.iter finish
            | None -> state.Accept() |> Option.iter finish
        let enabled () = false
        let action title f = button title enabled f
        let parent = action (fun () -> "Up") state.Parent
        let field = entry 42 state.Name enabled
        let cols = [| { Heading="Name"; Width=signal 260; MinWidth=60; Stretch=true; OnHeading=ignore }
                      { Heading="Size"; Width=signal 90; MinWidth=40; Stretch=false; OnHeading=ignore }
                      { Heading="Modified"; Width=signal 145; MinWidth=60; Stretch=false; OnHeading=ignore } |]
        let rows () = state.Items.Value |> Array.map (fun item ->
            { Key=item.Path; Cells=[| (if item.Directory then item.Name + "/" else item.Name); (if item.Directory then "" else string item.Size); item.Modified.ToString("yyyy-MM-dd HH:mm") |]; Children=[||] })
        let activate path =
            match state.Items.Peek() |> Array.tryFind (fun i -> i.Path = path) with
            | Some i when i.Directory -> state.Navigate path; treeState.Selected.Value <- None
            | Some i -> state.Name.Value <- i.Name; submit ()
            | None -> ()
        let tree = treeview cols rows treeState enabled activate
        effect (fun () ->
            match treeState.Selected.Value with
            | Some path -> state.Items.Value |> Array.tryFind (fun i -> i.Path = path && not i.Directory) |> Option.iter (fun i -> state.Name.Value <- i.Name)
            | None -> ()) |> ignore
        let changeFilter () =
            if options.Filters.Length > 0 then
                state.Filter.Value <- (state.Filter.Peek()+1) % options.Filters.Length
                treeState.Selected.Value <- None; state.Refresh ()
        let filterButton = action (fun () -> if options.Filters.Length = 0 then "All files (*)" else options.Filters[state.Filter.Value].Label) changeFilter
        let ok = action (fun () -> if state.ConfirmOverwrite.Value.IsSome then "Replace" elif mode = Open then "Open" else "Save") submit
        let cancelAction () =
            if state.ConfirmOverwrite.Peek().IsSome then state.ConfirmOverwrite.Value <- None
            else
                host.Dismiss ()
                completed None
        let cancel = action (fun () -> if state.ConfirmOverwrite.Value.IsSome then "Back" else "Cancel") cancelAction
        let focused (c:Control) =
            match c.Element.TabFocus with
            | Some(id,_) -> Focus.currentId.Peek() = id
            | None -> false
        let acceptFocused () =
            if focused cancel then cancelAction ()
            elif focused parent then state.Parent ()
            elif focused filterButton then changeFilter ()
            elif focused tree then
                match treeState.Selected.Peek() with Some path -> activate path | None -> ()
            else submit ()
        let ink = Color.rgb 0uy 0uy 0uy
        let body = columnA MStart CStretch 6. [
            rowA MStart CCenter 5. [parent.Element; textf 12. ink false (fun () -> state.Directory.Value)]
            heightBox 230. (scrolled (Some treeState.Horizontal) (Some treeState.Vertical) tree.Element)
            rowA MStart CCenter 5. [text 12. ink "File name:"; field.Control.Element]
            rowA MStart CCenter 5. [text 12. ink "Files of type:"; filterButton.Element]
            textf 12. ink false (fun () -> match state.ConfirmOverwrite.Value with Some p -> "Replace existing file " + Path.GetFileName p + "?" | None -> state.Error.Value) ]
        { Content=dialogCard (if mode = Open then "Open file" else "Save file") (fixedWidth 510. body) [ok.Element; cancel.Element]
          FocusOrder=[tree; field.Control; parent; filterButton; ok; cancel]
          OnAccept=Some acceptFocused; OnDismiss=(fun () -> if not accepted then completed None) })

let openFile host options completed = show host Open options completed
let saveFile host options completed = show host Save options completed
