module FilesDemo

open System
open System.IO
open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Editors
open Wisp.Tk86Menus
open Wisp.Tk86FilePicker

let demo () : Element =
    let document = signal ""
    let current = signal None
    let status = signal "Choose Open to read a file, or Save to write this text."
    let directory = signal Environment.CurrentDirectory
    let ink = Color.rgb 0uy 0uy 0uy
    let enabled () = false
    shell [] (fun host ->
        let options () =
            { InitialDirectory=directory.Peek(); InitialName=""
              Filters=[| { Label="Text files (*.txt, *.md)"; Patterns=[|"*.txt"; "*.md"|] }
                         { Label="All files (*)"; Patterns=[|"*"|] } |] }
        let remember (path:string) = directory.Value <- Path.GetDirectoryName path; current.Value <- Some path
        let openDocument () =
            openFile host (options ()) (function
                | None -> status.Value <- "Open cancelled."
                | Some path ->
                    try
                        let contents = File.ReadAllText path
                        document.Value <- contents; remember path; status.Value <- "Opened " + path
                    with :? IOException as ex -> status.Value <- ex.Message | :? UnauthorizedAccessException as ex -> status.Value <- ex.Message)
        let saveDocument () =
            let opts = { options () with InitialName = current.Peek() |> Option.map (fun (path:string) -> Path.GetFileName path) |> Option.defaultValue "" }
            saveFile host opts (function
                | None -> status.Value <- "Save cancelled."
                | Some path ->
                    try
                        File.WriteAllText(path, document.Peek())
                        remember path; status.Value <- "Saved " + path
                    with :? IOException as ex -> status.Value <- ex.Message | :? UnauthorizedAccessException as ex -> status.Value <- ex.Message)
        let openButton = button (fun () -> "Open…") enabled openDocument
        let saveButton = button (fun () -> "Save…") enabled saveDocument
        let editor = textEditor 75 18 document enabled
        columnA MStart CStretch 8. [
            rowA MStart CCenter 6. [openButton.Element; saveButton.Element; textf 12. ink false (fun () -> current.Value |> Option.defaultValue "Untitled")]
            text 12. ink "Edit the text below. Files are read or written only after you accept the dialog."
            editor.Control.Element
            textf 12. ink false (fun () -> status.Value)
        ] |> padding 10.)
