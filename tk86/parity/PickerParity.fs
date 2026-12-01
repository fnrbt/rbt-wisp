module PickerParity

open System
open System.IO
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Menus
open Wisp.Tk86FilePicker

let private check value message = if not value then failwith message

let interaction () =
    let rootPath = Path.Combine(Path.GetTempPath(), "wisp-picker-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory rootPath |> ignore
    try
        let folder = Path.Combine(rootPath, "folder")
        Directory.CreateDirectory folder |> ignore
        let existing = Path.Combine(rootPath, "existing.txt")
        File.WriteAllText(existing, "unchanged")
        let nested = Path.Combine(folder, "nested.txt")
        File.WriteAllText(nested, "inside")
        File.WriteAllText(Path.Combine(rootPath,"other.bin"), "binary")
        createRoot (fun dispose ->
            try
                let opts = { InitialDirectory=rootPath; InitialName=""; Filters=[| { Label="Text"; Patterns=[|"*.txt"|] }; { Label="All"; Patterns=[|"*"|] } |] }
                let state = createState Open opts
                check (state.Items.Peek() |> Array.exists (fun i -> i.Directory && i.Path = folder)) "Directories must remain visible under a file filter"
                check (state.Items.Peek() |> Array.exists (fun i -> i.Path = existing && i.Size = 9L)) "File metadata or filtered listing missing"
                check (state.Items.Peek() |> Array.forall (fun i -> i.Name <> "other.bin")) "Filter included a nonmatching file"
                state.Filter.Value <- 1; state.Refresh()
                check (state.Items.Peek() |> Array.exists (fun i -> i.Name = "other.bin")) "Changing filters did not refresh"
                state.Name.Value <- "missing.txt"
                check (state.Accept().IsNone && state.Error.Peek() <> "") "Open accepted a missing file"
                state.Name.Value <- "folder"; check (state.Accept().IsNone && state.Directory.Peek() = folder) "Accepting a folder did not navigate"
                state.Parent(); check (state.Directory.Peek() = rootPath) "Parent navigation failed"
                state.Name.Value <- "existing.txt"
                check (state.Accept() = Some existing) "Open did not return the existing absolute path"
                let save = createState Save opts
                save.Name.Value <- "missing-parent/new.txt"
                check (save.Accept().IsNone) "Save accepted a nonexistent parent"
                save.Name.Value <- "new.txt"
                check (save.Accept() = Some(Path.Combine(rootPath,"new.txt")) && not (File.Exists(Path.Combine(rootPath,"new.txt")))) "Save created the selected file"
                save.Name.Value <- "existing.txt"
                check (save.Accept().IsNone && save.ConfirmOverwrite.Peek() = Some existing) "Save skipped overwrite confirmation"
                check (File.ReadAllText(existing) = "unchanged") "Picker modified the existing file"
                check (save.Confirm() = Some existing && File.ReadAllText(existing) = "unchanged") "Confirm modified or failed to return the file"
                let mutable host = Unchecked.defaultof<Shell>
                let view = shell [] (fun h -> host <- h; canvas 1. 1. (fun _ _ _ _ -> []))
                view.Layout(BoxConstraints.tightWH 800. 600.)
                let mutable result = []
                let key sym ctrl =
                    if not (host.HandleKey 0 sym false ctrl false) then
                        match Focus.binding with
                        | Some(RawBinding sink) -> sink.KeyDown(0,sym,false,ctrl,false) |> ignore
                        | _ -> failwith "Picker control did not receive focus"
                    flushLayout ()
                let tab () = key 0xff09u false
                let enter () = key 0xff0du false
                let text value =
                    match Focus.binding with
                    | Some(RawBinding sink) -> sink.TextInput value
                    | _ -> failwith "Picker entry did not receive focus"
                let chooseFolder () = key 0xff54u false
                let start mode options =
                    result <- []
                    show host mode options (fun path -> result <- path::result)
                    flushLayout ()
                start Open opts
                key 0xff1bu false
                check (result = [None]) "Escape did not cancel the dialog exactly once"
                start Open opts
                chooseFolder (); enter ()
                tab (); text "nested.txt"; enter ()
                check (result = [Some nested]) "Return on a selected folder did not navigate"
                start Open opts
                chooseFolder (); tab (); text "existing.txt"; enter ()
                check (result = [Some existing]) "Return in the filename field ignored the draft after selecting a folder"
                start Open opts
                chooseFolder (); enter (); tab (); tab (); enter ()
                tab (); tab (); tab (); tab ()
                chooseFolder (); key 0xff54u false; enter ()
                check (result = [Some existing]) "Return on Up did not navigate to the parent"
                start Open opts
                tab (); tab (); tab (); enter ()
                tab (); tab (); tab ()
                chooseFolder (); key 0xff54u false; key 0xff54u false; enter ()
                check (result = [Some(Path.Combine(rootPath,"other.bin"))]) "Return on the filter did not change the listing"
                start Save { opts with InitialName="existing.txt" }
                tab (); enter ()
                check (result = []) "Save accepted an existing file without confirmation"
                tab (); tab (); tab (); tab (); enter ()
                check (result = []) "Return on Back accepted an overwrite"
                enter ()
                check (result = [None]) "Return on Cancel did not cancel"
                start Save { opts with InitialName="existing.txt" }
                tab (); enter ()
                key 0x61u true; text "new.txt"; enter ()
                check (result = [Some(Path.Combine(rootPath,"new.txt"))]) "Changing the name confirmed the old overwrite"
                check (File.ReadAllText(existing) = "unchanged") "Dialog interactions modified a file"
            finally dispose ())
    finally Directory.Delete(rootPath, true)
