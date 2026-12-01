module MenusParity

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Menus

let private heading text = { label text with Underline = Some 0 }
let private item text run = Command(label text, run)
let private ctrl key text = Some { Text = text; KeySym = uint32 key; Shift = false; Ctrl = true; Alt = false }
let private viewport = BoxConstraints.tightWH 320. 180.
let private key (host: Shell) sym = host.HandleKey 0 sym false false false |> ignore

let private fixtureShell menus body =
    let mutable controller = Unchecked.defaultof<Shell>
    let root = shell menus (fun host -> controller <- host; body)
    root, controller

let control kind _disabled selected : Element =
    let body = Element()
    if kind = "menus-bar" then
        let root = shell [menu (heading "File") [item "Alpha" ignore]; menu (heading "Edit") [item "Beta" ignore]] (fun _ -> body)
        root.Layout(BoxConstraints.tightWH 109. 80.)
        canvas root.Size.W body.Y (fun x y _ _ -> root.Paint(x,y))
    else
        let items =
            [ Command ({ heading "Alpha" with Shortcut = ctrl 'a' "Ctrl+A" }, ignore)
              Check (label "Checked", signal selected, ignore)
              Separator
              Command ({ label "Unavailable" with Enabled = (fun () -> false) }, ignore)
              Cascade (label "Nested", [item "Leaf" ignore]) ]
        let root, host = fixtureShell [] body
        root.Layout viewport
        host.PostMenu (At(body,0.,0.)) items
        if kind = "menus-active-popup" then key host 0xff50u
        let width, height = root.Paint(0.,0.) |> List.pick (function Blit(f,_,_) -> Some(f.W,f.H) | _ -> None)
        canvas (float width) (float height) (fun x y _ _ -> root.Paint(x,y))

let interaction () =
    createRoot (fun dispose ->
        try
            let entryText = signal "original"
            let field = Wisp.Tk86Controls.entry 15 entryText (fun () -> false)
            let mutable underlay = 0
            let mutable trace = []
            let record x () = trace <- x::trace
            let mutable canceled = 0
            let checkedItem = signal false
            let allowed = signal false
            let unavailable =
                Command ({ label "Unavailable" with Enabled = (fun () -> allowed.Value); Shortcut = ctrl 'd' "Ctrl+D" }, record "disabled")
            let check = Check(label "Show outline", checkedItem, fun value -> record (if value then "checked" else "unchecked") ())
            let nested = Cascade(label "Recent", [unavailable; Cascade(label "Folder", [item "Draft" (record "draft")])])
            let file = menu (heading "File") [unavailable; Separator; nested; check]
            let edit = menu (heading "Edit") [Command ({ label "Save" with Shortcut = ctrl 's' "Ctrl+S" }, record "save")]
            let focusable = padding 18. field.Control.Element
            let baseLayer = stack [focusable; canvasFill (fun _ _ _ _ -> [])]
            baseLayer.OnPointer <- Some(fun kind _ _ -> if kind = Down then underlay <- underlay+1)
            let root, host = fixtureShell [file;edit] baseLayer
            root.Layout viewport
            let click x y =
                match hitTest root x y with
                | Some(e,lx,ly) ->
                    e.OnPointer.Value Down lx ly
                    match e.OnPointer with Some p -> p Up lx ly | None -> ()
                | None -> failwith "Expected a pointer target"
            field.Control.Focus ()
            let oldId = Focus.currentId.Peek()
            let send s shift ctrl alt = host.HandleKey 0 s shift ctrl alt
            if send (uint32 'd') false true false then failwith "Disabled shortcut consumed Ctrl+D"
            if not (send (uint32 's') false true false) || trace <> ["save"] then failwith "Accelerator did not run"
            key host 0xffc7u // F10: the first enabled row skips the unavailable row and separator.
            key host 0xff53u // Recent -> Folder
            key host 0xff53u // Folder -> Draft
            key host 0xff0du
            if trace <> ["draft";"save"] || Focus.currentId.Peek() <> oldId then failwith "Keyboard cascade invocation or focus restore"
            key host 0xffc7u
            key host 0xff53u
            key host 0xff1bu // Pop only the submenu.
            key host 0xff54u
            key host 0xff0du
            if not (checkedItem.Peek()) || List.head trace <> "checked" then failwith "Escape unposting or checked row activation"
            key host 0xffc7u
            click 312. 170.
            if underlay <> 0 || Focus.currentId.Peek() <> oldId then failwith "Outside menu click was not captured"
            click 312. 170.
            if underlay <> 1 then failwith "Dismissed menu still captured pointer input"
            baseLayer.OnContextMenu <- Some(fun x y -> host.PostMenu (At(baseLayer,x,y)) [item "Context" (record "context")])
            dispatchContextMenu root 312. 170.
            // The viewport is too close to its lower/right edge for the ideal origin.
            let topLeft = root.Paint(0.,0.) |> List.rev |> List.pick (function Blit(_,pos,_) -> Some pos | _ -> None)
            click (float topLeft.X+5.) (float topLeft.Y+5.)
            if List.head trace <> "context" then failwith "Clamped context menu pointer activation"
            let buildPanel () =
                let entry = Wisp.Tk86Controls.entry 12 entryText (fun () -> false)
                let action = Wisp.Tk86Controls.button (fun () -> "OK") (fun () -> false) (fun () -> host.Dismiss (); record "accepted" ())
                { Content = dialogCard "Properties" entry.Control.Element [action.Element]
                  FocusOrder = [entry.Control; action]; OnAccept = Some (fun () -> host.Dismiss (); record "accepted" ())
                  OnDismiss = (fun () -> canceled <- canceled+1) }
            host.ShowDialog buildPanel
            let dialogFocus = Focus.currentId.Peek()
            click 312. 170.
            if underlay <> 1 || canceled <> 0 || dialogFocus = oldId || Focus.currentId.Peek() <> dialogFocus then failwith "Modal allowed outside access"
            key host 0xff09u
            if Focus.currentId.Peek() = dialogFocus then failwith "Modal Tab did not navigate"
            key host 0xff0du
            if List.head trace <> "accepted" || Focus.currentId.Peek() <> oldId then failwith "Modal Return or focus restore"
            host.ShowPopover (At(baseLayer,32.,48.)) buildPanel
            click 312. 170.
            if underlay <> 1 || canceled <> 1 || Focus.currentId.Peek() <> oldId then failwith "Popover outside dismiss or focus restore"
        finally dispose ())
