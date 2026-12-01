module internal Wisp.Keyboard

open System
open System.Runtime.InteropServices
open Wisp.Layout

[<DllImport("libxkbcommon.so.0")>]
extern uint32 private xkb_keysym_to_utf32(uint32 keysym)

let textOfKeysym keysym =
    let scalar = xkb_keysym_to_utf32 keysym
    if scalar >= 32u && scalar <> 127u then Some (Char.ConvertFromUtf32(int scalar)) else None

// Buttons/entries implement traversal independently of their physical child order in
// the focus registry. Walk the attached tree so removed tabs cannot capture input.
let traverse (root: Element) back =
    let focusable = ResizeArray<int * (unit -> bool)>()
    let rec collect (e: Element) =
        if e.BlocksPreviewBehind then focusable.Clear()
        match e.TabFocus with Some target -> focusable.Add target | None -> ()
        for child in e.Children do collect child
    collect root
    let n = focusable.Count
    let index = focusable.FindIndex(fun (id, _) -> id = Focus.currentId.Peek())
    let mutable pos = if index = -1 && back then 0 else index
    let mutable moved = false
    let mutable left = n
    while left > 0 && not moved do
        pos <- (pos + (if back then n-1 else 1)) % n
        moved <- (snd focusable[pos]) ()
        left <- left - 1
    moved

type private Preview = Continue | ToFocus | Handled
let preview root kc sym shift ctrl alt =
    let rec visit (e: Element) =
        let mutable result = Continue
        let mutable i = e.Children.Count - 1
        while i >= 0 && result = Continue do
            result <- visit e.Children[i]
            i <- i-1
        if result <> Continue then result
        elif e.OnPreviewKeyDown |> Option.exists (fun f -> f kc sym shift ctrl alt) then Handled
        elif e.BlocksPreviewBehind then ToFocus
        else Continue
    visit root = Handled

// The direct X11 transport reports the wire keycode in both event fields.
// A raw-input sink needs a keysym, not ASCII guessed from a US map.
module private X11 =
    // Prefix of XkbStateRec, with trailing space for the remaining native fields.
    [<Struct; StructLayout(LayoutKind.Sequential, Size=18)>]
    type State =
        val mutable Group: byte
        val mutable LockedGroup: byte
        val mutable BaseGroup: uint16
        val mutable LatchedGroup: uint16
        val mutable Mods: byte
        val mutable BaseMods: byte
        val mutable LatchedMods: byte
        val mutable LockedMods: byte
    [<DllImport("libX11.so.6")>]
    extern nativeint XOpenDisplay(nativeint name)
    [<DllImport("libX11.so.6")>]
    extern int XCloseDisplay(nativeint display)
    [<DllImport("libX11.so.6")>]
    extern int XkbLookupKeySym(nativeint display, byte key, uint32 modifiers, uint32& consumed, unativeint& sym)
    [<DllImport("libX11.so.6")>]
    extern int XkbGetState(nativeint display, uint32 device, State& state)

type X11Symbols() =
    let connection = lazy (
        let d = X11.XOpenDisplay(0n)
        if d = 0n then invalidOp "Cannot open the X display for keyboard mapping"
        d)
    member _.Resolve(kc:int, sym:uint32, shift:bool, ctrl:bool, alt:bool) =
        if sym <> uint32 kc then sym else
        let display = connection.Value
        let mutable mods = (if shift then 1u else 0u) ||| (if ctrl then 4u else 0u) ||| (if alt then 8u else 0u)
        let mutable state = X11.State()
        if X11.XkbGetState(display, 0x100u, &state) = 0 then
            let extra = state.LatchedMods ||| state.LockedMods ||| (state.BaseMods &&& 0xf0uy)
            mods <- mods ||| uint32 extra ||| ((uint32 state.Group &&& 3u) <<< 13)
        let mutable used = 0u
        let mutable key = 0un
        if X11.XkbLookupKeySym(display, byte kc, mods, &used, &key) <> 0 then uint32 key else 0u
    interface IDisposable with
        member _.Dispose() =
            if connection.IsValueCreated then X11.XCloseDisplay(connection.Value) |> ignore
