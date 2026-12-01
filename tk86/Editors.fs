module Wisp.Tk86Editors

open System
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Raster

/// Hosts with native clipboard access can supply it here. Standalone Wisp hosts
/// have no clipboard API: by default editor and query instances share a local one.
type TextClipboard = { Read: unit -> string option; Write: string -> unit }
let localClipboard =
    let mutable text = None
    { Read = (fun () -> text); Write = (fun s -> text <- Some s) }

let private clipboardKey clipboard sym ctrl alt selected replace readOnly =
    match sym with
    | 0x63u | 0x43u when ctrl && not alt ->
        selected () |> Option.iter clipboard.Write
        true
    | 0x78u | 0x58u when ctrl && not alt && not readOnly ->
        selected () |> Option.iter (fun s -> clipboard.Write s; replace "")
        true
    | 0x76u | 0x56u when ctrl && not alt && not readOnly ->
        clipboard.Read () |> Option.iter replace
        true
    | _ -> false

/// A single-line address, search or numeric query. Return submits the draft;
/// Escape calls cancel without submitting. Parsing/validation belongs to the caller.
let queryFieldWithClipboard clipboard columns (draft: Signal<string>) disabled submit cancel =
    let key sym _ ctrl alt selected replace =
        match sym with
        | 0xff0du | 0xff8du when not (disabled ()) -> submit (draft.Peek()); true
        | 0xff1bu -> cancel (); true
        | _ -> clipboardKey clipboard sym ctrl alt selected (fun (s:string) ->
                    replace (s.ReplaceLineEndings(" "))) (disabled ())
    entryWithKeys columns draft disabled key ignore

let queryField columns draft disabled submit cancel =
    queryFieldWithClipboard localClipboard columns draft disabled submit cancel

let private inset = 3
let private zeroWidth = textWidth "0"
let private tabWidth = 8 * zeroWidth

let private gap (s:string) i =
    let i = max 0 (min i s.Length)
    if i > 0 && i < s.Length && Char.IsSurrogatePair(s,i-1) then i-1 else i
let private next (s:string) i =
    if i >= s.Length then i elif Char.IsSurrogatePair(s,i) then i+2 else i+1
let private prev (s:string) i = gap s (i-1)
let private step (s:string) i x =
    if s[i] = '\t' then x + tabWidth - x % tabWidth
    else x + glyphWidth (if Char.IsSurrogatePair(s,i) then Char.ConvertToUtf32(s,i)
                         elif Char.IsSurrogate(s[i]) then 0xfffd else int s[i])

[<Struct>]
type private TextRow = { Start: int; Stop: int; Width: int }

// The same visual rows drive painting, hit testing, scrolling and navigation.
// A terminal newline still leaves an editable, empty final line.
let private wrap (s:string) width =
    let rows = ResizeArray<TextRow>()
    let mutable start = 0
    let mutable i = 0
    let mutable x = 0
    while i < s.Length do
        if s[i] = '\n' then
            rows.Add { Start=start; Stop=i; Width=x }
            i <- i+1
            start <- i
            x <- 0
        else
            let x1 = step s i x
            if x1 > width && i > start then
                rows.Add { Start=start; Stop=i; Width=x }
                start <- i
                x <- 0
            else
                x <- x1
                i <- next s i
    rows.Add { Start=start; Stop=i; Width=x }
    rows.ToArray()

let private rowAt (rows:TextRow array) i trailing =
    let mutable lo, hi = 0, rows.Length
    while lo+1 < hi do
        let m = (lo+hi)/2
        if rows[m].Start <= i then lo <- m else hi <- m
    if trailing && lo > 0 && rows[lo].Start = i && rows[lo-1].Stop = i then lo-1 else lo

let private offsetX s row i =
    if i >= row.Stop then row.Width else
    let mutable j, x = row.Start, 0
    while j < i do
        x <- step s j x
        j <- next s j
    x

let private hitRow s row target =
    let rec loop i x =
        if i >= row.Stop then row.Stop else
        let x1 = step s i x
        if target*2 < x+x1 then i else loop (next s i) x1
    loop row.Start 0

let private paintLine (r:Raster) (s:string) row y =
    let mutable i, x = row.Start, 0
    while i < row.Stop do
        let tab = s.IndexOf('\t',i,row.Stop-i)
        let stop = if tab < 0 then row.Stop else tab
        if stop > i then
            let run = s.Substring(i,stop-i)
            r.Text(inset+x,y+ascent,run,0)
            if tab >= 0 then x <- x + textWidth run
        if tab >= 0 then x <- x + tabWidth - x % tabWidth
        i <- stop + 1

type TextEditor =
    { Control: Control
      /// UTF-16 offsets, with the moving end at the insertion caret.
      Select: int -> int -> unit
      Selection: unit -> int * int
      ScrollLines: int -> unit }

/// A classic sunken text widget with character wrapping, native font metrics,
/// pointer capture selection, read-only selection/copy, and pixel-column navigation.
let textEditorWithClipboard clipboard columns rows (value:Signal<string>) readOnly =
    let id = Focus.newId ()
    let caret, anchor = signal 0, signal 0
    let trailing = signal false // end of a soft-wrapped line, not the next line's start
    let first = signal 0
    let mutable goalX = None
    let mutable layoutText : string = null
    let mutable layoutWidth = -1
    let mutable lines = Array.empty<TextRow>
    let visual s w =
        let width = max 1 (w - 2*inset)
        if not (Object.ReferenceEquals(layoutText,s)) || layoutWidth <> width then
            lines <- wrap s width
            layoutText <- s
            layoutWidth <- width
        lines
    let visible h = max 1 ((h - 2*inset)/linespace)
    let firstLine n h pos = Math.Clamp(pos,0,max 0 (n - visible h))
    let measure () = 2*inset + max 1 columns*zeroWidth, 2*inset + max 1 rows*linespace
    let e = surface measure
                (fun () -> value.Value, anchor.Value, caret.Value, trailing.Value, first.Value, Focus.isFocused id, readOnly ())
                (fun r (s,a,b,tail,scroll,focused,locked) ->
                    let lines = visual s r.Width
                    let a,b = gap s a, gap s b
                    let low,high = min a b,max a b
                    let top = firstLine lines.Length r.Height scroll
                    let ci = rowAt lines b tail
                    r.Rect(0,0,r.Width,r.Height,0xffffff)
                    for n = top to min (lines.Length-1) (top + (max 0 (r.Height - 2*inset - 1))/linespace) do
                        let row = lines[n]
                        let y = inset + (n-top)*linespace
                        if high > low && high > row.Start && low <= row.Stop then
                            let x1 = inset + offsetX s row (max low row.Start)
                            let x2 = if high > row.Stop then r.Width-inset else inset + offsetX s row high
                            r.Rect(x1,y,x2-x1,linespace,0xc3c3c3)
                        if focused && not locked && ci = n then
                            r.Rect(inset + offsetX s row b - 1,y,2,linespace,0)
                        paintLine r s row y
                    // Tk clips glyph overhangs, partial rows and the insertion
                    // cursor at the one-pixel text pad inside its sunken bevel.
                    r.Rect(2,2,r.Width-4,1,0xffffff)
                    r.Rect(2,r.Height-3,r.Width-4,1,0xffffff)
                    r.Rect(2,2,1,r.Height-4,0xffffff)
                    r.Rect(r.Width-3,2,1,r.Height-4,0xffffff)
                    Tk86Button.bevel r 1 1 (r.Width-2) (r.Height-2) 0xffffff true
                    Tk86Button.focusRing r focused)
    let width () = if e.Size.W > 0. then int (Math.Round e.Size.W) else fst (measure ())
    let height () = if e.Size.H > 0. then int (Math.Round e.Size.H) else snd (measure ())
    let selection () =
        let s = value.Value
        let a,b = gap s anchor.Value,gap s caret.Value
        min a b,max a b
    let move a b tail =
        let s = value.Peek()
        let a,b = gap s a,gap s b
        let lines = visual s (width ())
        let line = rowAt lines b tail
        let h = height ()
        let top = firstLine lines.Length h (first.Peek())
        batch (fun () ->
            first.Value <- if line < top then line else max top (line-visible h+1)
            anchor.Value <- a
            caret.Value <- b
            trailing.Value <- tail)
    let scroll n =
        let lines = visual (value.Peek()) (width ())
        let h = height ()
        first.Value <- firstLine lines.Length h (firstLine lines.Length h (first.Peek()) + n)
    let replace a (b:int) (insert:string) =
        if not (readOnly ()) then
            let s = value.Peek()
            let insert = insert.ReplaceLineEndings("\n")
            batch (fun () ->
                value.Value <- String.Concat(s.AsSpan(0,a), insert.AsSpan(), s.AsSpan(b))
                move (a+insert.Length) (a+insert.Length) false)
            goalX <- None
    let insert text = let a,b = selection () in replace a b text
    let selected () =
        let a,b = selection ()
        if a = b then None else Some(value.Peek().Substring(a,b-a))
    let wordLeft (s:string) c =
        let mutable i = c
        while i > 0 && Char.IsWhiteSpace(s,prev s i) do i <- prev s i
        if i > 0 then
            let word = Char.IsLetterOrDigit(s,prev s i) || s[prev s i] = '_'
            while i > 0 && not (Char.IsWhiteSpace(s,prev s i)) &&
                  (Char.IsLetterOrDigit(s,prev s i) || s[prev s i] = '_') = word do i <- prev s i
        i
    let wordRight (s:string) c =
        let mutable i = c
        if i < s.Length then
            let word = Char.IsLetterOrDigit(s,i) || s[i] = '_'
            while i < s.Length && not (Char.IsWhiteSpace(s,i)) &&
                  (Char.IsLetterOrDigit(s,i) || s[i] = '_') = word do i <- next s i
            while i < s.Length && Char.IsWhiteSpace(s,i) do i <- next s i
        i
    let key sym shift ctrl alt =
        let s = value.Peek()
        let c = gap s (caret.Peek())
        let lines = visual s (width ())
        let row = rowAt lines c (trailing.Peek())
        let navigate b tail = move (if shift then anchor.Peek() else b) b tail
        let horizontal b tail = goalX <- None; navigate b tail
        let vertical delta =
            let x = match goalX with Some x -> x | None -> offsetX s lines[row] c
            goalX <- Some x
            let dest = lines[Math.Clamp(row+delta,0,lines.Length-1)]
            let b = hitRow s dest x
            navigate b (b = dest.Stop && dest.Stop > dest.Start)
        match sym with
        | _ when clipboardKey clipboard sym ctrl alt selected insert (readOnly ()) -> true
        | 0x61u | 0x41u when ctrl -> goalX <- None; move 0 s.Length false; true
        | 0xff51u -> horizontal (if ctrl then wordLeft s c else prev s c) false; true
        | 0xff53u -> horizontal (if ctrl then wordRight s c else next s c) false; true
        | 0xff52u -> vertical -1; true
        | 0xff54u -> vertical 1; true
        | 0xff55u -> vertical -(visible (height ())); true
        | 0xff56u -> vertical (visible (height ())); true
        | 0xff50u -> horizontal (if ctrl then 0 else lines[row].Start) false; true
        | 0xff57u -> horizontal (if ctrl then s.Length else lines[row].Stop) (not ctrl && lines[row].Width > 0); true
        | 0xff08u | 0xffffu ->
            let a,b = selection ()
            if a <> b then replace a b ""
            elif sym = 0xff08u then replace (if ctrl then wordLeft s c else prev s c) c ""
            else replace c (if ctrl then wordRight s c else next s c) ""
            true
        | 0xff0du | 0xff8du -> insert "\n"; true
        | 0xff09u when not ctrl && not alt -> insert "\t"; true
        | _ when not ctrl && not alt && sym >= 0x20u && sym <= 0xffu -> insert (string (char sym)); true
        | _ when not ctrl && not alt && sym >>> 24 = 1u && Text.Rune.IsValid(int (sym &&& 0xffffffu)) ->
            insert (Char.ConvertFromUtf32(int (sym &&& 0xffffffu))); true
        | _ -> false
    let sink =
        { new IRawInputSink with
            member _.TextInput s = insert s
            member _.KeyDown(_,sym,shift,ctrl,alt) = key sym shift ctrl alt
            member _.KeyUp(_,_,_,_,_) = ()
            member _.Blur() = () }
    let focus () = Focus.focusRaw id sink
    // A plain Tab belongs to writable text; Shift-Tab or Ctrl-Tab can leave
    // the editor. Preview it before the host's normal focus traversal.
    e.OnPreviewKeyDown <- Some(fun _ sym shift ctrl alt ->
        if sym = 0xff09u && not shift && not ctrl && not alt && Focus.currentId.Peek() = id && not (readOnly ()) then
            insert "\t"; true
        else false)
    e.TabFocus <- Some(id, fun () -> focus (); true)
    e.OnPointer <- Some(fun kind x y ->
        if kind <> Up then
            if kind = Down then focus ()
            let s = value.Peek()
            let lines = visual s (width ())
            let top = firstLine lines.Length (height ()) (first.Peek())
            let n = Math.Clamp(top + int (floor ((y-float inset)/float linespace)),0,lines.Length-1)
            let row = lines[n]
            let b = hitRow s row (int x-inset)
            goalX <- None
            move (if kind = Down then b else anchor.Peek()) b (b = row.Stop && b > row.Start))
    e.OnScroll <- Some(fun dy -> if dy <> 0. then scroll (-sign dy * max 1 (int (Math.Round(abs dy/float linespace)))))
    onCleanup (fun () -> if Focus.currentId.Peek() = id then Focus.blur ())
    { Control={ Element=e; Focus=focus }; Select=(fun a b -> goalX <- None; move a b false)
      Selection=selection; ScrollLines=scroll }

let textEditor columns rows value readOnly =
    textEditorWithClipboard localClipboard columns rows value readOnly

/// Content is constructed once, on first activation. While hidden, its subtree,
/// edit selection, scroll position, and all page-local signals remain alive.
type NotebookPage = { Key: string; Title: unit -> string; Closable: bool; Build: unit -> Element }
type Notebook =
    { Control: Control; Active: unit -> string option; Select: string -> bool
      Add: NotebookPage -> unit; Close: string -> bool }

type private Slot = { Page: NotebookPage; mutable Content: (Element * (unit -> unit)) option }
type private Tab = { Key: string; Title: string; Close: bool; X: int; Width: int }
type private TabHit = Pick of string | Cross of string | Plus | Blank

let private tabTitle (s:string) =
    let maxWidth = 192
    let w = textWidth s
    if w <= maxWidth then s,w else
    let tail = textWidth "…"
    let mutable i, x = 0,0
    while i < s.Length && step s i x + tail <= maxWidth do
        x <- step s i x
        i <- next s i
    s.Substring(0,i)+"…", x+tail

/// Add/close affordances are optional; pass None and nonclosable pages for a
/// settings notebook. Keys are unique within a notebook and independent of titles.
let notebook (initial:NotebookPage list) (newPage:(unit -> NotebookPage) option) =
    let slots = ResizeArray<Slot>()
    let index key = slots.FindIndex(fun slot -> slot.Page.Key = key)
    let push (page:NotebookPage) =
        if index page.Key >= 0 then invalidArg "page" "Notebook page keys must be unique."
        slots.Add { Page=page; Content=None }
    initial |> List.iter push
    let revision = signal 0
    let active = signal (initial |> List.tryHead |> Option.map (fun page -> page.Key))
    let metrics = memo (fun () ->
        revision.Value |> ignore
        let mutable x = 0
        slots |> Seq.map (fun slot ->
            let p = slot.Page
            let title,w = tabTitle (p.Title())
            let width = w + 22 + (if p.Closable then 18 else 0)
            let tab = { Key=p.Key; Title=title; Close=p.Closable; X=x; Width=width }
            x <- x + width
            tab) |> Seq.toArray)
    // Classic TNotebook.Tab: 1px border, 3m/1m padding (9px/3px at
    // scaling 1), and 1px solid focus. The last row overlaps the client rim.
    let stripHeight = linespace+10
    let addWidth = if newPage.IsSome then 26 else 0
    let id = Focus.newId ()
    let mutable left = 0
    let pressed = signal Blank
    let extents (tabs:Tab array) = if tabs.Length=0 then 0 else let t=Array.last tabs in t.X+t.Width
    let view (tabs:Tab array) selected width =
        let w = max 0 (width-addWidth)
        let total = extents tabs
        left <- Math.Clamp(left,0,max 0 (total-w))
        match Array.tryFind (fun t -> Some t.Key = selected) tabs with
        | Some t when t.Width >= w -> left <- t.X
        | Some t when t.X < left -> left <- t.X
        | Some t when t.X+t.Width > left+w -> left <- max 0 (t.X+t.Width-w)
        | _ -> ()
        min w total
    let strip =
        surface (fun () -> max 1 (extents metrics.Value+addWidth), stripHeight)
            (fun () -> metrics.Value,active.Value,Focus.isFocused id,pressed.Value)
            (fun r (tabs,selected,focused,pressed) ->
                let plusX = view tabs selected r.Width
                let h = r.Height
                r.Rect(0,0,r.Width,h,0xd9d9d9)
                r.Rect(0,h-1,r.Width,1,0xffffff)
                for t in tabs do
                    let x = t.X-left
                    if x+t.Width > 0 && x < plusX then
                        let sel = Some t.Key = selected
                        let bg = if sel then 0xd9d9d9 else 0xb3b3b3
                        let light,dark = if sel then 0xffffff,0x828282 else 0xfbfbfb,0x6b6b6b
                        let tabH = if sel then h else h-1
                        r.Rect(x,2,t.Width,tabH-2,bg)
                        r.Rect(x+1,1,t.Width-2,1,bg)
                        r.Rect(x+2,0,t.Width-4,1,light)
                        r.Rect(x+1,1,1,1,light)
                        r.Rect(x,2,1,tabH-2,light)
                        r.Rect(x+t.Width-3,0,1,1,dark)
                        r.Rect(x+t.Width-2,1,1,1,dark)
                        r.Rect(x+t.Width-1,2,1,tabH-2,dark)
                        let cy = h/2
                        r.Text(x+11,cy-linespace/2+ascent,t.Title,0)
                        if focused && sel then
                            let fw = t.Width-20-(if t.Close then 18 else 0)
                            let fy = cy-linespace/2-1
                            r.Rect(x+10,fy,fw,1,0); r.Rect(x+10,fy+linespace+1,fw,1,0)
                            r.Rect(x+10,fy,1,linespace+2,0); r.Rect(x+9+fw,fy,1,linespace+2,0)
                        if t.Close then
                            let cx = x+t.Width-12
                            if pressed = Cross t.Key then r.Rect(cx-6,cy-6,13,13,0xa3a3a3)
                            for d = -3 to 3 do
                                r.Rect(cx+d,cy+d,1,1,0); r.Rect(cx+d,cy-d,1,1,0)
                if newPage.IsSome then
                    r.Rect(plusX,0,addWidth,h-1,0xd9d9d9)
                    let y = (h-18)/2
                    Tk86Button.bevel r (plusX+3) y 20 18 0xd9d9d9 (pressed=Plus)
                    r.Rect(plusX+9,y+8,8,2,0); r.Rect(plusX+12,y+5,2,8,0))
    let body = Element()
    body.LayoutFn <- fun e c ->
        if e.Children.Count=0 then e.Size <- BoxConstraints.constrain c { W=0.; H=0. } else
        let child = e.Children[0]
        child.Layout c
        e.Size <- child.Size
    body.PaintFn <- fun e x y -> if e.Children.Count=0 then [] else e.Children[0].Paint(x,y)
    let client = Tk86Surfaces.frame Tk86Surfaces.Raised body
    let root = Element()
    for child in [strip;client] do root.Children.Add child; child.Parent <- Some root
    root.LayoutFn <- fun e c ->
        // Keep intrinsic page dimensions under loose constraints and stretch
        // under tight ones. Only the selected tab covers the client's top rim.
        let stripH = min c.MaxH (float stripHeight)
        client.Y <- max 0. (stripH-1.)
        let tabsWidth = float (max 1 (extents metrics.Value+addWidth))
        client.Layout { MinW=max c.MinW (min c.MaxW tabsWidth); MaxW=c.MaxW
                        MinH=max 0. (c.MinH-client.Y); MaxH=max 0. (c.MaxH-client.Y) }
        strip.Layout(BoxConstraints.tightWH client.Size.W stripH)
        e.Size <- BoxConstraints.constrain c { W=client.Size.W; H=client.Y+client.Size.H }
    root.PaintFn <- fun _ x y -> client.Paint(x,y) @ strip.Paint(x,y)
    effect (fun () ->
        let key = active.Value
        for child in body.Children do child.Parent <- None
        body.Children.Clear()
        key |> Option.iter (fun k ->
            let slot = slots[index k]
            let el =
                match slot.Content with
                | Some(el,_) -> el
                | None ->
                    let el,dispose = createDetachedRoot (fun dispose -> slot.Page.Build(), dispose)
                    slot.Content <- Some(el,dispose)
                    el
            el.Parent <- Some body
            body.Children.Add el)
        markNeedsLayout body) |> ignore
    let mutable focusTabs : unit -> unit = ignore
    let select k =
        let found = index k >= 0
        if found then focusTabs (); active.Value <- Some k
        found
    let add p =
        batch (fun () -> push p; revision.Update ((+) 1); select p.Key |> ignore)
    let close k =
        let i = index k
        if i < 0 || not slots[i].Page.Closable then false else
        let slot = slots[i]
        batch (fun () ->
            slots.RemoveAt i
            revision.Update ((+) 1)
            if active.Peek() = Some k then
                focusTabs ()
                active.Value <- if slots.Count=0 then None else Some slots[min i (slots.Count-1)].Page.Key
            slot.Content |> Option.iter (fun (_,dispose) -> dispose ()))
        true
    let adjacent n =
        if slots.Count>0 then
            let i = active.Peek() |> Option.map index |> Option.defaultValue 0
            select slots[Math.Clamp(i+n,0,slots.Count-1)].Page.Key |> ignore
    let command hit =
        match hit with
        | Pick k -> select k |> ignore
        | Cross k -> close k |> ignore
        | Plus -> newPage |> Option.iter (fun make -> add (make ()))
        | Blank -> ()
    let sink =
        { new IRawInputSink with
            member _.TextInput _ = ()
            member _.KeyUp(_,_,_,_,_) = ()
            member _.Blur() = pressed.Value <- Blank
            member _.KeyDown(_,sym,_,_,_) =
                match sym with
                | 0xff51u -> adjacent -1; true
                | 0xff53u -> adjacent 1; true
                | 0xff50u -> adjacent -slots.Count; true
                | 0xff57u -> adjacent slots.Count; true
                | 0xffffu -> active.Peek() |> Option.iter (fun k -> close k |> ignore); true
                | 0xff63u -> command Plus; true
                | _ -> false }
    focusTabs <- fun () -> Focus.focusRaw id sink
    strip.TabFocus <- Some(id, fun () -> focusTabs (); true)
    // Shortcuts apply to this notebook, not to adjacent editors or a second
    // notebook in the same window. Detached pages aren't in the focus tree.
    let rec ownsFocus target (e:Element) =
        (e.TabFocus |> Option.exists (fun (id,_) -> id = target)) ||
        (e.Children |> Seq.exists (ownsFocus target))
    root.OnPreviewKeyDown <- Some(fun _ sym shift ctrl alt ->
        if not ctrl || alt then false else
        match sym with
        | 0xff09u | 0xfe20u when slots.Count > 1 && ownsFocus (Focus.currentId.Peek()) root ->
            let i = active.Peek() |> Option.map index |> Option.defaultValue 0
            select slots[(i + (if shift then slots.Count-1 else 1)) % slots.Count].Page.Key
        | 0x74u | 0x54u when newPage.IsSome && ownsFocus (Focus.currentId.Peek()) root -> command Plus; true
        | 0x77u | 0x57u when ownsFocus (Focus.currentId.Peek()) root -> active.Peek() |> Option.exists close
        | _ -> false)
    let hit x y =
        if x < 0 || y < 0 || float x >= strip.Size.W || float y >= strip.Size.H then Blank else
        let tabs = metrics.Peek()
        let plusX = view tabs (active.Peek()) (int (Math.Round strip.Size.W))
        if x >= plusX then
            if newPage.IsSome && x < plusX+addWidth then Plus else Blank
        else
            match Array.tryFind (fun t -> x+left >= t.X && x+left < t.X+t.Width) tabs with
            | Some t when t.Close && x+left >= t.X+t.Width-21 -> Cross t.Key
            | Some t -> Pick t.Key
            | None -> Blank
    strip.OnPointer <- Some(fun kind x y ->
        let target = hit (int (floor x)) (int (floor y))
        match kind with
        | Down ->
            focusTabs (); pressed.Value <- target
            match target with Pick k -> select k |> ignore | _ -> ()
        | Up ->
            let was = pressed.Peek()
            pressed.Value <- Blank
            if was = target then match target with Pick _ -> () | _ -> command target
        | Move -> ())
    strip.OnScroll <- Some(fun dy -> if dy <> 0. then adjacent (-sign dy))
    onCleanup (fun () ->
        if Focus.currentId.Peek() = id then Focus.blur ()
        for slot in slots do slot.Content |> Option.iter (fun (_,dispose) -> dispose ()))
    { Control={ Element=root; Focus=focusTabs }; Active=(fun () -> active.Value); Select=select; Add=add; Close=close }
