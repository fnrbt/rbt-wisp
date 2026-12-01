module Editor.Rope

/// AVL-balanced binary tree with string leaves for efficient text editing.
[<RequireQualifiedAccess>]
type Rope =
    | Leaf of text: string * len: int * lines: int
    | Node of left: Rope * right: Rope * len: int * lines: int * height: int

let private maxLeaf = 1024
let private splitTarget = 512

let private countNewlines (s: string) =
    let mutable c = 0
    for i in 0 .. s.Length - 1 do
        if s.[i] = '\n' then c <- c + 1
    c

// ── Accessors (O(1)) ──────────────────────────────────────

let length = function
    | Rope.Leaf(_, len, _) -> len
    | Rope.Node(_, _, len, _, _) -> len

let lineCount = function
    | Rope.Leaf(_, _, lines) -> lines
    | Rope.Node(_, _, _, lines, _) -> lines

/// Total lines = newline count + 1
let totalLines rope = lineCount rope + 1

let private height = function
    | Rope.Leaf _ -> 0
    | Rope.Node(_, _, _, _, h) -> h

// ── Construction ──────────────────────────────────────────

let empty = Rope.Leaf("", 0, 0)

let private mkLeaf (s: string) =
    Rope.Leaf(s, s.Length, countNewlines s)

let private mkNode left right =
    Rope.Node(left, right,
              length left + length right,
              lineCount left + lineCount right,
              1 + max (height left) (height right))

// ── AVL balancing ─────────────────────────────────────────

let private balanceFactor = function
    | Rope.Node(l, r, _, _, _) -> height r - height l
    | Rope.Leaf _ -> 0

let private rotateLeft = function
    | Rope.Node(a, Rope.Node(b, c, _, _, _), _, _, _) ->
        mkNode (mkNode a b) c
    | n -> n

let private rotateRight = function
    | Rope.Node(Rope.Node(a, b, _, _, _), c, _, _, _) ->
        mkNode a (mkNode b c)
    | n -> n

let private balance node =
    let bf = balanceFactor node
    if bf > 1 then
        match node with
        | Rope.Node(l, r, _, _, _) ->
            if balanceFactor r < 0 then
                mkNode l (rotateRight r) |> rotateLeft
            else rotateLeft node
        | _ -> node
    elif bf < -1 then
        match node with
        | Rope.Node(l, r, _, _, _) ->
            if balanceFactor l > 0 then
                mkNode (rotateLeft l) r |> rotateRight
            else rotateRight node
        | _ -> node
    else node

// ── Core operations ───────────────────────────────────────

let rec concat left right =
    if length left = 0 then right
    elif length right = 0 then left
    else
        let lh = height left
        let rh = height right
        if lh > rh + 1 then
            // Left is taller — walk down right spine of left
            match left with
            | Rope.Node(ll, lr, _, _, _) ->
                let newRight = concat lr right
                mkNode ll newRight |> balance
            | _ -> mkNode left right |> balance
        elif rh > lh + 1 then
            // Right is taller — walk down left spine of right
            match right with
            | Rope.Node(rl, rr, _, _, _) ->
                let newLeft = concat left rl
                mkNode newLeft rr |> balance
            | _ -> mkNode left right |> balance
        else
            mkNode left right |> balance

let rec split pos rope =
    match rope with
    | Rope.Leaf(text, len, _) ->
        let pos = max 0 (min pos len)
        (mkLeaf (text.Substring(0, pos)), mkLeaf (text.Substring(pos)))
    | Rope.Node(left, right, _, _, _) ->
        let ll = length left
        if pos <= ll then
            let (a, b) = split pos left
            (a, concat b right)
        else
            let (a, b) = split (pos - ll) right
            (concat left a, b)

let ofString (s: string) =
    if s.Length = 0 then empty
    else
        let chunks = ResizeArray<Rope>()
        let mutable i = 0
        while i < s.Length do
            let chunkLen = min splitTarget (s.Length - i)
            chunks.Add(mkLeaf (s.Substring(i, chunkLen)))
            i <- i + chunkLen
        // Build balanced tree bottom-up
        let rec buildTree (arr: ResizeArray<Rope>) lo hi =
            if lo = hi then arr.[lo]
            elif lo + 1 = hi then concat arr.[lo] arr.[hi]
            else
                let mid = (lo + hi) / 2
                concat (buildTree arr lo mid) (buildTree arr (mid + 1) hi)
        buildTree chunks 0 (chunks.Count - 1)

let rec toString rope =
    let sb = System.Text.StringBuilder(length rope)
    let rec collect = function
        | Rope.Leaf(text, _, _) -> sb.Append(text) |> ignore
        | Rope.Node(left, right, _, _, _) -> collect left; collect right
    collect rope
    sb.ToString()

// ── Editing operations (built on split/concat) ───────────

let insert pos text rope =
    let (a, b) = split pos rope
    concat (concat a (ofString text)) b

let delete start count rope =
    let (a, rest) = split start rope
    let (_, b) = split count rest
    concat a b

// ── Substring extraction ─────────────────────────────────

let substring start count rope =
    let (_, rest) = split start rope
    let (mid, _) = split count rest
    toString mid

let rec charAt pos rope =
    match rope with
    | Rope.Leaf(text, len, _) ->
        if pos >= 0 && pos < len then text.[pos] else '\000'
    | Rope.Node(left, right, _, _, _) ->
        let ll = length left
        if pos < ll then charAt pos left
        else charAt (pos - ll) right

// ── RopeReader — cached leaf access for sequential reads ─

type RopeReader(rope: Rope) =
    let mutable cachedLeaf : string = null
    let mutable cachedStart : int = 0
    let mutable cachedEnd : int = 0
    let totalLen = length rope

    let loadLeaf pos =
        let rec findLeaf offset node =
            match node with
            | Rope.Leaf(text, len, _) ->
                cachedLeaf <- text
                cachedStart <- offset
                cachedEnd <- offset + len
            | Rope.Node(left, right, _, _, _) ->
                let ll = length left
                if pos < offset + ll then findLeaf offset left
                else findLeaf (offset + ll) right
        if pos >= 0 && pos < totalLen then
            findLeaf 0 rope

    member _.Length = totalLen

    member _.CharAt(pos: int) : char =
        if pos < 0 || pos >= totalLen then '\000'
        elif pos >= cachedStart && pos < cachedEnd && (cachedLeaf <> null) then
            cachedLeaf.[pos - cachedStart]
        else
            loadLeaf pos
            if cachedLeaf <> null && pos >= cachedStart && pos < cachedEnd then
                cachedLeaf.[pos - cachedStart]
            else '\000'

    member _.EqualsAt(pos: int, s: string, ignoreCase: bool) : bool =
        if pos < 0 || pos + s.Length > totalLen then false
        else
            let mutable i = 0
            let mutable ok = true
            while ok && i < s.Length do
                let rc =
                    let p = pos + i
                    if p >= cachedStart && p < cachedEnd && (cachedLeaf <> null) then
                        cachedLeaf.[p - cachedStart]
                    else
                        loadLeaf p
                        if cachedLeaf <> null && p >= cachedStart && p < cachedEnd then
                            cachedLeaf.[p - cachedStart]
                        else '\000'
                let sc = s.[i]
                if ignoreCase then
                    if System.Char.ToLowerInvariant(rc) <> System.Char.ToLowerInvariant(sc) then ok <- false
                else
                    if rc <> sc then ok <- false
                i <- i + 1
            ok

    member _.Substring(pos: int, len: int) : string =
        substring pos len rope

    member this.IndexOf(needle: string, startPos: int, endPos: int, ignoreCase: bool) : int =
        if needle.Length = 0 || startPos < 0 || startPos + needle.Length > endPos then -1
        else
            let mutable i = startPos
            let limit = endPos - needle.Length
            let mutable found = -1
            while found < 0 && i <= limit do
                if this.EqualsAt(i, needle, ignoreCase) then
                    found <- i
                else
                    i <- i + 1
            found

    member this.LastIndexOf(needle: string, startPos: int, endPos: int, ignoreCase: bool) : int =
        if needle.Length = 0 || endPos < 0 then -1
        else
            let mutable i = min startPos (totalLen - needle.Length)
            let mutable found = -1
            while found < 0 && i >= endPos do
                if this.EqualsAt(i, needle, ignoreCase) then
                    found <- i
                else
                    i <- i - 1
            found

let createReader (rope: Rope) : RopeReader = RopeReader(rope)

// ── Line operations ──────────────────────────────────────

let lineStartOffset lineIdx rope =
    if lineIdx <= 0 then 0
    else
        let text = toString rope
        let mutable line = 0
        let mutable i = 0
        while i < text.Length && line < lineIdx do
            if text.[i] = '\n' then line <- line + 1
            i <- i + 1
        if line < lineIdx then text.Length else i

let lineEndOffset lineIdx rope =
    let start = lineStartOffset lineIdx rope
    let text = toString rope
    let mutable i = start
    while i < text.Length && text.[i] <> '\n' do
        i <- i + 1
    i

let lineOfOffset offset rope =
    let text = toString rope
    let offset = max 0 (min offset text.Length)
    let mutable line = 0
    for i in 0 .. offset - 1 do
        if text.[i] = '\n' then line <- line + 1
    line

let lineText lineIdx rope =
    let s = lineStartOffset lineIdx rope
    let e = lineEndOffset lineIdx rope
    substring s (e - s) rope
