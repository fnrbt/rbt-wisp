module Editor.TextTransform

open Editor.Rope

// ═══════════════════════════════════════════════════════════
//  Cursor — kakoune-inspired: anchor (fixed) + head (moving)
// ═══════════════════════════════════════════════════════════

type Cursor = {
    Anchor: int     // fixed end of selection
    Head: int       // cursor/moving end
}

module Cursor =
    let point n = { Anchor = n; Head = n }
    let range a h = { Anchor = a; Head = h }
    let lo c = min c.Anchor c.Head
    let hi c = max c.Anchor c.Head
    let len c = hi c - lo c
    let isPoint c = c.Anchor = c.Head

    let text (doc: Rope) c =
        let s = lo c
        let e = hi c
        if e > s then Rope.substring s (e - s) doc else ""

    // Adjust cursor after an edit at `pos` with `delta` (positive = insert, negative = delete)
    let adjust pos delta c =
        let shift off = if off > pos then off + delta elif off >= pos && delta < 0 then pos else off
        { Anchor = shift c.Anchor; Head = shift c.Head }

// ═══════════════════════════════════════════════════════════
//  Context — multi-cursor, registers, narrowing
// ═══════════════════════════════════════════════════════════

type Ctx = {
    Doc: Rope
    Cursors: Cursor list            // non-empty; head of list = primary
    Marks: Map<string, int>         // named positions (adjusted on edits)
    Regs: Map<string, string list>  // named registers, one value per cursor
    Clip: (int * int) option        // narrowing/restriction
    ReaderCache: Rope.RopeReader option ref  // shared across record copies; reset on Doc change
}

module Ctx =
    let create doc =
        { Doc = doc; Cursors = [Cursor.point 0]
          Marks = Map.empty; Regs = Map.empty; Clip = None
          ReaderCache = ref None }

    let ofString s = create (Rope.ofString s)
    let text ctx = Rope.toString ctx.Doc

    let reader ctx =
        match ctx.ReaderCache.Value with
        | Some r -> r
        | None ->
            let r = Rope.createReader ctx.Doc
            ctx.ReaderCache.Value <- Some r
            r

    let clipStart ctx = match ctx.Clip with Some(s, _) -> s | None -> 0
    let clipEnd ctx = match ctx.Clip with Some(_, e) -> e | None -> Rope.length ctx.Doc
    let clamp ctx n = max (clipStart ctx) (min n (clipEnd ctx))

    let primary ctx = List.head ctx.Cursors
    let head ctx = (primary ctx).Head

    let selectedText ctx =
        let c = primary ctx
        if Cursor.isPoint c then None
        else Some (Cursor.text ctx.Doc c)

    let allSelectedTexts ctx =
        ctx.Cursors |> List.map (fun c ->
            if Cursor.isPoint c then "" else Cursor.text ctx.Doc c)

// ═══════════════════════════════════════════════════════════
//  AST — positions, spans, operations
// ═══════════════════════════════════════════════════════════

type Pos =
    | Offset of int
    | LineCol of int * int
    | Here
    | FindFwd of string
    | FindBack of string
    | Sol | Eol | Sod | Eod
    | MarkRef of string
    | WordFwd | WordBack

type Span =
    | Between of Pos * Pos
    | SLine | SWord | SAll
    | SFind of string

type Op =
    | Goto of Pos
    | Select of Span
    | Ins of string
    | Del
    | Rep of string
    | Upper | Lower
    | Surround of string * string
    | SetMark of string
    | JumpMark of string
    | Yank of string
    | Put of string
    | SetClip of Pos * Pos
    | ClearClip
    | Block of Op list
    | Times of int * Op list
    | Each of string * Op list
    // ── Kakoune: cursor-set operations ──
    | SelectAll of string           // create cursor at every match
    | SplitSels of string           // split each selection by pattern
    | KeepSels of string            // keep cursors whose selection matches
    | RejectSels of string          // remove cursors whose selection matches
    | MergeCursors                  // merge overlapping
    | Collapse                      // drop to primary cursor only

// ═══════════════════════════════════════════════════════════
//  Resolver — positions & spans to concrete offsets
// ═══════════════════════════════════════════════════════════

let private isWordChar (c: char) =
    System.Char.IsLetterOrDigit(c) || c = '_'

// Resolve position relative to a specific cursor head and the doc
let resolvePos (doc: Rope) (clipOpt: (int * int) option) (cursorHead: int) (marks: Map<string, int>) (pos: Pos) : int =
    let clipS = match clipOpt with Some(s, _) -> s | None -> 0
    let clipE = match clipOpt with Some(_, e) -> e | None -> Rope.length doc
    let clamp n = max clipS (min n clipE)
    match pos with
    | Offset n -> clamp n
    | LineCol(line, col) ->
        let maxLine = Rope.totalLines doc - 1
        let line = max 0 (min line maxLine)
        let s = Rope.lineStartOffset line doc
        let e = Rope.lineEndOffset line doc
        clamp (min (s + col) e)
    | Here -> cursorHead
    | FindFwd pat ->
        let r = Rope.createReader doc
        let needle = pat.ToLowerInvariant()
        let docLen = r.Length
        let start = min (cursorHead + 1) docLen
        match r.IndexOf(needle, start, clipE, true) with
        | idx when idx >= 0 -> idx
        | _ ->
            match r.IndexOf(needle, clipS, clipE, true) with
            | idx when idx >= 0 -> idx
            | _ -> cursorHead
    | FindBack pat ->
        let r = Rope.createReader doc
        let needle = pat.ToLowerInvariant()
        let searchEnd = max 0 (cursorHead - 1)
        if searchEnd < clipS then cursorHead
        else
            match r.LastIndexOf(needle, searchEnd, clipS, true) with
            | idx when idx >= 0 -> idx
            | _ -> cursorHead
    | Sol ->
        let line = Rope.lineOfOffset cursorHead doc
        clamp (Rope.lineStartOffset line doc)
    | Eol ->
        let line = Rope.lineOfOffset cursorHead doc
        clamp (Rope.lineEndOffset line doc)
    | Sod -> clipS
    | Eod -> clipE
    | MarkRef name ->
        match Map.tryFind name marks with
        | Some off -> clamp off
        | None -> cursorHead
    | WordFwd ->
        let r = Rope.createReader doc
        let mutable p = cursorHead
        while p < clipE && p < r.Length && isWordChar (r.CharAt(p)) do p <- p + 1
        while p < clipE && p < r.Length && not (isWordChar (r.CharAt(p))) do p <- p + 1
        p
    | WordBack ->
        let r = Rope.createReader doc
        let mutable p = cursorHead
        while p > clipS && p > 0 && not (isWordChar (r.CharAt(p-1))) do p <- p - 1
        while p > clipS && p > 0 && isWordChar (r.CharAt(p-1)) do p <- p - 1
        p

let resolveSpan (doc: Rope) (clipOpt: (int * int) option) (cursorHead: int) (marks: Map<string, int>) (span: Span) : int * int =
    let resolve = resolvePos doc clipOpt cursorHead marks
    let clipS = match clipOpt with Some(s, _) -> s | None -> 0
    let clipE = match clipOpt with Some(_, e) -> e | None -> Rope.length doc
    match span with
    | Between(a, b) ->
        let pa = resolve a
        let pb = resolve b
        (min pa pb, max pa pb)
    | SLine ->
        let line = Rope.lineOfOffset cursorHead doc
        let s = Rope.lineStartOffset line doc
        let e = Rope.lineEndOffset line doc
        (max s clipS, min e clipE)
    | SWord ->
        let r = Rope.createReader doc
        let mutable s = cursorHead
        let mutable e = cursorHead
        while s > clipS && s > 0 && isWordChar (r.CharAt(s-1)) do s <- s - 1
        while e < clipE && e < r.Length && isWordChar (r.CharAt(e)) do e <- e + 1
        (s, e)
    | SAll -> (clipS, clipE)
    | SFind pat ->
        let r = Rope.createReader doc
        let needle = pat.ToLowerInvariant()
        match r.IndexOf(needle, cursorHead, clipE, true) with
        | idx when idx >= 0 -> (idx, idx + needle.Length)
        | _ -> (cursorHead, cursorHead)

// ═══════════════════════════════════════════════════════════
//  Multi-cursor editing helpers
// ═══════════════════════════════════════════════════════════

let private adjustMarks (pos: int) (delta: int) (marks: Map<string, int>) =
    marks |> Map.map (fun _ off -> if off >= pos then off + delta else off)

let private adjustMarksDelete (pos: int) (len: int) (marks: Map<string, int>) =
    marks |> Map.map (fun _ off ->
        if off >= pos + len then off - len
        elif off >= pos then pos
        else off)

/// Apply a movement/selection op to each cursor independently (no doc change)
let private mapCursors (f: Cursor -> Cursor) (ctx: Ctx) : Ctx =
    { ctx with Cursors = ctx.Cursors |> List.map f }

/// Apply an editing op to each cursor, processing back-to-front for stable offsets
let private editCursors (f: Cursor -> Rope -> Rope * Cursor * int (* delta *)) (ctx: Ctx) : Ctx =
    let indexed = ctx.Cursors |> List.mapi (fun i c -> (i, c))
    let sorted = indexed |> List.sortByDescending (fun (_, c) -> Cursor.lo c)
    let results = Array.zeroCreate ctx.Cursors.Length
    let stored = System.Collections.Generic.List<int>()
    let mutable doc = ctx.Doc
    let mutable marks = ctx.Marks
    for (origIdx, cursor) in sorted do
        let (newDoc, newCursor, delta) = f cursor doc
        if delta <> 0 then
            let editPos = Cursor.lo cursor
            if delta > 0 then marks <- adjustMarks editPos delta marks
            else marks <- adjustMarksDelete editPos (-delta) marks
            // Adjust already-stored cursors (at higher positions) by the delta
            for prevIdx in stored do
                let prev = results.[prevIdx]
                results.[prevIdx] <- { Anchor = prev.Anchor + delta; Head = prev.Head + delta }
        doc <- newDoc
        results.[origIdx] <- newCursor
        stored.Add(origIdx)
    { ctx with Doc = doc; Cursors = Array.toList results; Marks = marks; ReaderCache = ref None }

/// Merge overlapping/adjacent cursors
let private mergeCursors (cursors: Cursor list) : Cursor list =
    if cursors.Length <= 1 then cursors
    else
        let sorted = cursors |> List.sortBy Cursor.lo
        let mutable merged = [List.head sorted]
        for c in List.tail sorted do
            let top = List.head merged
            if Cursor.lo c <= Cursor.hi top then
                // Overlapping — merge
                let m = { Anchor = min (Cursor.lo top) (Cursor.lo c)
                          Head = max (Cursor.hi top) (Cursor.hi c) }
                merged <- m :: List.tail merged
            else
                merged <- c :: merged
        List.rev merged

/// Find all matches of needle (case-insensitive) in doc within clip
let private findAllMatches (needle: string) (doc: Rope) (clipOpt: (int * int) option) : (int * int) list =
    if needle.Length = 0 then []
    else
        let r = Rope.createReader doc
        let needleLower = needle.ToLowerInvariant()
        let clipS = match clipOpt with Some(s, _) -> s | None -> 0
        let clipE = match clipOpt with Some(_, e) -> e | None -> r.Length
        let results = ResizeArray<int * int>()
        let mutable i = clipS
        while i <= clipE - needleLower.Length do
            let idx = r.IndexOf(needleLower, i, clipE, true)
            if idx >= 0 then
                results.Add((idx, idx + needleLower.Length))
                i <- idx + 1
            else
                i <- clipE
        results |> Seq.toList

// ═══════════════════════════════════════════════════════════
//  Executor — apply ops to context (multi-cursor aware)
// ═══════════════════════════════════════════════════════════

let rec apply (ctx: Ctx) (op: Op) : Ctx =
    let rp curHead pos = resolvePos ctx.Doc ctx.Clip curHead ctx.Marks pos
    let rs curHead span = resolveSpan ctx.Doc ctx.Clip curHead ctx.Marks span

    match op with
    // ── Movement (per-cursor) ──
    | Goto pos ->
        mapCursors (fun c -> Cursor.point (rp c.Head pos)) ctx

    | Select span ->
        match span with
        | SAll ->
            let (s, e) = rs 0 SAll
            { ctx with Cursors = [Cursor.range s e] }
        | _ ->
            mapCursors (fun c ->
                let (s, e) = rs c.Head span
                Cursor.range s e) ctx

    // ── Editing (per-cursor, back-to-front) ──
    | Ins text ->
        editCursors (fun c doc ->
            let pos = c.Head
            let newDoc = Rope.insert pos text doc
            (newDoc, Cursor.point (pos + text.Length), text.Length)
        ) ctx

    | Del ->
        editCursors (fun c doc ->
            if Cursor.isPoint c then (doc, c, 0)
            else
                let s = Cursor.lo c
                let len = Cursor.len c
                let newDoc = Rope.delete s len doc
                (newDoc, Cursor.point s, -len)
        ) ctx

    | Rep text ->
        editCursors (fun c doc ->
            if Cursor.isPoint c then (doc, c, 0)
            else
                let s = Cursor.lo c
                let oldLen = Cursor.len c
                let newDoc = Rope.delete s oldLen doc |> Rope.insert s text
                (newDoc, Cursor.point (s + text.Length), text.Length - oldLen)
        ) ctx

    | Upper ->
        editCursors (fun c doc ->
            if Cursor.isPoint c then (doc, c, 0)
            else
                let s = Cursor.lo c
                let len = Cursor.len c
                let t = Rope.substring s len doc
                let u = t.ToUpperInvariant()
                let newDoc = Rope.delete s len doc |> Rope.insert s u
                (newDoc, c, 0)
        ) ctx

    | Lower ->
        editCursors (fun c doc ->
            if Cursor.isPoint c then (doc, c, 0)
            else
                let s = Cursor.lo c
                let len = Cursor.len c
                let t = Rope.substring s len doc
                let l = t.ToLowerInvariant()
                let newDoc = Rope.delete s len doc |> Rope.insert s l
                (newDoc, c, 0)
        ) ctx

    | Surround(before, after) ->
        editCursors (fun c doc ->
            if Cursor.isPoint c then (doc, c, 0)
            else
                let s = Cursor.lo c
                let e = Cursor.hi c
                let newDoc = Rope.insert e after doc |> Rope.insert s before
                let totalDelta = before.Length + after.Length
                (newDoc, Cursor.range s (e + totalDelta), totalDelta)
        ) ctx

    // ── Marks & registers ──
    | SetMark name ->
        let h = (Ctx.primary ctx).Head
        { ctx with Marks = Map.add name h ctx.Marks }

    | JumpMark name ->
        match Map.tryFind name ctx.Marks with
        | Some off -> { ctx with Cursors = [Cursor.point off] }
        | None -> ctx

    | Yank reg ->
        let texts = Ctx.allSelectedTexts ctx
        { ctx with Regs = Map.add reg texts ctx.Regs }

    | Put reg ->
        match Map.tryFind reg ctx.Regs with
        | Some texts ->
            let pairs = List.zip ctx.Cursors (texts @ List.replicate (max 0 (ctx.Cursors.Length - texts.Length)) "")
            let indexed = pairs |> List.mapi (fun i (c, t) -> (i, c, t))
            let sorted = indexed |> List.sortByDescending (fun (_, c, _) -> c.Head)
            let results = Array.zeroCreate ctx.Cursors.Length
            let mutable doc = ctx.Doc
            for (origIdx, cursor, text) in sorted do
                let newDoc = Rope.insert cursor.Head text doc
                doc <- newDoc
                results.[origIdx] <- Cursor.point (cursor.Head + text.Length)
            { ctx with Doc = doc; Cursors = Array.toList results; ReaderCache = ref None }
        | None -> ctx

    // ── Narrowing ──
    | SetClip(a, b) ->
        let h = (Ctx.primary ctx).Head
        let pa = rp h a
        let pb = rp h b
        { ctx with Clip = Some(min pa pb, max pa pb) }

    | ClearClip ->
        { ctx with Clip = None }

    // ── Control flow ──
    | Block ops -> List.fold apply ctx ops

    | Times(n, ops) ->
        let mutable c = ctx
        for _ in 1 .. n do c <- List.fold apply c ops
        c

    | Each(pat, ops) ->
        let needle = pat.ToLowerInvariant()
        let mutable c = { ctx with Cursors = [Cursor.point (Ctx.clipStart ctx)] }
        let mutable cont = true
        while cont do
            let r = Ctx.reader c
            let clipE = Ctx.clipEnd c
            let curHead = (Ctx.primary c).Head
            let idx = r.IndexOf(needle, curHead, clipE, true)
            if idx >= 0 then
                c <- { c with Cursors = [Cursor.range idx (idx + needle.Length)] }
                let posBefore = idx
                c <- List.fold apply c ops
                if (Ctx.primary c).Head <= posBefore then
                    c <- { c with Cursors = [Cursor.point (posBefore + 1)] }
            else
                cont <- false
        c

    // ── Kakoune: cursor-set operations ──
    | SelectAll pat ->
        let matches = findAllMatches pat ctx.Doc ctx.Clip
        if matches.IsEmpty then ctx
        else
            let cursors = matches |> List.map (fun (s, e) -> Cursor.range s e)
            { ctx with Cursors = cursors }

    | SplitSels pat ->
        // Kakoune-style: split each selection by pattern (separator), producing
        // cursors on the regions *between* matches (like String.Split)
        let newCursors =
            ctx.Cursors |> List.collect (fun c ->
                if Cursor.isPoint c then [c]
                else
                    let s = Cursor.lo c
                    let e = Cursor.hi c
                    let subClip = Some(s, e)
                    let matches = findAllMatches pat ctx.Doc subClip
                    if matches.IsEmpty then [c]
                    else
                        let mutable parts = []
                        let mutable pos = s
                        for (ms, me) in matches do
                            if ms > pos then
                                parts <- Cursor.range pos ms :: parts
                            pos <- me
                        if pos < e then
                            parts <- Cursor.range pos e :: parts
                        let parts = List.rev parts
                        if parts.IsEmpty then [c] else parts)
        { ctx with Cursors = if newCursors.IsEmpty then ctx.Cursors else newCursors }

    | KeepSels pat ->
        let needle = pat.ToLowerInvariant()
        let kept =
            ctx.Cursors |> List.filter (fun c ->
                let t = (Cursor.text ctx.Doc c).ToLowerInvariant()
                t.Contains(needle))
        { ctx with Cursors = if kept.IsEmpty then ctx.Cursors else kept }

    | RejectSels pat ->
        let needle = pat.ToLowerInvariant()
        let kept =
            ctx.Cursors |> List.filter (fun c ->
                let t = (Cursor.text ctx.Doc c).ToLowerInvariant()
                not (t.Contains(needle)))
        { ctx with Cursors = if kept.IsEmpty then ctx.Cursors else kept }

    | MergeCursors ->
        { ctx with Cursors = mergeCursors ctx.Cursors }

    | Collapse ->
        { ctx with Cursors = [Ctx.primary ctx] }

let run (ops: Op list) (ctx: Ctx) : Ctx =
    List.fold apply ctx ops

// ═══════════════════════════════════════════════════════════
//  Pattern<'a> — SNOBOL/Icon-inspired failable matching
// ═══════════════════════════════════════════════════════════
//
//  A Pattern tries to match at the current cursor position.
//  It can succeed (Some) or fail (None). On success, the
//  cursor advances past the match.
//
//  This is a scanning model: the cursor acts as the scan
//  pointer, like Icon's string scanning (s ? expr).

type Pattern<'a> = Ctx -> (Ctx * 'a) option

module Pattern =
    // ── Primitives ──────────────────────────────────────

    /// Match literal string (case-insensitive). Advances cursor.
    let lit (s: string) : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        if h + s.Length <= r.Length then
            if r.EqualsAt(h, s, true) then
                Some ({ ctx with Cursors = [Cursor.point (h + s.Length)] }, r.Substring(h, s.Length))
            else None
        else None

    /// Match exactly n characters. Advances cursor.
    let len (n: int) : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        if h + n <= r.Length then
            let sub = r.Substring(h, n)
            Some ({ ctx with Cursors = [Cursor.point (h + n)] }, sub)
        else None

    /// Match single char satisfying predicate
    let sat (pred: char -> bool) : Pattern<char> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        if h < r.Length then
            let ch = r.CharAt(h)
            if pred ch then
                Some ({ ctx with Cursors = [Cursor.point (h + 1)] }, ch)
            else None
        else None

    /// Match single char from set
    let any (chars: string) : Pattern<char> =
        sat (fun c -> chars.IndexOf(c) >= 0)

    /// Match single char NOT in set
    let notAny (chars: string) : Pattern<char> =
        sat (fun c -> chars.IndexOf(c) < 0)

    /// Match longest run of chars from set (at least 1). SNOBOL SPAN.
    let span (chars: string) : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        let mutable p = h
        while p < r.Length && chars.IndexOf(r.CharAt(p)) >= 0 do p <- p + 1
        if p > h then
            Some ({ ctx with Cursors = [Cursor.point p] }, r.Substring(h, p - h))
        else None

    /// Match up to (not including) first char from set. SNOBOL BREAK.
    /// Succeeds even if zero chars matched (stops at set char or end).
    let break' (chars: string) : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        let mutable p = h
        while p < r.Length && chars.IndexOf(r.CharAt(p)) < 0 do p <- p + 1
        if p < r.Length then
            Some ({ ctx with Cursors = [Cursor.point p] }, r.Substring(h, p - h))
        else None

    /// Match a word (sequence of word chars, at least 1)
    let word : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        let mutable p = h
        while p < r.Length && isWordChar (r.CharAt(p)) do p <- p + 1
        if p > h then
            Some ({ ctx with Cursors = [Cursor.point p] }, r.Substring(h, p - h))
        else None

    /// Match rest of current line
    let restOfLine : Pattern<string> = fun ctx ->
        let h = Ctx.head ctx
        let r = Ctx.reader ctx
        let mutable p = h
        while p < r.Length && r.CharAt(p) <> '\n' do p <- p + 1
        Some ({ ctx with Cursors = [Cursor.point p] }, r.Substring(h, p - h))

    /// Assert position without consuming. Succeeds if pred is true.
    let guard (pred: Ctx -> bool) : Pattern<unit> = fun ctx ->
        if pred ctx then Some (ctx, ()) else None

    /// Assert at end of doc/clip
    let atEnd : Pattern<unit> = fun ctx ->
        if Ctx.head ctx >= Ctx.clipEnd ctx then Some (ctx, ()) else None

    // ── Combinators ─────────────────────────────────────

    /// Alternation: try a, if fails try b (SNOBOL |, Icon |)
    let alt (a: Pattern<'a>) (b: Pattern<'a>) : Pattern<'a> = fun ctx ->
        match a ctx with
        | Some _ as r -> r
        | None -> b ctx

    /// Sequence: match a then b, return b's result
    let andThen (a: Pattern<'a>) (b: Pattern<'b>) : Pattern<'b> = fun ctx ->
        match a ctx with
        | Some (ctx', _) -> b ctx'
        | None -> None

    /// Sequence: match a then b, return both results
    let andBoth (a: Pattern<'a>) (b: Pattern<'b>) : Pattern<'a * 'b> = fun ctx ->
        match a ctx with
        | Some (ctx', ra) ->
            match b ctx' with
            | Some (ctx'', rb) -> Some (ctx'', (ra, rb))
            | None -> None
        | None -> None

    /// Map over result
    let map (f: 'a -> 'b) (p: Pattern<'a>) : Pattern<'b> = fun ctx ->
        match p ctx with
        | Some (ctx', a) -> Some (ctx', f a)
        | None -> None

    /// Bind (monadic)
    let bind (f: 'a -> Pattern<'b>) (p: Pattern<'a>) : Pattern<'b> = fun ctx ->
        match p ctx with
        | Some (ctx', a) -> f a ctx'
        | None -> None

    /// Optional: succeed with None if pattern fails
    let opt (p: Pattern<'a>) : Pattern<'a option> = fun ctx ->
        match p ctx with
        | Some (ctx', a) -> Some (ctx', Some a)
        | None -> Some (ctx, None)

    /// Zero or more (greedy)
    let many (p: Pattern<'a>) : Pattern<'a list> = fun ctx ->
        let mutable c = ctx
        let results = ResizeArray<'a>()
        let mutable cont = true
        while cont do
            match p c with
            | Some (c', a) when Ctx.head c' > Ctx.head c ->
                results.Add(a)
                c <- c'
            | _ -> cont <- false
        Some (c, results |> Seq.toList)

    /// One or more (greedy)
    let many1 (p: Pattern<'a>) : Pattern<'a list> = fun ctx ->
        match many p ctx with
        | Some (_, []) -> None
        | r -> r

    /// Capture: return the text consumed by pattern, along with its result
    let capture (p: Pattern<'a>) : Pattern<string * 'a> = fun ctx ->
        let h0 = Ctx.head ctx
        match p ctx with
        | Some (ctx', a) ->
            let h1 = Ctx.head ctx'
            let captured = (Ctx.reader ctx).Substring(h0, h1 - h0)
            Some (ctx', (captured, a))
        | None -> None

    /// Look-ahead: test pattern without consuming input (Emacs looking-at)
    let lookAhead (p: Pattern<'a>) : Pattern<'a> = fun ctx ->
        match p ctx with
        | Some (_, a) -> Some (ctx, a)  // restore original context
        | None -> None

    /// Negative look-ahead: succeed (unit) only if pattern fails
    let notFollowedBy (p: Pattern<'a>) : Pattern<unit> = fun ctx ->
        match p ctx with
        | Some _ -> None
        | None -> Some (ctx, ())

    // ── Operators ───────────────────────────────────────

    /// Alternation operator
    let ( <|> ) a b = alt a b

    /// Sequence, keep right
    let ( >>. ) a b = andThen a b

    /// Sequence, keep left
    let ( .>> ) (a: Pattern<'a>) (b: Pattern<'b>) : Pattern<'a> = fun ctx ->
        match a ctx with
        | Some (ctx', ra) ->
            match b ctx' with
            | Some (ctx'', _) -> Some (ctx'', ra)
            | None -> None
        | None -> None

    /// Sequence, keep both
    let ( .>>. ) a b = andBoth a b

    // ── Scanning: find pattern forward ──────────────────

    /// Scan forward from cursor to find pattern. Returns match + advances cursor past it.
    /// Like SNOBOL's unanched mode: skip arbitrary prefix to find match.
    let scan (p: Pattern<'a>) : Pattern<'a> = fun ctx ->
        let mutable pos = Ctx.head ctx
        let docLen = Rope.length ctx.Doc
        let clipE = Ctx.clipEnd ctx
        let mutable result = None
        while pos <= min docLen clipE && result.IsNone do
            let c = { ctx with Cursors = [Cursor.point pos] }
            match p c with
            | Some _ as r -> result <- r
            | None -> pos <- pos + 1
        result

    /// Find all non-overlapping matches of pattern, return their positions
    let scanAll (p: Pattern<'a>) : Ctx -> (int * int * 'a) list = fun ctx ->
        let mutable pos = Ctx.clipStart ctx
        let docLen = Rope.length ctx.Doc
        let clipE = Ctx.clipEnd ctx
        let results = ResizeArray<int * int * 'a>()
        while pos <= min docLen clipE do
            let c = { ctx with Cursors = [Cursor.point pos] }
            match p c with
            | Some (c', a) ->
                let endPos = Ctx.head c'
                if endPos > pos then
                    results.Add((pos, endPos, a))
                    pos <- endPos
                else
                    pos <- pos + 1
            | None -> pos <- pos + 1
        results |> Seq.toList

// ═══════════════════════════════════════════════════════════
//  Pattern CE builder
// ═══════════════════════════════════════════════════════════

type PatternBuilder() =
    member _.Return(x: 'a) : Pattern<'a> = fun ctx -> Some (ctx, x)
    member _.ReturnFrom(m: Pattern<'a>) : Pattern<'a> = m
    member _.Bind(m: Pattern<'a>, f: 'a -> Pattern<'b>) : Pattern<'b> =
        Pattern.bind f m
    member _.Zero() : Pattern<unit> = fun ctx -> Some (ctx, ())
    member _.Combine(a: Pattern<unit>, b: Pattern<'b>) : Pattern<'b> = fun ctx ->
        match a ctx with Some (ctx', _) -> b ctx' | None -> None
    member _.Delay(f: unit -> Pattern<'a>) : Pattern<'a> =
        fun ctx -> f () ctx

let pattern = PatternBuilder()

// ═══════════════════════════════════════════════════════════
//  Transform CE — deterministic, always succeeds
// ═══════════════════════════════════════════════════════════

type Transform<'a> = Ctx -> Ctx * 'a

type TransformBuilder() =
    member _.Return(x: 'a) : Transform<'a> = fun ctx -> (ctx, x)
    member _.ReturnFrom(m: Transform<'a>) : Transform<'a> = m
    member _.Bind(m: Transform<'a>, f: 'a -> Transform<'b>) : Transform<'b> =
        fun ctx -> let (ctx', a) = m ctx in f a ctx'
    member _.Zero() : Transform<unit> = fun ctx -> (ctx, ())
    member _.Combine(a: Transform<unit>, b: Transform<'b>) : Transform<'b> =
        fun ctx -> let (ctx', _) = a ctx in b ctx'
    member _.Delay(f: unit -> Transform<'a>) : Transform<'a> =
        fun ctx -> f () ctx
    member _.For(seq: seq<'a>, body: 'a -> Transform<unit>) : Transform<unit> =
        fun ctx ->
            let mutable c = ctx
            for item in seq do
                let (c', _) = body item c
                c <- c'
            (c, ())
    member _.While(guard: unit -> bool, body: Transform<unit>) : Transform<unit> =
        fun ctx ->
            let mutable c = ctx
            while guard () do
                let (c', _) = body c
                c <- c'
            (c, ())
    member _.TryWith(body: Transform<'a>, handler: exn -> Transform<'a>) : Transform<'a> =
        fun ctx -> try body ctx with e -> handler e ctx
    member _.TryFinally(body: Transform<'a>, compensation: unit -> unit) : Transform<'a> =
        fun ctx -> try body ctx finally compensation ()

let transform = TransformBuilder()

// ── CE helpers: ops ─────────────────────────────────────

let exec (op: Op) : Transform<unit> = fun ctx -> (apply ctx op, ())
let goto pos          = exec (Goto pos)
let sel span          = exec (Select span)
let ins text          = exec (Ins text)
let del               = exec Del
let rep text          = exec (Rep text)
let upper             = exec Upper
let lower             = exec Lower
let surround a b      = exec (Surround(a, b))
let mark name         = exec (SetMark name)
let jump name         = exec (JumpMark name)
let yank reg          = exec (Yank reg)
let put reg           = exec (Put reg)
let clip a b          = exec (SetClip(a, b))
let unclip            = exec ClearClip

// ── CE helpers: queries ─────────────────────────────────

let cursor : Transform<int> = fun ctx -> (ctx, Ctx.head ctx)
let selected : Transform<string option> = fun ctx -> (ctx, Ctx.selectedText ctx)
let getDoc : Transform<Rope> = fun ctx -> (ctx, ctx.Doc)
let getText : Transform<string> = fun ctx -> (ctx, Ctx.text ctx)
let getReg name : Transform<string option> = fun ctx ->
    (ctx, Map.tryFind name ctx.Regs |> Option.map List.head)
let cursorCount : Transform<int> = fun ctx -> (ctx, ctx.Cursors.Length)

// ── CE helpers: position constructors ───────────────────

let at n        = Offset n
let lc l c      = LineCol(l, c)
let here        = Here
let find s      = FindFwd s
let rfind s     = FindBack s
let markOf s    = MarkRef s

// ── CE helpers: span constructors ───────────────────────

let between a b = Between(a, b)
let line        = SLine
let word        = SWord
let all         = SAll
let sfind s     = SFind s

// ═══════════════════════════════════════════════════════════
//  Emacs-isms — scoped state preservation
// ═══════════════════════════════════════════════════════════

/// Save cursor positions, execute body, restore cursors.
/// Document changes are kept. (Emacs save-excursion)
let saveExcursion (body: Transform<'a>) : Transform<'a> = fun ctx ->
    let (ctx', result) = body ctx
    ({ ctx' with Cursors = ctx.Cursors }, result)

/// Save narrowing, execute body, restore narrowing. (Emacs save-restriction)
let saveRestriction (body: Transform<'a>) : Transform<'a> = fun ctx ->
    let (ctx', result) = body ctx
    ({ ctx' with Clip = ctx.Clip }, result)

/// Try a transform; if it throws, return None and restore state.
let attempt (body: Transform<'a>) : Transform<'a option> = fun ctx ->
    try
        let (ctx', a) = body ctx
        (ctx', Some a)
    with _ ->
        (ctx, None)

/// Try pattern at current position. If it matches, apply the
/// resulting transform. Otherwise, context unchanged.
let whenMatches (p: Pattern<'a>) (f: 'a -> Transform<unit>) : Transform<bool> = fun ctx ->
    let startPos = Ctx.head ctx
    match p ctx with
    | Some (ctx', a) ->
        let endPos = Ctx.head ctx'
        // Set cursor to select the matched range so transforms can act on it
        let ctx' = { ctx' with Cursors = [Cursor.range startPos endPos] }
        let (ctx'', _) = f a ctx'
        (ctx'', true)
    | None ->
        (ctx, false)

/// Try first transform; if it fails (exception), try the second. (SNOBOL/Icon alternation)
let alt (a: Transform<'a>) (b: Transform<'a>) : Transform<'a> = fun ctx ->
    try a ctx
    with _ -> b ctx

// ═══════════════════════════════════════════════════════════
//  Kakoune — selection algebra
// ═══════════════════════════════════════════════════════════

/// Create a cursor at every match of pattern
let selectAll pat = exec (SelectAll pat)

/// Split each selection by pattern matches
let splitSels pat = exec (SplitSels pat)

/// Keep only cursors whose selection contains pattern
let keepSels pat = exec (KeepSels pat)

/// Remove cursors whose selection contains pattern
let rejectSels pat = exec (RejectSels pat)

/// Merge overlapping cursors
let mergeSels = exec MergeCursors

/// Collapse to primary cursor only
let collapse = exec Collapse

/// Create cursors from pattern matches (Pattern-based, more powerful than string)
let selectByPattern (p: Pattern<'a>) : Transform<int> = fun ctx ->
    let matches = Pattern.scanAll p ctx
    if matches.IsEmpty then (ctx, 0)
    else
        let cursors = matches |> List.map (fun (s, e, _) -> Cursor.range s e)
        ({ ctx with Cursors = cursors }, cursors.Length)

/// Keep cursors that satisfy predicate on their selected text
let filterSels (pred: string -> bool) : Transform<int> = fun ctx ->
    let kept = ctx.Cursors |> List.filter (fun c -> pred (Cursor.text ctx.Doc c))
    let result = if kept.IsEmpty then ctx.Cursors else kept
    ({ ctx with Cursors = result }, result.Length)

/// Apply a transform to each cursor independently, then reassemble.
/// The transform sees a single-cursor context each time.
let forEachCursor (body: Transform<'a>) : Transform<'a list> = fun ctx ->
    let results = ResizeArray<'a>()
    let indexed = ctx.Cursors |> List.mapi (fun i c -> (i, c))
    let sorted = indexed |> List.sortByDescending (fun (_, c) -> Cursor.lo c)
    let newCursors = Array.zeroCreate ctx.Cursors.Length
    let mutable doc = ctx.Doc
    for (origIdx, cursor) in sorted do
        let singleCtx = { ctx with Doc = doc; Cursors = [cursor]; ReaderCache = ref None }
        let (singleCtx', result) = body singleCtx
        doc <- singleCtx'.Doc
        newCursors.[origIdx] <- Ctx.primary singleCtx'
        results.Insert(0, result)  // maintain original order
    ({ ctx with Doc = doc; Cursors = Array.toList newCursors; ReaderCache = ref None }, results |> Seq.toList)

// ═══════════════════════════════════════════════════════════
//  Running transforms
// ═══════════════════════════════════════════════════════════

let runTransform (t: Transform<'a>) (ctx: Ctx) : Ctx * 'a = t ctx

let applyTransform (t: Transform<'a>) (s: string) : string * 'a =
    let ctx = Ctx.ofString s
    let (ctx', a) = t ctx
    (Ctx.text ctx', a)

// ═══════════════════════════════════════════════════════════
//  Text Parser
// ═══════════════════════════════════════════════════════════

module Parse =
    type Token =
        | TWord of string | TString of string | TInt of int
        | TLBrace | TRBrace | TDotDot | TColon | TAt | TDollar | TEof

    let tokenize (input: string) : Token list =
        let mutable i = 0
        let tokens = ResizeArray<Token>()
        let len = input.Length
        while i < len do
            let c = input.[i]
            if c = '#' then while i < len && input.[i] <> '\n' do i <- i + 1
            elif c = ' ' || c = '\t' || c = '\r' || c = '\n' || c = ';' then i <- i + 1
            elif c = '{' then tokens.Add(TLBrace); i <- i + 1
            elif c = '}' then tokens.Add(TRBrace); i <- i + 1
            elif c = '@' then tokens.Add(TAt); i <- i + 1
            elif c = '$' then tokens.Add(TDollar); i <- i + 1
            elif c = ':' then tokens.Add(TColon); i <- i + 1
            elif c = '.' && i + 1 < len && input.[i+1] = '.' then tokens.Add(TDotDot); i <- i + 2
            elif c = '"' then
                let sb = System.Text.StringBuilder()
                i <- i + 1
                while i < len && input.[i] <> '"' do
                    if input.[i] = '\\' && i + 1 < len then
                        match input.[i+1] with
                        | 'n' -> sb.Append('\n') |> ignore; i <- i + 2
                        | 't' -> sb.Append('\t') |> ignore; i <- i + 2
                        | '\\' -> sb.Append('\\') |> ignore; i <- i + 2
                        | '"' -> sb.Append('"') |> ignore; i <- i + 2
                        | _ -> sb.Append(input.[i]) |> ignore; i <- i + 1
                    else sb.Append(input.[i]) |> ignore; i <- i + 1
                if i < len then i <- i + 1
                tokens.Add(TString(sb.ToString()))
            elif System.Char.IsDigit(c) || (c = '-' && i + 1 < len && System.Char.IsDigit(input.[i+1])) then
                let start = i
                if c = '-' then i <- i + 1
                while i < len && System.Char.IsDigit(input.[i]) do i <- i + 1
                tokens.Add(TInt(int (input.Substring(start, i - start))))
            elif System.Char.IsLetter(c) || c = '_' then
                let start = i
                while i < len && (System.Char.IsLetterOrDigit(input.[i]) || input.[i] = '_') do i <- i + 1
                tokens.Add(TWord(input.Substring(start, i - start)))
            else i <- i + 1
        tokens.Add(TEof)
        tokens |> Seq.toList

    let parsePos (tokens: Token list) : Pos * Token list =
        match tokens with
        | TAt :: TInt n :: rest -> (Offset n, rest)
        | TDollar :: TWord name :: rest -> (MarkRef name, rest)
        | TInt line :: TColon :: TInt col :: rest -> (LineCol(line, col), rest)
        | TWord "sol" :: rest -> (Sol, rest)
        | TWord "eol" :: rest -> (Eol, rest)
        | TWord "sod" :: rest -> (Sod, rest)
        | TWord "eod" :: rest -> (Eod, rest)
        | TWord "wfwd" :: rest -> (WordFwd, rest)
        | TWord "wbck" :: rest -> (WordBack, rest)
        | TWord "here" :: rest -> (Here, rest)
        | _ -> failwith $"Expected position, got: {List.truncate 3 tokens}"

    let parseSpan (tokens: Token list) : Span * Token list =
        match tokens with
        | TWord "word" :: rest -> (SWord, rest)
        | TWord "line" :: rest -> (SLine, rest)
        | TWord "all" :: rest -> (SAll, rest)
        | TWord "find" :: TString pat :: rest -> (SFind pat, rest)
        | _ ->
            let (a, rest) = parsePos tokens
            match rest with
            | TDotDot :: rest2 ->
                let (b, rest3) = parsePos rest2
                (Between(a, b), rest3)
            | _ -> failwith $"Expected '..' in span range, got: {List.truncate 3 rest}"

    let rec parseBlock (tokens: Token list) : Op list * Token list =
        match tokens with
        | TRBrace :: rest -> ([], rest)
        | TEof :: _ -> failwith "Unexpected end of input in block"
        | _ ->
            let (op, rest) = parseOne tokens
            let (ops, rest2) = parseBlock rest
            (op :: ops, rest2)

    and parseOne (tokens: Token list) : Op * Token list =
        match tokens with
        | TWord "goto" :: rest -> let (p, r) = parsePos rest in (Goto p, r)
        | TWord "find" :: TString pat :: rest -> (Goto(FindFwd pat), rest)
        | TWord "rfind" :: TString pat :: rest -> (Goto(FindBack pat), rest)
        | TWord "sel" :: rest -> let (s, r) = parseSpan rest in (Select s, r)
        | TWord "ins" :: TString t :: rest -> (Ins t, rest)
        | TWord "del" :: rest -> (Del, rest)
        | TWord "rep" :: TString t :: rest -> (Rep t, rest)
        | TWord "upper" :: rest -> (Upper, rest)
        | TWord "lower" :: rest -> (Lower, rest)
        | TWord "surround" :: TString a :: TString b :: rest -> (Surround(a, b), rest)
        | TWord "mark" :: TWord name :: rest -> (SetMark name, rest)
        | TWord "jump" :: TWord name :: rest -> (JumpMark name, rest)
        | TWord "yank" :: TWord name :: rest -> (Yank name, rest)
        | TWord "put" :: TWord name :: rest -> (Put name, rest)
        | TWord "clip" :: rest ->
            let (a, r) = parsePos rest
            match r with
            | TDotDot :: r2 -> let (b, r3) = parsePos r2 in (SetClip(a, b), r3)
            | _ -> failwith "Expected '..' in clip range"
        | TWord "unclip" :: rest -> (ClearClip, rest)
        | TWord "times" :: TInt n :: TLBrace :: rest ->
            let (ops, r) = parseBlock rest in (Times(n, ops), r)
        | TWord "each" :: TString pat :: TLBrace :: rest ->
            let (ops, r) = parseBlock rest in (Each(pat, ops), r)
        // ── Kakoune extensions ──
        | TWord "selall" :: TString pat :: rest -> (SelectAll pat, rest)
        | TWord "split" :: TString pat :: rest -> (SplitSels pat, rest)
        | TWord "keep" :: TString pat :: rest -> (KeepSels pat, rest)
        | TWord "reject" :: TString pat :: rest -> (RejectSels pat, rest)
        | TWord "merge" :: rest -> (MergeCursors, rest)
        | TWord "collapse" :: rest -> (Collapse, rest)
        | _ -> failwith $"Unknown command: {List.truncate 3 tokens}"

    let rec parseAll (tokens: Token list) : Op list =
        match tokens with
        | TEof :: _ -> []
        | _ -> let (op, rest) = parseOne tokens in op :: parseAll rest

let parse (input: string) : Op list =
    Parse.tokenize input |> Parse.parseAll

let parseAndRun (script: string) (text: string) : string =
    let ops = parse script
    let ctx = Ctx.ofString text |> run ops
    Ctx.text ctx

// ═══════════════════════════════════════════════════════════
//  Pretty-printer
// ═══════════════════════════════════════════════════════════

let private escapeString (s: string) =
    "\"" + s.Replace("\\", "\\\\").Replace("\"", "\\\"").Replace("\n", "\\n").Replace("\t", "\\t") + "\""

let rec private ppPos = function
    | Offset n -> $"@{n}" | LineCol(l, c) -> $"{l}:{c}" | Here -> "here"
    | FindFwd s -> $"find {escapeString s}" | FindBack s -> $"rfind {escapeString s}"
    | Sol -> "sol" | Eol -> "eol" | Sod -> "sod" | Eod -> "eod"
    | MarkRef name -> $"${name}" | WordFwd -> "wfwd" | WordBack -> "wbck"

let rec private ppSpan = function
    | Between(a, b) -> $"{ppPos a}..{ppPos b}"
    | SLine -> "line" | SWord -> "word" | SAll -> "all"
    | SFind pat -> $"find {escapeString pat}"

let rec ppOp = function
    | Goto(FindFwd s) -> $"find {escapeString s}"
    | Goto(FindBack s) -> $"rfind {escapeString s}"
    | Goto pos -> $"goto {ppPos pos}"
    | Select span -> $"sel {ppSpan span}"
    | Ins t -> $"ins {escapeString t}" | Del -> "del" | Rep t -> $"rep {escapeString t}"
    | Upper -> "upper" | Lower -> "lower"
    | Surround(a, b) -> $"surround {escapeString a} {escapeString b}"
    | SetMark name -> $"mark {name}" | JumpMark name -> $"jump {name}"
    | Yank r -> $"yank {r}" | Put r -> $"put {r}"
    | SetClip(a, b) -> $"clip {ppPos a}..{ppPos b}" | ClearClip -> "unclip"
    | Block ops -> ops |> List.map ppOp |> String.concat "; "
    | Times(n, ops) -> $"""times {n} {{ {ops |> List.map ppOp |> String.concat "; "} }}"""
    | Each(pat, ops) -> $"""each {escapeString pat} {{ {ops |> List.map ppOp |> String.concat "; "} }}"""
    | SelectAll pat -> $"selall {escapeString pat}"
    | SplitSels pat -> $"split {escapeString pat}"
    | KeepSels pat -> $"keep {escapeString pat}"
    | RejectSels pat -> $"reject {escapeString pat}"
    | MergeCursors -> "merge" | Collapse -> "collapse"

let ppOps ops = ops |> List.map ppOp |> String.concat "; "

// ═══════════════════════════════════════════════════════════
//  Tests
// ═══════════════════════════════════════════════════════════

module Tests =
    let private checkEq label expected actual =
        if expected <> actual then
            failwith $"TextTransform: {label}: expected '{expected}', got '{actual}'"

    let runTests () =

        // ─── Core ops (backward compat) ─────────────────

        let r = parseAndRun """goto @0; ins "hello " """ "world"
        checkEq "insert at start" "hello world" r

        let r = parseAndRun """find "world"; sel word; rep "earth" """ "hello world"
        checkEq "find+replace" "hello earth" r

        let r = parseAndRun """each "foo" { rep "bar" }""" "foo and foo and foo"
        checkEq "each replace" "bar and bar and bar" r

        let r = parseAndRun """goto 1:0; sel line; upper""" "line one\nline two\nline three"
        checkEq "line upper" "line one\nLINE TWO\nline three" r

        let r = parseAndRun """goto @6; sel word; surround "(" ")" """ "hello world end"
        checkEq "surround" "hello (world) end" r

        let r = parseAndRun """goto @5; mark m; goto @0; ins "XX"; jump m; ins "Y" """ "abcdefgh"
        checkEq "mark/jump" "XXabcdeYfgh" r

        let r = parseAndRun """goto @0; times 3 { ins "ab" }""" "X"
        checkEq "times" "abababX" r

        let r = parseAndRun """clip @6..@11; sel all; upper; unclip""" "hello world"
        checkEq "clip" "hello WORLD" r

        // CE backward compat
        let ceResult =
            transform {
                do! goto (lc 0 0)
                do! sel word
                do! upper
            } |> fun t -> fst (applyTransform t "hello world")
        checkEq "CE basic" "HELLO world" ceResult

        // Roundtrip
        let ops = [Goto(LineCol(1, 0)); Select SLine; Upper]
        let text = ppOps ops
        let ops2 = parse text
        let input = "aaa\nbbb\nccc"
        let r1 = Ctx.ofString input |> run ops |> Ctx.text
        let r2 = Ctx.ofString input |> run ops2 |> Ctx.text
        checkEq "roundtrip" r1 r2

        // ─── Kakoune: multi-cursor ──────────────────────

        // SelectAll creates cursors at every match
        let ctx = Ctx.ofString "foo bar foo baz foo"
        let ctx = apply ctx (SelectAll "foo")
        checkEq "selectall count" 3 ctx.Cursors.Length
        // Replace at all cursors
        let ctx = apply ctx (Rep "FOO")
        checkEq "selectall+rep" "FOO bar FOO baz FOO" (Ctx.text ctx)

        // KeepSels / RejectSels
        let ctx = Ctx.ofString "apple banana avocado blueberry"
        let ctx = apply ctx (SelectAll "a")       // won't be useful, let's select words
        // Better: select all words by splitting
        let r = parseAndRun """sel all; split " "; keep "a"; upper""" "apple banana avocado blueberry"
        // Words containing 'a': apple, banana, avocado — uppercased
        checkEq "keep+upper" "APPLE BANANA AVOCADO blueberry" r

        // RejectSels via text DSL
        let r = parseAndRun """sel all; split " "; reject "a"; upper""" "apple banana avocado blueberry"
        checkEq "reject+upper" "apple banana avocado BLUEBERRY" r

        // Multi-cursor via CE
        let t1 = transform {
            let! n = selectByPattern (Pattern.word)
            do! upper
            return n
        }
        let (r, count) = applyTransform t1 "hello world test"
        checkEq "CE selectByPattern" "HELLO WORLD TEST" r
        checkEq "CE selectByPattern count" 3 count

        // forEachCursor
        let innerT = transform {
            let! t = selected
            do! rep "bar"
            return t |> Option.defaultValue ""
        }
        let t2 = transform {
            do! selectAll "foo"
            return! forEachCursor innerT
        }
        let (r, results) = applyTransform t2 "foo and foo"
        checkEq "forEachCursor" "bar and bar" r
        checkEq "forEachCursor results" ["foo"; "foo"] results

        // Collapse
        let t3 = transform {
            do! selectAll "x"
            let! n = cursorCount
            do! collapse
            let! n2 = cursorCount
            return (n, n2)
        }
        let (_, r) = applyTransform t3 "x and x and x"
        checkEq "collapse" (3, 1) r

        // ─── SNOBOL/Icon: pattern matching ──────────────

        // Basic pattern: match literal
        let pctx = Ctx.ofString "hello world"
        let pr = Pattern.lit "hello" pctx
        checkEq "pat lit" true pr.IsSome
        checkEq "pat lit pos" 5 (Ctx.head (fst pr.Value))

        // Pattern alternation
        let p1 = Pattern.alt (Pattern.lit "foo") (Pattern.lit "hello")
        let pr = p1 (Ctx.ofString "hello world")
        checkEq "pat alt" true pr.IsSome

        // Pattern sequence
        let p2 = Pattern.andBoth (Pattern.(.>>) Pattern.word (Pattern.lit " ")) Pattern.word
        let pr = p2 (Ctx.ofString "hello world")
        checkEq "pat seq" true pr.IsSome
        checkEq "pat seq val" ("hello", "world") (snd pr.Value)

        // Pattern scan (find forward)
        let p3 = Pattern.scan (Pattern.lit "world")
        let pr = p3 (Ctx.ofString "hello world")
        checkEq "pat scan" true pr.IsSome
        checkEq "pat scan pos" 11 (Ctx.head (fst pr.Value))

        // scanAll
        let pmatches = Pattern.scanAll Pattern.word (Ctx.ofString "hello world test")
        checkEq "scanAll count" 3 pmatches.Length
        let (ms, me, mt) = pmatches.[0]
        checkEq "scanAll first start" 0 ms
        checkEq "scanAll first end" 5 me
        checkEq "scanAll first text" "hello" mt

        // Pattern many
        let p4 = Pattern.many (Pattern.any "abc")
        let pr = p4 (Ctx.ofString "aabcxyz")
        checkEq "pat many" true pr.IsSome
        checkEq "pat many val" ['a'; 'a'; 'b'; 'c'] (snd pr.Value)

        // Pattern failure
        let p5 = Pattern.lit "xyz"
        let pr = p5 (Ctx.ofString "hello")
        checkEq "pat fail" true pr.IsNone

        // SNOBOL BREAK: match up to delimiter
        let p6 = Pattern.(.>>) (Pattern.break' ",") (Pattern.lit ",")
        let pr = p6 (Ctx.ofString "field1,field2,field3")
        checkEq "pat break" true pr.IsSome
        checkEq "pat break val" "field1" (snd pr.Value)

        // lookAhead (Emacs looking-at)
        let p7 = Pattern.lookAhead (Pattern.lit "hello")
        let pr = p7 (Ctx.ofString "hello world")
        checkEq "lookAhead" true pr.IsSome
        checkEq "lookAhead pos" 0 (Ctx.head (fst pr.Value))

        // Pattern CE
        let p8 = pattern {
            let! first = Pattern.word
            let! _ = Pattern.lit " "
            let! second = Pattern.word
            return (first, second)
        }
        let pr = p8 (Ctx.ofString "hello world")
        checkEq "pattern CE" true pr.IsSome
        checkEq "pattern CE val" ("hello", "world") (snd pr.Value)

        // selectByPattern — bridge patterns → multi-cursor
        // Pattern.word selects each word; selectByPattern creates multi-cursor
        let tPat = transform {
            let! _ = selectByPattern Pattern.word
            do! upper
        }
        let (r, _) = applyTransform tPat "foo bar baz"
        checkEq "pat->cursor" "FOO BAR BAZ" r

        // ─── Emacs: save-excursion ──────────────────────

        // save-excursion preserves cursor but keeps doc changes
        let innerSE = transform {
            do! goto (at 0)
            do! ins "XX"
        }
        let tSE = transform {
            do! goto (at 5)
            do! mark "here"
            do! saveExcursion innerSE
            let! pos = cursor
            do! ins "Y"
            return pos
        }
        let (r, _) = applyTransform tSE "abcdefgh"
        checkEq "save-excursion" "XXabcYdefgh" r

        // save-restriction
        let innerSR = transform {
            do! clip (at 6) (at 11)
            do! sel all
            do! upper
        }
        let tSR = transform {
            do! saveRestriction innerSR
            do! goto Eod
            do! ins "!"
        }
        let (r, _) = applyTransform tSR "hello world"
        checkEq "save-restriction" "hello WORLD!" r

        // whenMatches — conditional based on pattern
        let repHI = fun (_s: string) -> transform { do! rep "HI" }
        let tWM = transform {
            return! whenMatches (Pattern.lit "hello") repHI
        }
        let (r, _) = applyTransform tWM "hello world"
        checkEq "whenMatches hit" "HI world" r

        let noopMatch = fun (_: string) -> transform { () }
        let tWM2 = transform { return! whenMatches (Pattern.lit "hello") noopMatch }
        checkEq "whenMatches bool" true (snd (applyTransform tWM2 "hello"))
        let tWM3 = transform { return! whenMatches (Pattern.lit "xyz") noopMatch }
        checkEq "whenMatches miss" false (snd (applyTransform tWM3 "hello"))

        // ─── Composition: all three paradigms ───────────

        // SNOBOL pattern → kakoune multi-cursor → emacs save-excursion
        // Use 'each' with pattern-style matching: find ": ", select word, uppercase
        let tCompose = transform {
            do! exec (Each(": ", [Select SWord; Upper]))
        }
        let (r, _) = applyTransform tCompose "name: alice\nage: twenty\ncity: london"
        checkEq "snobol+kakoune" "name: ALICE\nage: TWENTY\ncity: LONDON" r

        // ─── Advanced: real-world transforms ────────────

        // Wrap lines as HTML list items (split + multi-cursor surround)
        let wrapLi = transform {
            do! sel all
            do! splitSels "\n"
            do! surround "<li>" "</li>"
        }
        let (r, _) = applyTransform wrapLi "apple\nbanana\ncherry"
        checkEq "wrap li" "<li>apple</li>\n<li>banana</li>\n<li>cherry</li>" r

        // Bracket + uppercase only vowel-starting words
        // (selectByPattern → filterSels → surround + upper)
        let bracketVowels = transform {
            let! _ = selectByPattern Pattern.word
            let! _ = filterSels (fun w ->
                w.Length > 0 && "aeiouAEIOU".IndexOf(w.[0]) >= 0)
            do! surround "[" "]"
            do! upper
        }
        let (r, _) = applyTransform bracketVowels "the apple is on an elm tree"
        checkEq "bracket vowels" "the [APPLE] [IS] [ON] [AN] [ELM] tree" r

        // Capitalize sentence starts (pattern + selectByPattern + forEachCursor)
        let capitalizeSentences = transform {
            // First char
            do! sel (Between(Offset 0, Offset 1))
            do! upper
            // After ". "
            let afterDot = pattern {
                let! _ = Pattern.lit ". "
                let! _ = Pattern.sat System.Char.IsLower
                return ()
            }
            let! _ = selectByPattern afterDot
            // Each cursor selects ". x" (3 chars), uppercase only the letter
            let! _ = forEachCursor (transform {
                let! t = selected
                match t with
                | Some s when s.Length = 3 ->
                    do! rep (s.Substring(0, 2) + (string (System.Char.ToUpperInvariant(s.[2]))))
                | _ -> ()
                return ()
            })
            return ()
        }
        let (r, _) = applyTransform capitalizeSentences "hello world. this is a test. another one."
        checkEq "capitalize sentences" "Hello world. This is a test. Another one." r

        // Comma-separated → numbered list (split + forEachCursor + F# post-processing)
        let toNumbered = transform {
            do! sel all
            do! splitSels ", "
            let! items = forEachCursor (transform {
                let! t = selected
                return t |> Option.defaultValue ""
            })
            let numbered = items |> List.mapi (fun i t -> $"{i+1}. {t}") |> String.concat "\n"
            do! sel all
            do! rep numbered
        }
        let (r, _) = applyTransform toNumbered "apple, banana, cherry, date"
        checkEq "numbered list" "1. apple\n2. banana\n3. cherry\n4. date" r

        // Yank + put: duplicate word elsewhere
        let yankPutT = transform {
            do! sel word
            do! yank "a"
            do! goto Eol
            do! ins " "
            do! put "a"
        }
        let (r, _) = applyTransform yankPutT "hello world"
        checkEq "yank put" "hello world hello" r

        // Swap assignment sides with pattern parsing
        let swapAssign = transform {
            let! text = getText
            let kvPat = pattern {
                let! key = Pattern.word
                let! _ = Pattern.lit " = "
                let! value = Pattern.restOfLine
                return (key, value)
            }
            let result =
                text.Split('\n')
                |> Array.map (fun line ->
                    match kvPat (Ctx.ofString line) with
                    | Some (_, (k, v)) -> $"{v} = {k}"
                    | None -> line)
                |> String.concat "\n"
            do! sel all
            do! rep result
        }
        let (r, _) = applyTransform swapAssign "x = 1\nlongName = hello\ny = world"
        checkEq "swap assign" "1 = x\nhello = longName\nworld = y" r

        // Extract + deduplicate URLs via pattern CE
        let extractUrls = transform {
            let! text = getText
            let urlChars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~:/?#[]@!$&'()*+,;=%"
            let urlPat = pattern {
                let! _ = Pattern.lit "http"
                let! s = Pattern.opt (Pattern.lit "s")
                let! _ = Pattern.lit "://"
                let! rest = Pattern.span urlChars
                let scheme = if s.IsSome then "https" else "http"
                return $"{scheme}://{rest}"
            }
            let matches = Pattern.scanAll urlPat (Ctx.ofString text)
            let urls = matches |> List.map (fun (_, _, url) -> url) |> List.distinct
            let formatted = urls |> List.mapi (fun i url -> $"[{i+1}] {url}") |> String.concat "\n"
            do! sel all
            do! rep formatted
        }
        let (r, _) = applyTransform extractUrls
                        "Visit http://example.com and https://api.foo.com/v2/users then http://example.com again"
        checkEq "extract urls" "[1] http://example.com\n[2] https://api.foo.com/v2/users" r

        // CSV → Markdown table (pattern-driven CSV parsing + F# formatting)
        let keepLeft a b : Pattern<_> = fun ctx ->
            match a ctx with
            | Some (ctx', ra) -> match b ctx' with Some (ctx'', _) -> Some(ctx'', ra) | None -> None
            | None -> None
        let csvField = Pattern.alt (keepLeft (Pattern.break' ",") (Pattern.lit ",")) Pattern.restOfLine
        let csvToTable = transform {
            let! text = getText
            let lines = text.Split('\n') |> Array.filter (fun l -> l.Length > 0)
            let rows = lines |> Array.map (fun line ->
                let mutable fields = []
                let mutable ctx = Ctx.ofString line
                let mutable cont = true
                while cont do
                    match csvField ctx with
                    | Some (ctx', field) ->
                        fields <- field :: fields
                        if Ctx.head ctx' >= (Ctx.text ctx').Length then cont <- false
                        else ctx <- ctx'
                    | None -> cont <- false
                List.rev fields)
            let cols = rows |> Array.map List.length |> Array.max
            let widths = Array.init cols (fun c ->
                rows |> Array.map (fun r -> if c < r.Length then r.[c].Length else 0) |> Array.max)
            let fmtRow (row: string list) =
                let cells = List.init cols (fun c ->
                    let v = if c < row.Length then row.[c] else ""
                    sprintf " %-*s " widths.[c] v)
                "|" + (String.concat "|" cells) + "|"
            let sep = "|" + (widths |> Array.map (fun w -> String.replicate (w + 2) "-") |> String.concat "|") + "|"
            let header = fmtRow rows.[0]
            let dataRows = rows.[1..] |> Array.map fmtRow
            let result = [| yield header; yield sep; yield! dataRows |] |> String.concat "\n"
            do! sel all
            do! rep result
        }
        let (r, _) = applyTransform csvToTable "name,age,city\nalice,30,new york\nbob,25,london"
        checkEq "csv to table"
            "| name  | age | city     |\n|-------|-----|----------|\n| alice | 30  | new york |\n| bob   | 25  | london   |"
            r

        // Align assignments on = (pattern + computed padding)
        let assignPat = pattern {
            let! lhs = Pattern.break' "="
            let! _ = Pattern.lit "="
            let! rhs = Pattern.restOfLine
            return (lhs.TrimEnd(), rhs.TrimStart())
        }
        let alignEquals = transform {
            let! text = getText
            let lines = text.Split('\n')
            let parsed = lines |> Array.map (fun line ->
                match assignPat (Ctx.ofString line) with
                | Some (_, (l, r)) -> Some(l, r)
                | None -> None)
            let maxLhs = parsed |> Array.choose id |> Array.map (fun (l, _) -> l.Length) |> Array.max
            let result = Array.map2 (fun line p ->
                match p with
                | Some(l, r) -> sprintf "%-*s = %s" maxLhs l r
                | None -> line) lines parsed |> String.concat "\n"
            do! sel all
            do! rep result
        }
        let (r, _) = applyTransform alignEquals "x = 1\nlongName = 2\ny = 3"
        checkEq "align equals" "x        = 1\nlongName = 2\ny        = 3" r

// ═══════════════════════════════════════════════════════════
//  Demos
// ═══════════════════════════════════════════════════════════

module Demos =
    let private show title progDesc input output =
        printfn "╔═══ %s ═══" title
        printfn "║"
        printfn "║  Program:"
        for line in (progDesc: string).Split('\n') do
            printfn "║    %s" (line.TrimStart())
        printfn "║"
        printfn "║  Before:"
        for line in (input: string).Split('\n') do
            printfn "║    │ %s" line
        printfn "║"
        printfn "║  After:"
        for line in (output: string).Split('\n') do
            printfn "║    │ %s" line
        printfn "╚═══"
        printfn ""

    let private demoScript title script input =
        let output = parseAndRun script input
        show title script input output

    let private demoCE title desc (t: Transform<_>) input =
        let (output, _) = applyTransform t input
        show title desc input output

    let run () =
        printfn ""

        // ── 1. SQL keyword formatting ──────────────────────
        let sqlKeywords =
            Set.ofList ["select"; "from"; "where"; "order"; "by"; "and";
                        "or"; "join"; "on"; "inner"; "left"; "as"; "in";
                        "not"; "null"; "is"; "like"; "insert"; "into";
                        "values"; "update"; "set"; "delete"; "group";
                        "having"; "limit"; "distinct"; "asc"; "desc"]
        let sqlFormat = transform {
            let! _ = selectByPattern Pattern.word
            let! _ = filterSels (fun w -> Set.contains (w.ToLowerInvariant()) sqlKeywords)
            do! upper
        }
        demoCE
            "SQL keyword formatting"
            """selectByPattern word
filterSels (is SQL keyword)
upper"""
            sqlFormat
            "select u.name, u.age from users u inner join orders o on u.id = o.user_id where u.age > 21 and o.total > 100 order by u.name asc"

        // ── 2. snake_case → camelCase ──────────────────────
        let snakeToCamel = transform {
            let uletter = pattern {
                let! _ = Pattern.lit "_"
                let! c = Pattern.sat System.Char.IsLetter
                return c
            }
            let! _ = selectByPattern uletter
            let! _ = forEachCursor (transform {
                let! t = selected
                match t with
                | Some s when s.Length >= 2 ->
                    do! rep (string (System.Char.ToUpperInvariant(s.[1])))
                | _ -> ()
                return ()
            })
            return ()
        }
        demoCE
            "snake_case to camelCase"
            """let uletter = pattern { lit "_"; sat isLetter }
selectByPattern uletter
forEachCursor { rep (uppercase second char) }"""
            snakeToCamel
            "let my_var_name = some_function(other_arg, last_one)"

        // ── 3. Markdown bold every occurrence ──────────────
        demoScript
            "Markdown bold all matches"
            """selall "fox"; surround "**" "**" """
            "The quick brown fox jumps over the lazy fox. The fox is clever."

        // ── 4. Selection algebra: filter lines ─────────────
        demoScript
            "Uppercase only error lines (selection algebra)"
            """sel all; split "\n"; keep "error"; upper"""
            "info: server started\nerror: connection failed\ninfo: request received\nerror: timeout exceeded\ninfo: shutting down"

        // ── 5. Quote config values ─────────────────────────
        demoScript
            "Quote bare config values"
            """each "=" { sel here..eol; surround "\"" "\"" }"""
            "host=localhost\nport=8080\ndb=myapp_production\nlog=verbose"

        // ── 6. Wrap function args (one per line) ───────────
        let expandArgs = transform {
            do! goto (find "(")
            do! mark "paren"
            do! exec (Each(", ", [Rep ",\n    "]))
            do! jump "paren"
            // Replace "(" with "(\n    "
            do! sel (sfind "(")
            do! rep "(\n    "
            // Add newline before closing paren
            do! goto (find ")")
            do! ins "\n"
        }
        demoCE
            "Expand function args to one per line"
            """goto find "("; mark paren
each ", " { rep ",\\n    " }
jump paren; sel find "("; rep "(\\n    "
goto find ")"; ins "\\n" """
            expandArgs
            "createUser(\"alice\", 30, \"new york\", true, \"admin\")"

        // ── 7. Extract + reformat with patterns ────────────
        let extractFields = transform {
            let! text = getText
            let lines = text.Split('\n')
            let parsed = ResizeArray<string * string>()
            for line in lines do
                let ctx = Ctx.ofString line
                let p = pattern {
                    let! key = Pattern.word
                    let! _ = Pattern.lit "="
                    let! value = Pattern.restOfLine
                    return (key, value)
                }
                match p ctx with
                | Some (_, (k, v)) -> parsed.Add((k, v))
                | None -> ()
            let maxKey = parsed |> Seq.map (fun (k, _) -> k.Length) |> Seq.max
            let result =
                parsed
                |> Seq.map (fun (k, v) -> sprintf "%-*s : %s" maxKey k v)
                |> String.concat "\n"
            do! sel all
            do! rep result
        }
        demoCE
            "Parse key=value, reformat as aligned table"
            """pattern { word; lit "="; restOfLine }
align keys, reformat as "key : value" """
            extractFields
            "name=alice\nage=30\ncity=new york\nrole=admin"

        // ── 8. Multi-cursor rename ─────────────────────────
        demoScript
            "Rename identifier (multi-cursor)"
            """selall "Widget"; rep "Component" """
            "class Widget:\n    def Widget_init(self):\n        self.Widget_name = \"Widget\""

        // ── 9. Wrap lines as HTML list items ─────────────
        let dWrapLi = transform {
            do! sel all
            do! splitSels "\n"
            do! surround "<li>" "</li>"
        }
        demoCE "Wrap lines as HTML list items"
            """sel all; splitSels "\\n"; surround "<li>" "</li>" """
            dWrapLi "apple\nbanana\ncherry"

        // ── 10. Bracket + uppercase vowel-starting words ──
        let dBracketVowels = transform {
            let! _ = selectByPattern Pattern.word
            let! _ = filterSels (fun w ->
                w.Length > 0 && "aeiouAEIOU".IndexOf(w.[0]) >= 0)
            do! surround "[" "]"
            do! upper
        }
        demoCE "Bracket + uppercase vowel-starting words"
            "selectByPattern word\nfilterSels (starts with vowel)\nsurround \"[\" \"]\"; upper"
            dBracketVowels "the apple is on an elm tree"

        // ── 11. Capitalize sentence starts ────────────────
        let dAfterDot = pattern {
            let! _ = Pattern.lit ". "
            let! _ = Pattern.sat System.Char.IsLower
            return ()
        }
        let dCapInner = transform {
            let! t = selected
            match t with
            | Some s when s.Length = 3 ->
                do! rep (s.Substring(0, 2) + (string (System.Char.ToUpperInvariant(s.[2]))))
            | _ -> ()
            return ()
        }
        let dCapSentences = transform {
            do! sel (Between(Offset 0, Offset 1))
            do! upper
            let! _ = selectByPattern dAfterDot
            let! _ = forEachCursor dCapInner
            return ()
        }
        demoCE "Capitalize sentence starts"
            "sel @0..@1; upper\npattern { lit \". \"; sat isLower } -> selectByPattern\nforEachCursor { rep (keep \". \" + uppercase letter) }"
            dCapSentences "hello world. this is a test. another one."

        // ── 12. Comma-separated → numbered list ──────────
        let dReadSel = transform {
            let! t = selected
            return t |> Option.defaultValue ""
        }
        let dNumbered = transform {
            do! sel all
            do! splitSels ", "
            let! items = forEachCursor dReadSel
            let numbered = items |> List.mapi (fun i t -> $"{i+1}. {t}") |> String.concat "\n"
            do! sel all
            do! rep numbered
        }
        demoCE "Comma-separated to numbered list"
            "sel all; splitSels \", \"\nforEachCursor { read selected text }\nnumber items with List.mapi, rejoin"
            dNumbered "apple, banana, cherry, date"

        // ── 13. Extract + deduplicate URLs ────────────────
        let dUrlChars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~:/?#[]@!$&'()*+,;=%"
        let dUrlPat = pattern {
            let! _ = Pattern.lit "http"
            let! s = Pattern.opt (Pattern.lit "s")
            let! _ = Pattern.lit "://"
            let! rest = Pattern.span dUrlChars
            let scheme = if s.IsSome then "https" else "http"
            return $"{scheme}://{rest}"
        }
        let dExtractUrls = transform {
            let! text = getText
            let matches = Pattern.scanAll dUrlPat (Ctx.ofString text)
            let urls = matches |> List.map (fun (_, _, url) -> url) |> List.distinct
            let formatted = urls |> List.mapi (fun i url -> $"[{i+1}] {url}") |> String.concat "\n"
            do! sel all
            do! rep formatted
        }
        demoCE "Extract + deduplicate URLs"
            "pattern { lit \"http\"; opt (lit \"s\"); lit \"://\"; span urlChars }\nscanAll -> deduplicate -> format"
            dExtractUrls "Visit http://example.com and https://api.foo.com/v2/users then http://example.com again"

        // ── 14. CSV → Markdown table ─────────────────────
        let dKeepLeft a b : Pattern<_> = fun ctx ->
            match a ctx with
            | Some (ctx', ra) -> match b ctx' with Some (ctx'', _) -> Some(ctx'', ra) | None -> None
            | None -> None
        let dCsvField = Pattern.alt (dKeepLeft (Pattern.break' ",") (Pattern.lit ",")) Pattern.restOfLine
        let dCsvToTable = transform {
            let! text = getText
            let lines = text.Split('\n') |> Array.filter (fun l -> l.Length > 0)
            let rows = lines |> Array.map (fun line ->
                let mutable fields = []
                let mutable ctx = Ctx.ofString line
                let mutable cont = true
                while cont do
                    match dCsvField ctx with
                    | Some (ctx', field) ->
                        fields <- field :: fields
                        if Ctx.head ctx' >= (Ctx.text ctx').Length then cont <- false
                        else ctx <- ctx'
                    | None -> cont <- false
                List.rev fields)
            let cols = rows |> Array.map List.length |> Array.max
            let widths = Array.init cols (fun c ->
                rows |> Array.map (fun r -> if c < r.Length then r.[c].Length else 0) |> Array.max)
            let fmtRow (row: string list) =
                let cells = List.init cols (fun c ->
                    let v = if c < row.Length then row.[c] else ""
                    sprintf " %-*s " widths.[c] v)
                "|" + (String.concat "|" cells) + "|"
            let sep = "|" + (widths |> Array.map (fun w -> String.replicate (w + 2) "-") |> String.concat "|") + "|"
            let header = fmtRow rows.[0]
            let dataRows = rows.[1..] |> Array.map fmtRow
            let result = [| yield header; yield sep; yield! dataRows |] |> String.concat "\n"
            do! sel all
            do! rep result
        }
        demoCE "CSV to Markdown table"
            "csvField = alt (break' \",\" .>> lit \",\") restOfLine\nparse each line -> compute column widths -> emit table"
            dCsvToTable "name,age,city\nalice,30,new york\nbob,25,london"

        // ── 15. Align assignments on = ───────────────────
        let dAssignPat = pattern {
            let! lhs = Pattern.break' "="
            let! _ = Pattern.lit "="
            let! rhs = Pattern.restOfLine
            return (lhs.TrimEnd(), rhs.TrimStart())
        }
        let dAlignEquals = transform {
            let! text = getText
            let lines = text.Split('\n')
            let parsed = lines |> Array.map (fun line ->
                match dAssignPat (Ctx.ofString line) with
                | Some (_, (l, r)) -> Some(l, r)
                | None -> None)
            let maxLhs = parsed |> Array.choose id |> Array.map (fun (l, _) -> l.Length) |> Array.max
            let result = Array.map2 (fun line p ->
                match p with
                | Some(l, r) -> sprintf "%-*s = %s" maxLhs l r
                | None -> line) lines parsed |> String.concat "\n"
            do! sel all
            do! rep result
        }
        demoCE "Align assignments on ="
            "pattern { break' \"=\"; lit \"=\"; restOfLine } -> parse each line\ncompute max LHS width -> pad and reassemble"
            dAlignEquals "x = 1\nlongName = 2\ny = 3"
