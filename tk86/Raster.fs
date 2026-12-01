module Wisp.Tk86Raster

// Font selection and glyph placement follow Tk's tkUnixRFont.c:
// Copyright (c) 2002-2003 Keith Packard.
// Screen and point scaling follow Tk's tkCmds.c and tkFont.c:
// Copyright (c) 1990-1994 The Regents of the University of California.
// Copyright (c) 1994-1997 and 1994-1998 Sun Microsystems, Inc.
// Copyright (c) 2000 Scriptics Corporation.
// See LICENSE-Tk for terms and disclaimer.

open System
open System.Buffers.Binary
open System.Collections.Generic
open System.Runtime.InteropServices
open Microsoft.FSharp.NativeInterop

#nowarn "9"

module private Native =
    [<Literal>]
    let X11 = "libX11.so.6"
    [<Literal>]
    let Xft = "libXft.so.2"
    [<Literal>]
    let Fontconfig = "libfontconfig.so.1"

    // Public Xlib struct prefixes, through the last field used here.
    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type Screen =
        val mutable Extension: nativeint
        val mutable Display: nativeint
        val mutable Root: unativeint
        val mutable Width: int
        val mutable Height: int
        val mutable WidthMM: int
        val mutable HeightMM: int
        val mutable DepthCount: int
        val mutable Depths: nativeint
        val mutable Depth: int
        val mutable Visual: nativeint
        val mutable DefaultGC: nativeint
        val mutable Colormap: unativeint

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type Visual =
        val mutable Extension: nativeint
        val mutable Id: unativeint
        val mutable Class: int
        val mutable RedMask: unativeint
        val mutable GreenMask: unativeint
        val mutable BlueMask: unativeint

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type Image =
        val mutable Width: int
        val mutable Height: int
        val mutable XOffset: int
        val mutable Format: int
        val mutable Data: nativeint
        val mutable ByteOrder: int
        val mutable BitmapUnit: int
        val mutable BitmapBitOrder: int
        val mutable BitmapPad: int
        val mutable Depth: int
        val mutable BytesPerLine: int
        val mutable BitsPerPixel: int

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type FontSet =
        val mutable Count: int
        val mutable Capacity: int
        val mutable Patterns: nativeint

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type FontMetrics =
        val mutable Ascent: int
        val mutable Descent: int

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type GlyphMetrics =
        val mutable Width: uint16
        val mutable Height: uint16
        val mutable Left: int16
        val mutable Top: int16
        val mutable XAdvance: int16
        val mutable YAdvance: int16

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type ClipRect =
        val X: int16
        val Y: int16
        val W: uint16
        val H: uint16
        new(x,y,w,h) = { X = int16 x; Y = int16 y; W = uint16 w; H = uint16 h }

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type GlyphSpec =
        val Font: nativeint
        val Index: uint32
        val X: int16
        val Y: int16
        new(font, index, x, y) = { Font = font; Index = index; X = x; Y = y }

    [<Struct; StructLayout(LayoutKind.Sequential)>]
    type Color =
        val Pixel: unativeint
        val Red: uint16
        val Green: uint16
        val Blue: uint16
        val Alpha: uint16
        new(rgb: int) =
            { Pixel = unativeint (rgb &&& 0xffffff)
              Red = uint16 (((rgb >>> 16) &&& 255) * 257)
              Green = uint16 (((rgb >>> 8) &&& 255) * 257)
              Blue = uint16 ((rgb &&& 255) * 257)
              Alpha = 0xffffus }

    [<DllImport(X11)>]
    extern nativeint XOpenDisplay(nativeint name)
    [<DllImport(X11)>]
    extern int XCloseDisplay(nativeint display)
    [<DllImport(X11)>]
    extern int XDefaultScreen(nativeint display)
    [<DllImport(X11)>]
    extern nativeint XScreenOfDisplay(nativeint display, int screen)
    [<DllImport(X11)>]
    extern unativeint XCreatePixmap(nativeint display, unativeint drawable, uint32 width, uint32 height, uint32 depth)
    [<DllImport(X11)>]
    extern int XFreePixmap(nativeint display, unativeint pixmap)
    [<DllImport(X11)>]
    extern nativeint XCreateGC(nativeint display, unativeint drawable, unativeint mask, nativeint values)
    [<DllImport(X11)>]
    extern int XFreeGC(nativeint display, nativeint gc)
    [<DllImport(X11)>]
    extern int XSetForeground(nativeint display, nativeint gc, unativeint foreground)
    [<DllImport(X11)>]
    extern int XFillRectangle(nativeint display, unativeint drawable, nativeint gc, int x, int y, uint32 width, uint32 height)
    [<DllImport(X11)>]
    extern nativeint XGetImage(nativeint display, unativeint drawable, int x, int y, uint32 width, uint32 height, unativeint planes, int format)
    [<DllImport(X11)>]
    extern int XDestroyImage(nativeint image)

    [<DllImport(Xft)>]
    extern void XftDefaultSubstitute(nativeint display, int screen, nativeint pattern)
    [<DllImport(Xft)>]
    extern nativeint XftFontOpenPattern(nativeint display, nativeint pattern)
    [<DllImport(Xft)>]
    extern uint32 XftCharIndex(nativeint display, nativeint font, uint32 codePoint)
    [<DllImport(Xft)>]
    extern void XftGlyphExtents(nativeint display, nativeint font, uint32& glyph, int length, GlyphMetrics& metrics)
    [<DllImport(Xft)>]
    extern nativeint XftDrawCreate(nativeint display, unativeint drawable, nativeint visual, unativeint colormap)
    [<DllImport(Xft)>]
    extern void XftDrawDestroy(nativeint draw)
    [<DllImport(Xft)>]
    extern int XftDrawSetClipRectangles(nativeint draw, int x, int y, ClipRect& rect, int count)
    [<DllImport(Xft)>]
    extern int XftDrawSetClip(nativeint draw, nativeint region)
    [<DllImport(Xft)>]
    extern void XftDrawGlyphFontSpec(nativeint draw, Color& color, nativeint specs, int length)

    [<DllImport(Fontconfig)>]
    extern nativeint FcPatternCreate()
    [<DllImport(Fontconfig)>]
    extern void FcPatternDestroy(nativeint pattern)
    [<DllImport(Fontconfig)>]
    extern int FcPatternAddString(nativeint pattern, string name, string value)
    [<DllImport(Fontconfig)>]
    extern int FcPatternAddDouble(nativeint pattern, string name, double value)
    [<DllImport(Fontconfig)>]
    extern int FcPatternAddInteger(nativeint pattern, string name, int value)
    [<DllImport(Fontconfig)>]
    extern int FcConfigSubstitute(nativeint config, nativeint pattern, int kind)
    [<DllImport(Fontconfig)>]
    extern nativeint FcFontSort(nativeint config, nativeint pattern, int trim, nativeint unionCharset, int& result)
    [<DllImport(Fontconfig)>]
    extern void FcFontSetDestroy(nativeint fontSet)
    [<DllImport(Fontconfig)>]
    extern int FcPatternGetCharSet(nativeint pattern, string name, int index, nativeint& charset)
    [<DllImport(Fontconfig)>]
    extern int FcCharSetHasChar(nativeint charset, uint32 codePoint)
    [<DllImport(Fontconfig)>]
    extern nativeint FcFontRenderPrepare(nativeint config, nativeint pattern, nativeint font)

[<Struct>]
type private Glyph =
    { Font: nativeint
      Index: uint32
      Metrics: Native.GlyphMetrics }

type private Face =
    { Source: nativeint
      Charset: nativeint
      mutable Font: nativeint }

let private openFace display pattern face =
    if face.Font = 0n then
        let renderPattern = Native.FcFontRenderPrepare(0n, pattern, face.Source)
        if renderPattern = 0n then invalidOp "Fontconfig could not prepare the Tk font."
        let font = Native.XftFontOpenPattern(display, renderPattern)
        if font = 0n then
            Native.FcPatternDestroy(renderPattern)
            invalidOp "Xft could not open the Tk font."
        face.Font <- font // Xft owns the render pattern after opening it.
    face.Font

let private fontFaces fontSet =
    let set = NativePtr.read (NativePtr.ofNativeInt<Native.FontSet> fontSet)
    if set.Count = 0 then invalidOp "Fontconfig found no fonts for Tk."
    let patterns = NativePtr.ofNativeInt<nativeint> set.Patterns
    Array.init set.Count (fun i ->
        let source = NativePtr.get patterns i
        let mutable charset = 0n
        Native.FcPatternGetCharSet(source, "charset", 0, &charset) |> ignore
        { Source = source; Charset = charset; Font = 0n })

type private Context =
    { Display: nativeint
      Screen: Native.Screen
      FontPattern: nativeint
      Faces: Face array
      Metrics: Native.FontMetrics
      Glyphs: Dictionary<uint32, Glyph> }

let private openDisplay () =
    let display = Native.XOpenDisplay(0n)
    if display = 0n then invalidOp "Tk86 rasterization needs an X11 display (run under Xvfb if headless)."
    try
        let number = Native.XDefaultScreen(display)
        let screenPtr = NativePtr.ofNativeInt<Native.Screen> (Native.XScreenOfDisplay(display, number))
        let mutable screen = NativePtr.read screenPtr
        let visual = NativePtr.read (NativePtr.ofNativeInt<Native.Visual> screen.Visual)
        if screen.Depth <> 24 || visual.Class <> 4 || visual.RedMask <> 0xff0000un ||
           visual.GreenMask <> 0xff00un || visual.BlueMask <> 0xffun then
            invalidOp "Tk86 rasterization needs a 24-bit RGB TrueColor X11 display."

        // Tk scaling 1.0 sets this client's screen dimensions in millimeters.
        // TkFontGetPoints uses the rounded width; Xft's default DPI uses the height.
        let scaledMM px = max 1 (int (25.4 / 72.0 * float px + 0.5))
        screen.WidthMM <- scaledMM screen.Width
        screen.HeightMM <- scaledMM screen.Height
        NativePtr.write screenPtr screen
        display, number, screen
    with _ ->
        Native.XCloseDisplay(display) |> ignore
        reraise ()

let private loadFont display number screen points weight =
    let pattern = Native.FcPatternCreate()
    if pattern = 0n then invalidOp "Fontconfig could not allocate the Tk font pattern."
    try
        Native.FcPatternAddString(pattern, "family", "DejaVu Sans") |> ignore
        Native.FcPatternAddDouble(pattern, "size", points) |> ignore
        Native.FcPatternAddInteger(pattern, "weight", weight) |> ignore
        Native.FcPatternAddInteger(pattern, "slant", 0) |> ignore
        Native.FcConfigSubstitute(0n, pattern, 0) |> ignore
        Native.XftDefaultSubstitute(display, number, pattern)
        let mutable result = 0
        let fontSet = Native.FcFontSort(0n, pattern, 1, 0n, &result)
        if fontSet = 0n then invalidOp "Fontconfig could not find the Tk font set."
        try
            // The process-wide display keeps the set alive for its borrowed face patterns and charsets.
            let faces = fontFaces fontSet
            let font = openFace display pattern faces[0]
            { Display = display; Screen = screen; FontPattern = pattern; Faces = faces
              Metrics = NativePtr.read (NativePtr.ofNativeInt<Native.FontMetrics> font)
              Glyphs = Dictionary<uint32, Glyph>() }
        with _ ->
            Native.FcFontSetDestroy(fontSet)
            reraise ()
    with _ ->
        Native.FcPatternDestroy(pattern)
        reraise ()

// One private display; independent Tk font patterns/glyph caches share its screen scaling.
let private gate = obj ()
let private contexts =
    let display, number, screen = openDisplay ()
    let load = loadFont display number screen
    let fixedPoints = 12.0 * 72.0 / 25.4 * float screen.WidthMM / float screen.Width
    [| lazy(load fixedPoints 100); lazy(load 10.0 100); lazy(load 10.0 200) |]
let private context = contexts[0].Value

let private glyphFor context codePoint =
    let mutable glyph = Unchecked.defaultof<Glyph>
    if context.Glyphs.TryGetValue(codePoint, &glyph) then glyph
    else
        let faces = context.Faces
        let mutable i = 0
        if codePoint <> 0u then
            while i < faces.Length &&
                  (faces[i].Charset = 0n || Native.FcCharSetHasChar(faces[i].Charset, codePoint) = 0) do
                i <- i + 1
        let face = if i < faces.Length then faces[i] else faces[0]
        let font = openFace context.Display context.FontPattern face
        let mutable index = Native.XftCharIndex(context.Display, font, codePoint)
        let mutable metrics = Unchecked.defaultof<Native.GlyphMetrics>
        Native.XftGlyphExtents(context.Display, font, &index, 1, &metrics)
        glyph <- { Font = font; Index = index; Metrics = metrics }
        context.Glyphs.Add(codePoint, glyph)
        glyph

type Font internal (index:int) =
    // Metrics are immutable, but opening an Xft face the first time shares
    // the drawable connection with concurrent raster operations.
    let metrics () =
        let ctx = contexts[index]
        if ctx.IsValueCreated then ctx.Value.Metrics
        else lock gate (fun () -> ctx.Value.Metrics)
    member internal _.Index = index
    member _.Ascent = (metrics()).Ascent
    member _.Linespace =
        let m = metrics()
        m.Ascent + m.Descent
    member _.Width(label:string) =
        lock gate (fun () ->
            let ctx = contexts[index].Value
            let mutable width = 0
            for rune in label.EnumerateRunes() do
                width <- width + int (glyphFor ctx (uint32 rune.Value)).Metrics.XAdvance
            width)

let widgetFont = Font(0)
let defaultFont = Font(1)
let headingFont = Font(2)
let textFont = defaultFont

let ascent = widgetFont.Ascent
let linespace = widgetFont.Linespace
let glyphWidth (codepoint: int) =
    lock gate (fun () -> int (glyphFor context (uint32 codepoint)).Metrics.XAdvance)
let textWidth (label: string) = widgetFont.Width(label)

let private createDrawable width height =
    let display = context.Display
    let screen = context.Screen
    let pixmap = Native.XCreatePixmap(display, screen.Root, uint32 width, uint32 height, 24u)
    if pixmap = 0un then invalidOp "X11 could not allocate a Tk pixmap."
    let gc = Native.XCreateGC(display, pixmap, 0un, 0n)
    if gc = 0n then
        Native.XFreePixmap(display, pixmap) |> ignore
        invalidOp "X11 could not allocate a Tk graphics context."
    let draw = Native.XftDrawCreate(display, pixmap, screen.Visual, screen.Colormap)
    if draw = 0n then
        Native.XFreeGC(display, gc) |> ignore
        Native.XFreePixmap(display, pixmap) |> ignore
        invalidOp "Xft could not allocate a Tk drawing context."
    // XCreatePixmap leaves the contents undefined; start with the GC's default black.
    Native.XFillRectangle(display, pixmap, gc, 0, 0, uint32 width, uint32 height) |> ignore
    struct (pixmap, gc, draw)

let inline private copyPixels width height pixmap ([<InlineIfLambda>] writePixel: int -> uint32 -> unit) =
    let image = Native.XGetImage(context.Display, pixmap, 0, 0, uint32 width, uint32 height, 0xffffffun, 2) // ZPixmap
    if image = 0n then invalidOp "X11 could not read the Tk pixmap."
    try
        let header = NativePtr.read (NativePtr.ofNativeInt<Native.Image> image)
        let littleEndian = header.ByteOrder = 0 // LSBFirst
        if header.BitsPerPixel = 32 then
            let swap = littleEndian <> BitConverter.IsLittleEndian
            for y = 0 to height - 1 do
                let row = NativePtr.ofNativeInt<uint32> (header.Data + nativeint y * nativeint header.BytesPerLine)
                let offset = y * width
                for x = 0 to width - 1 do
                    let pixel = NativePtr.get row x
                    writePixel (offset + x) (if swap then BinaryPrimitives.ReverseEndianness(pixel) else pixel)
        elif header.BitsPerPixel = 24 then
            for y = 0 to height - 1 do
                let row = NativePtr.ofNativeInt<byte> (header.Data + nativeint y * nativeint header.BytesPerLine)
                let offset = y * width
                for x = 0 to width - 1 do
                    let i = x * 3
                    let a = uint32 (NativePtr.get row i)
                    let g = uint32 (NativePtr.get row (i + 1))
                    let b = uint32 (NativePtr.get row (i + 2))
                    let r, b = if littleEndian then b, a else a, b
                    writePixel (offset + x) ((r <<< 16) ||| (g <<< 8) ||| b)
        else
            invalidOp "X11 returned an unexpected format for the 24-bit Tk pixmap."
    finally
        Native.XDestroyImage(image) |> ignore

[<Literal>]
let private MaxCoordinate = 32767

[<Sealed>]
type Raster(width: int, height: int) =
    do
        if width < 1 || width > MaxCoordinate then invalidArg (nameof width) "Width is out of range for an X11 pixmap."
        if height < 1 || height > MaxCoordinate then invalidArg (nameof height) "Height is out of range for an X11 pixmap."
        if int64 width * int64 height * 3L > int64 System.Array.MaxLength then
            invalidArg (nameof height) "The packed RGB image is too large."

    let struct (pixmap, gc, draw) = lock gate (fun () -> createDrawable width height)
    let mutable disposed = false
    let mutable clip = struct (0, 0, width, height)

    let setClip (struct (x, y, w, h) as bounds) =
        clip <- bounds
        if x = 0 && y = 0 && w = width && h = height then
            Native.XftDrawSetClip(draw, 0n) |> ignore
        else
            let mutable rect = Native.ClipRect(x, y, w, h)
            Native.XftDrawSetClipRectangles(draw, 0, 0, &rect, 1) |> ignore

    let ensureAlive () =
        if disposed then raise (ObjectDisposedException(nameof Raster))

    member _.Width = width
    member _.Height = height
    /// Intersect nested cell/viewport clips. Restores the caller's clip even on error.
    member _.WithClip(x:int, y:int, w:int, h:int, paint:unit -> unit) =
        lock gate (fun () ->
            ensureAlive ()
            let struct (cx, cy, cw, ch) as old = clip
            let x0, y0 = max cx x, max cy y
            let x1 = min (int64 (cx+cw)) (int64 x + int64 w)
            let y1 = min (int64 (cy+ch)) (int64 y + int64 h)
            if x1 > int64 x0 && y1 > int64 y0 then
                let bounds = struct (x0, y0, int x1-x0, int y1-y0)
                if bounds = old then paint ()
                else
                    setClip bounds
                    try paint () finally setClip old)

    member _.Rect(x: int, y: int, w: int, h: int, rgb: int) =
        lock gate (fun () ->
            ensureAlive ()
            let struct (cx, cy, cw, ch) = clip
            let x0 = max cx x
            let y0 = max cy y
            let x1 = min (int64 (cx+cw)) (int64 x + int64 w)
            let y1 = min (int64 (cy+ch)) (int64 y + int64 h)
            if x1 > int64 x0 && y1 > int64 y0 then
                Native.XSetForeground(context.Display, gc, unativeint (rgb &&& 0xffffff)) |> ignore
                Native.XFillRectangle(context.Display, pixmap, gc, x0, y0, uint32 (int x1 - x0), uint32 (int y1 - y0)) |> ignore)

    member this.Text(x: int, baseline: int, label: string, rgb: int) =
        this.Text(widgetFont, x, baseline, label, rgb)

    member _.Text(font:Font, x: int, baseline: int, label: string, rgb: int) =
        lock gate (fun () ->
            ensureAlive ()
            if label.Length > 0 then
                let ctx = contexts[font.Index].Value
                // Tk sends absolute, unkerned glyph positions, including fallback fonts, in batches.
                let capacity = min 1024 label.Length
                let specs = NativePtr.stackalloc<Native.GlyphSpec> capacity
                let specsPtr = NativePtr.toNativeInt specs
                let mutable color = Native.Color(rgb)
                let mutable penX = int64 x
                let mutable penY = int64 baseline
                let mutable count = 0
                for rune in label.EnumerateRunes() do
                    let glyph = glyphFor ctx (uint32 rune.Value)
                    let metrics = glyph.Metrics
                    if penX >= -32768L && penY >= -32768L &&
                       penX <= int64 MaxCoordinate - int64 metrics.Width &&
                       penY <= int64 MaxCoordinate - int64 metrics.Height then
                        NativePtr.set specs count (Native.GlyphSpec(glyph.Font, glyph.Index, int16 penX, int16 penY))
                        count <- count + 1
                        if count = capacity then
                            Native.XftDrawGlyphFontSpec(draw, &color, specsPtr, count)
                            count <- 0
                    penX <- penX + int64 metrics.XAdvance
                    penY <- penY + int64 metrics.YAdvance
                if count <> 0 then Native.XftDrawGlyphFontSpec(draw, &color, specsPtr, count))

    member _.ToFramebuffer() : Rbt.Renderer.Types.Framebuffer =
        lock gate (fun () ->
            ensureAlive ()
            let pixels = Array.zeroCreate<uint32> (width * height)
            copyPixels width height pixmap (fun i pixel -> pixels[i] <- pixel ||| 0xff000000u)
            { W = width; H = height; Px = Memory<uint32>(pixels) })

    interface IDisposable with
        member _.Dispose() =
            lock gate (fun () ->
                if not disposed then
                    disposed <- true
                    Native.XftDrawDestroy(draw)
                    Native.XFreeGC(context.Display, gc) |> ignore
                    Native.XFreePixmap(context.Display, pixmap) |> ignore)
