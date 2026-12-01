module Editor.FSharpSyntax

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text
open Editor.TextTransform

// ═══════════════════════════════════════════════════════════
//  Syntax element selectors
// ═══════════════════════════════════════════════════════════

type SyntaxElement =
    | SLetBinding       // entire let binding (let x = ...)
    | SLetName          // name pattern in let binding
    | SLetBody          // body expression of let binding
    | STypeDecl         // entire type declaration
    | STypeName         // name of a type declaration
    | SOpenDecl         // open statement (open System.IO)
    | SMatchExpr        // entire match expression
    | SMatchClause      // individual match clause (| pattern -> expr)
    | SIfExpr           // if-then-else expression
    | SLambda           // fun/function expression
    | SStringLit        // string literal constant
    | SParen            // parenthesized expression
    | SAttribute        // attribute ([<...>])
    | STuple            // tuple expression
    | SListExpr         // list/array expression
    | SRecordField      // individual record field assignment
    | SModuleDecl       // entire module declaration

// ═══════════════════════════════════════════════════════════
//  Range-to-offset converter
// ═══════════════════════════════════════════════════════════

let private lineOffsets (source: string) : int array =
    let offsets = ResizeArray<int>()
    offsets.Add(0)
    for i in 0 .. source.Length - 1 do
        if source.[i] = '\n' then offsets.Add(i + 1)
    offsets.ToArray()

let private rangeToOffsets (offsets: int array) (range: Range) : int * int =
    let startLine = range.StartLine - 1  // FCS 1-based → 0-based
    let endLine = range.EndLine - 1
    let s = if startLine < offsets.Length then offsets.[startLine] + range.StartColumn else 0
    let e = if endLine < offsets.Length then offsets.[endLine] + range.EndColumn else 0
    (s, e)

// ═══════════════════════════════════════════════════════════
//  AST walker
// ═══════════════════════════════════════════════════════════

let rec private walkExpr (sel: SyntaxElement) (expr: SynExpr) (acc: ResizeArray<Range>) =
    // Check for match at current node
    match sel, expr with
    | SStringLit, SynExpr.Const(SynConst.String _, range) -> acc.Add(range)
    | SStringLit, SynExpr.InterpolatedString(_, _, range) -> acc.Add(range)
    | SIfExpr, SynExpr.IfThenElse(_, _, _, _, _, range, _) -> acc.Add(range)
    | SLambda, SynExpr.Lambda(_, _, _, _, _, range, _) -> acc.Add(range)
    | SLambda, SynExpr.MatchLambda(_, _, _, _, range) -> acc.Add(range)
    | SParen, SynExpr.Paren(_, _, _, range) -> acc.Add(range)
    | STuple, SynExpr.Tuple(_, _, _, range) -> acc.Add(range)
    | SMatchExpr, SynExpr.Match(_, _, _, range, _) -> acc.Add(range)
    | SMatchExpr, SynExpr.MatchBang(_, _, _, range, _) -> acc.Add(range)
    | SListExpr, SynExpr.ArrayOrList(_, _, range) -> acc.Add(range)
    | SListExpr, SynExpr.ArrayOrListComputed(_, _, range) -> acc.Add(range)
    | _ -> ()
    // Always recurse into sub-expressions
    walkExprChildren sel expr acc

and private walkExprChildren (sel: SyntaxElement) (expr: SynExpr) (acc: ResizeArray<Range>) =
    match expr with
    | SynExpr.Paren(inner, _, _, _) -> walkExpr sel inner acc
    | SynExpr.Quote(_, _, inner, _, _) -> walkExpr sel inner acc
    | SynExpr.Typed(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.Tuple(_, exprs, _, _) ->
        for e in exprs do walkExpr sel e acc
    | SynExpr.ArrayOrList(_, exprs, _) ->
        for e in exprs do walkExpr sel e acc
    | SynExpr.ArrayOrListComputed(_, inner, _) -> walkExpr sel inner acc
    | SynExpr.Record(_, copyInfo, fields, _) ->
        match copyInfo with
        | Some(e, _) -> walkExpr sel e acc
        | None -> ()
        for SynExprRecordField(_, _, exprOpt, _, _) in fields do
            match sel with
            | SRecordField ->
                match exprOpt with
                | Some e -> acc.Add(e.Range)  // approximate: field = expr
                | None -> ()
            | _ -> ()
            match exprOpt with
            | Some e -> walkExpr sel e acc
            | None -> ()
    | SynExpr.AnonRecd(_, copyInfo, fields, _, _) ->
        match copyInfo with
        | Some(e, _) -> walkExpr sel e acc
        | None -> ()
        for _, _, e in fields do walkExpr sel e acc
    | SynExpr.New(_, _, inner, _) -> walkExpr sel inner acc
    | SynExpr.ObjExpr(_, _, _, bindings, _, _, _, _) ->
        for b in bindings do walkBinding sel b acc
    | SynExpr.While(_, guard, body, _) ->
        walkExpr sel guard acc
        walkExpr sel body acc
    | SynExpr.WhileBang(_, guard, body, _) ->
        walkExpr sel guard acc
        walkExpr sel body acc
    | SynExpr.For(_, _, _, _, identBody, _, toBody, doBody, _) ->
        walkExpr sel identBody acc
        walkExpr sel toBody acc
        walkExpr sel doBody acc
    | SynExpr.ForEach(_, _, _, _, _, enumExpr, bodyExpr, _) ->
        walkExpr sel enumExpr acc
        walkExpr sel bodyExpr acc
    | SynExpr.ComputationExpr(_, inner, _) -> walkExpr sel inner acc
    | SynExpr.Lambda(_, _, _, body, _, _, _) -> walkExpr sel body acc
    | SynExpr.MatchLambda(_, _, clauses, _, _) ->
        walkMatchClauses sel clauses acc
    | SynExpr.Match(_, matchExpr, clauses, _, _) ->
        walkExpr sel matchExpr acc
        walkMatchClauses sel clauses acc
    | SynExpr.MatchBang(_, matchExpr, clauses, _, _) ->
        walkExpr sel matchExpr acc
        walkMatchClauses sel clauses acc
    | SynExpr.Do(inner, _) -> walkExpr sel inner acc
    | SynExpr.Assert(inner, _) -> walkExpr sel inner acc
    | SynExpr.App(_, _, func, arg, _) ->
        walkExpr sel func acc
        walkExpr sel arg acc
    | SynExpr.TypeApp(inner, _, _, _, _, _, _) -> walkExpr sel inner acc
    | SynExpr.LetOrUse letOrUse ->
        for b in letOrUse.Bindings do walkBinding sel b acc
        walkExpr sel letOrUse.Body acc
    | SynExpr.TryWith(tryExpr, withCases, _, _, _, _) ->
        walkExpr sel tryExpr acc
        walkMatchClauses sel withCases acc
    | SynExpr.TryFinally(tryExpr, finallyExpr, _, _, _, _) ->
        walkExpr sel tryExpr acc
        walkExpr sel finallyExpr acc
    | SynExpr.Lazy(inner, _) -> walkExpr sel inner acc
    | SynExpr.Sequential(_, _, e1, e2, _, _) ->
        walkExpr sel e1 acc
        walkExpr sel e2 acc
    | SynExpr.SequentialOrImplicitYield(_, e1, e2, e3, _) ->
        walkExpr sel e1 acc
        walkExpr sel e2 acc
        walkExpr sel e3 acc
    | SynExpr.IfThenElse(ifExpr, thenExpr, elseExprOpt, _, _, _, _) ->
        walkExpr sel ifExpr acc
        walkExpr sel thenExpr acc
        match elseExprOpt with Some e -> walkExpr sel e acc | None -> ()
    | SynExpr.LongIdentSet(_, inner, _) -> walkExpr sel inner acc
    | SynExpr.DotGet(inner, _, _, _) -> walkExpr sel inner acc
    | SynExpr.DotLambda(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.DotSet(target, _, rhs, _) ->
        walkExpr sel target acc
        walkExpr sel rhs acc
    | SynExpr.Set(target, rhs, _) ->
        walkExpr sel target acc
        walkExpr sel rhs acc
    | SynExpr.DotIndexedGet(obj, idx, _, _) ->
        walkExpr sel obj acc
        walkExpr sel idx acc
    | SynExpr.DotIndexedSet(obj, idx, value, _, _, _) ->
        walkExpr sel obj acc
        walkExpr sel idx acc
        walkExpr sel value acc
    | SynExpr.NamedIndexedPropertySet(_, e1, e2, _) ->
        walkExpr sel e1 acc
        walkExpr sel e2 acc
    | SynExpr.DotNamedIndexedPropertySet(target, _, arg, rhs, _) ->
        walkExpr sel target acc
        walkExpr sel arg acc
        walkExpr sel rhs acc
    | SynExpr.Upcast(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.Downcast(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.InferredUpcast(inner, _) -> walkExpr sel inner acc
    | SynExpr.InferredDowncast(inner, _) -> walkExpr sel inner acc
    | SynExpr.AddressOf(_, inner, _, _) -> walkExpr sel inner acc
    | SynExpr.IndexRange(e1Opt, _, e2Opt, _, _, _) ->
        match e1Opt with Some e -> walkExpr sel e acc | None -> ()
        match e2Opt with Some e -> walkExpr sel e acc | None -> ()
    | SynExpr.IndexFromEnd(inner, _) -> walkExpr sel inner acc
    | SynExpr.YieldOrReturn(_, inner, _, _) -> walkExpr sel inner acc
    | SynExpr.YieldOrReturnFrom(_, inner, _, _) -> walkExpr sel inner acc
    | SynExpr.DoBang(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.Fixed(inner, _) -> walkExpr sel inner acc
    | SynExpr.DebugPoint(_, _, inner) -> walkExpr sel inner acc
    | SynExpr.Dynamic(func, _, arg, _) ->
        walkExpr sel func acc
        walkExpr sel arg acc
    | SynExpr.TypeTest(inner, _, _) -> walkExpr sel inner acc
    | SynExpr.TraitCall(_, _, inner, _) -> walkExpr sel inner acc
    | SynExpr.JoinIn(lhs, _, rhs, _) ->
        walkExpr sel lhs acc
        walkExpr sel rhs acc
    | SynExpr.InterpolatedString(parts, _, _) ->
        for part in parts do
            match part with
            | SynInterpolatedStringPart.FillExpr(e, _) -> walkExpr sel e acc
            | _ -> ()
    // Terminals: Const, Ident, LongIdent, Null, Typar, etc.
    | _ -> ()

and private walkMatchClauses (sel: SyntaxElement) (clauses: SynMatchClause list) (acc: ResizeArray<Range>) =
    for (SynMatchClause(_, whenExprOpt, resultExpr, range, _, _)) in clauses do
        if sel = SMatchClause then acc.Add(range)
        match whenExprOpt with
        | Some e -> walkExpr sel e acc
        | None -> ()
        walkExpr sel resultExpr acc

and private walkBinding (sel: SyntaxElement) (binding: SynBinding) (acc: ResizeArray<Range>) =
    let (SynBinding(_, _, _, _, attrs, _, _, headPat, _, expr, rangeOfBinding, _, _)) = binding
    match sel with
    | SLetBinding -> acc.Add(binding.RangeOfBindingWithRhs)
    | SLetName -> acc.Add(headPat.Range)
    | SLetBody -> acc.Add(expr.Range)
    | SAttribute ->
        for attrList in attrs do
            acc.Add(attrList.Range)
    | _ -> ()
    walkExpr sel expr acc

and private walkTypeDefn (sel: SyntaxElement) (td: SynTypeDefn) (acc: ResizeArray<Range>) =
    let (SynTypeDefn(componentInfo, typeRepr, members, _, _, _)) = td
    let (SynComponentInfo(attrs, _, _, _, _, _, _, nameRange)) = componentInfo
    match sel with
    | STypeName -> acc.Add(nameRange)
    | SAttribute ->
        for attrList in attrs do
            acc.Add(attrList.Range)
    | _ -> ()
    // Walk type repr for embedded expressions
    walkTypeRepr sel typeRepr acc
    for m in members do walkMemberDefn sel m acc

and private walkTypeRepr (sel: SyntaxElement) (repr: SynTypeDefnRepr) (acc: ResizeArray<Range>) =
    match repr with
    | SynTypeDefnRepr.ObjectModel(_, members, _) ->
        for m in members do walkMemberDefn sel m acc
    | SynTypeDefnRepr.Simple(_, _) -> ()
    | SynTypeDefnRepr.Exception(_) -> ()

and private walkMemberDefn (sel: SyntaxElement) (mem: SynMemberDefn) (acc: ResizeArray<Range>) =
    match mem with
    | SynMemberDefn.Member(binding, _) -> walkBinding sel binding acc
    | SynMemberDefn.LetBindings(bindings, _, _, _, _) ->
        for b in bindings do walkBinding sel b acc
    | SynMemberDefn.GetSetMember(getBinding, setBinding, _, _) ->
        match getBinding with Some b -> walkBinding sel b acc | None -> ()
        match setBinding with Some b -> walkBinding sel b acc | None -> ()
    | SynMemberDefn.AutoProperty(_, _, _, _, _, _, _, _, _, expr, _, _) ->
        walkExpr sel expr acc
    | _ -> ()

let rec private walkDecl (sel: SyntaxElement) (decl: SynModuleDecl) (acc: ResizeArray<Range>) =
    match sel, decl with
    | SOpenDecl, SynModuleDecl.Open(_, range) -> acc.Add(range)
    | STypeDecl, SynModuleDecl.Types(_, range) -> acc.Add(range)
    | SModuleDecl, SynModuleDecl.NestedModule(_, _, _, _, range, _) -> acc.Add(range)
    | SAttribute, SynModuleDecl.Attributes(attrLists, _) ->
        for attrList in attrLists do acc.Add(attrList.Range)
    | _ -> ()
    // Always recurse into contents
    match decl with
    | SynModuleDecl.Let(_, bindings, _, _) ->
        for b in bindings do walkBinding sel b acc
    | SynModuleDecl.Expr(expr, _) ->
        walkExpr sel expr acc
    | SynModuleDecl.Types(typeDefns, _) ->
        for td in typeDefns do walkTypeDefn sel td acc
    | SynModuleDecl.NestedModule(_, _, decls, _, _, _) ->
        for d in decls do walkDecl sel d acc
    | SynModuleDecl.Exception(SynExceptionDefn(_, _, members, _), _range) ->
        for m in members do walkMemberDefn sel m acc
    | _ -> ()

// ═══════════════════════════════════════════════════════════
//  Top-level parse + find
// ═══════════════════════════════════════════════════════════

let private parse (source: string) =
    let checker = FSharpChecker.Create()
    let sourceText = SourceText.ofString source
    let (parsingOpts, _) =
        checker.GetParsingOptionsFromCommandLineArgs([ "script.fsx" ])
    let parseResults =
        checker.ParseFile("script.fsx", sourceText, parsingOpts)
        |> Async.RunSynchronously
    parseResults.ParseTree

/// Walk an already-parsed tree, returning sorted offset ranges
let findSyntaxInTree (selector: SyntaxElement) (tree: ParsedInput) (source: string) : (int * int) list =
    let offsets = lineOffsets source
    match tree with
    | ParsedInput.ImplFile(implFile) ->
        let acc = ResizeArray<Range>()
        for m in implFile.Contents do
            let (SynModuleOrNamespace(_, _, _, decls, _, _, _, _, _)) = m
            for d in decls do walkDecl selector d acc
        acc
        |> Seq.map (rangeToOffsets offsets)
        |> Seq.sortBy fst
        |> Seq.toList
    | _ -> []

let findSyntax (selector: SyntaxElement) (source: string) : (int * int) list =
    let tree = parse source
    findSyntaxInTree selector tree source

/// First element whose start is strictly after `offset`
let nextSyntax (selector: SyntaxElement) (source: string) (offset: int) : (int * int) option =
    let ranges = findSyntax selector source
    ranges |> List.tryFind (fun (s, _) -> s > offset)

/// Last element whose start is strictly before `offset`
let prevSyntax (selector: SyntaxElement) (source: string) (offset: int) : (int * int) option =
    let ranges = findSyntax selector source
    ranges |> List.filter (fun (s, _) -> s < offset) |> List.tryLast

/// Smallest element that fully contains `offset` (start <= offset < end)
let enclosingSyntax (selector: SyntaxElement) (source: string) (offset: int) : (int * int) option =
    let ranges = findSyntax selector source
    ranges
    |> List.filter (fun (s, e) -> s <= offset && offset < e)
    |> List.sortBy (fun (s, e) -> e - s)
    |> List.tryHead

// ═══════════════════════════════════════════════════════════
//  TextTransform integration
// ═══════════════════════════════════════════════════════════

/// Create cursors at all AST nodes matching the given syntax element
let selectBySyntax (selector: SyntaxElement) : Transform<int> = fun ctx ->
    let source = Ctx.text ctx
    let ranges = findSyntax selector source
    if ranges.IsEmpty then (ctx, 0)
    else
        let cursors = ranges |> List.map (fun (s, e) -> Cursor.range s e)
        ({ ctx with Cursors = cursors }, cursors.Length)

/// Create cursors at AST nodes matching selector, then filter by predicate
let selectBySyntaxWhere (selector: SyntaxElement) (pred: string -> bool) : Transform<int> = fun ctx ->
    let source = Ctx.text ctx
    let ranges = findSyntax selector source
    let cursors =
        ranges
        |> List.map (fun (s, e) -> Cursor.range s e)
        |> List.filter (fun c -> pred (Cursor.text ctx.Doc c))
    if cursors.IsEmpty then (ctx, 0)
    else ({ ctx with Cursors = cursors }, cursors.Length)

/// Parse source, find all syntax elements, return their text
let extractSyntax (selector: SyntaxElement) (source: string) : string list =
    let ranges = findSyntax selector source
    ranges |> List.map (fun (s, e) -> source.Substring(s, e - s))
