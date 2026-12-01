module ReviewTreeDemo

open Rbt.Renderer
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Workspace
open Wisp.Tk86Tree

let demo () =
    let state = treeState ()
    let reviewed = signal Set.empty<string>
    let descending = signal false
    let pages = ReviewDocument.titles
    let key p = string (p + 1)
    let toggle k =
        reviewed.Update (fun doneSet -> if Set.contains k doneSet then Set.remove k doneSet else Set.add k doneSet)
    let checks p = ReviewDocument.topics p |> Array.mapi (fun i title -> key p + "/" + string (i+1), title)
    let topics = pages |> Array.mapi (fun p _ -> checks p)
    let rows () =
        let doneSet = reviewed.Value
        let rows = pages |> Array.mapi (fun p title ->
            let children = topics[p] |> Array.map (fun (id,label) ->
                { Key=id; Cells=[|label; key p; if doneSet.Contains id then "Reviewed" else "To review"|]; Children=[||] })
            let count = topics[p] |> Array.sumBy (fun (id,_) -> if doneSet.Contains id then 1 else 0)
            { Key=key p; Cells=[|title; key p; sprintf "%d of %d reviewed" count children.Length|]; Children=children })
        if descending.Value then Array.rev rows else rows
    let isTopic (k:string) = k.Contains('/')
    let activate s = if isTopic s then toggle s
    state.Expanded.Value <- Set.singleton (key 0)
    let columns = [| column "Section / review item" 370; { column "Page" 110 with OnHeading=(fun () -> descending.Update not) }; column "Review status" 260 |]
    let view = treeview columns rows state (fun () -> false) activate
    let selectedTopic () = state.Selected.Value |> Option.filter isTopic
    let mark = button (fun () -> "Toggle reviewed") (fun () -> (selectedTopic ()).IsNone) (fun () -> selectedTopic () |> Option.iter toggle)
    let ink = Color.rgb 27uy 48uy 66uy
    columnA MStart CStretch 9. [
        textBold 18. ink "Document review"
        text 12. ink "Expand a page to see its review items. Select an item to mark it reviewed, or click Page to reverse the order."
        expanded 1 (scrolled (Some state.Horizontal) (Some state.Vertical) view.Element)
        rowA MStart CCenter 12. [ mark.Element; textf 12. ink false (fun () -> sprintf "Reviewed: %d" reviewed.Value.Count) ]
    ] |> padding 12.
