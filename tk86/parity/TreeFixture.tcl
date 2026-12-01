# The reference uses Tk's own named fonts, theme layouts, and class bindings.
proc treeFixture {kind active pressed focused disabled selected selection} {
    ttk::treeview .w -columns {size kind} -height 4 -selectmode browse
    foreach col {#0 size kind} title {Name Size Type} width {96 56 68} {
        .w column $col -width $width
        .w heading $col -text $title
    }
    .w insert {} end -id album -text Album -values {{} Folder} -open [expr {$kind ne "tree-closed"}]
    .w insert album end -id trip -text Trip -values {{} Folder} -open 1
    .w insert trip end -id photo -text {Mountain sunrise} -values {{32 KiB} JPEG}
    .w insert album end -id map -text Map -values {{12 KiB} PNG}
    .w insert {} end -id notes -text Notes -values {165 Text}
    if {$selected} {.w selection set trip; .w focus trip}
    if {$disabled} {.w state disabled}
    pack .w
    wm deiconify .
    update
    if {$focused} {focus -force .w} else {focus -force .}
    if {$kind eq "tree-scrolled"} {.w yview scroll 1 units}
    if {$kind eq "tree-resized"} {
        event generate .w <ButtonPress-1> -x 96 -y 8
        event generate .w <B1-Motion> -x 113 -y 8
        event generate .w <ButtonRelease-1> -x 113 -y 8
        event generate .w <Leave>
        focus -force .
    }
    if {$pressed} {
        event generate .w <Motion> -x 1 -y 1
        event generate .w <ButtonPress-1> -x 1 -y 1
    }
    update
    return .w
}
