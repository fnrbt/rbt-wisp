# Actual classic Tk widgets, driven by the shared fixture protocol.
proc workspaceFixture {kind selected} {
    switch -- $kind {
        workspace-list {
            listbox .w -font {{DejaVu Sans} -12}
            .w insert end "Overview" "Project goals" "Architecture"
            if {$selected} {.w selection set 1}
        }
        workspace-vscroll {
            scrollbar .w -orient vertical
            .w set 0.2 0.6
        }
        workspace-hscroll {
            scrollbar .w -orient horizontal
            .w set 0.2 0.6
        }
        workspace-vscroll-long - workspace-hscroll-long {
            set vertical [expr {$kind eq "workspace-vscroll-long"}]
            frame .w -width [expr {$vertical ? 13 : 200}] -height [expr {$vertical ? 200 : 13}]
            pack propagate .w 0
            scrollbar .w.bar -orient [expr {$vertical ? "vertical" : "horizontal"}]
            .w.bar set 0.2 0.6
            pack .w.bar -fill both -expand 1
        }
        default {error "unknown workspace control: $kind"}
    }
}
