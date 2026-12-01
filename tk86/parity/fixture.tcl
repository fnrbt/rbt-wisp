# Driven over stdin by generate.py; each line is one manifest record.
if {[package require Tk] ne "8.6.17"} {
    error "The reference generator requires Tk 8.6.17, got [package provide Tk]"
}
tk scaling 1.0
ttk::style theme use default
foreach script {FormsFixture.tcl EditorsFixture.tcl WorkspaceFixture.tcl MenusFixture.tcl TreeFixture.tcl ComboFixture.tcl} {
    source [file join [file dirname [info script]] $script]
}
proc reportWidget {w {expectedWidth {}}} {
    update
    if {$expectedWidth eq {}} {set expectedWidth [winfo reqwidth $w]}
    puts "[winfo id $w] $expectedWidth [winfo reqheight $w] [winfo width $w] [winfo height $w]"
    flush stdout
}
wm withdraw .
wm overrideredirect . 1
wm geometry . +0+0

while {[gets stdin line] >= 0} {
    if {[catch {
        # Finish the previous gesture before reusing its window path. X11 Tk
        # remembers the pressed window across destruction until ButtonRelease.
        if {[winfo exists .w]} {
            if {$kind eq "forms-select" && $selected} {tk::MenuUnpost [.w cget -menu]}
            if {$pressed} {event generate .w <ButtonRelease-1> -x 1 -y 1}
            event generate .w <Leave>
            destroy .w
        }
        lassign $line name kind active pressed focused disabled selected selection
        # X11 checkbuttons toggle on press. Start in the opposite state.
        set value [expr {$selected != ($pressed && $kind eq "checkbutton")}]
        switch -glob -- $kind {
            button {
                button .w -text Sample -font {{DejaVu Sans} -12}
            }
            checkbutton {
                checkbutton .w -text Sample -font {{DejaVu Sans} -12} -variable value
            }
            entry {
                # Hold the visible caret phase while the external X client reads pixels.
                entry .w -width 12 -font {{DejaVu Sans} -12} -insertofftime 0
                .w insert 0 Sample
                .w icursor end
                if {$selection} {.w selection range 1 4}
            }
            label {
                label .w -text [expr {$selected ? "First line\nSecond" : "Sample"}] -font {{DejaVu Sans} -12}
            }
            frame {
                frame .w -width 48 -height 24 -borderwidth 1 -relief [expr {$selected ? "sunken" : "raised"}]
            }
            progress {
                ttk::progressbar .w -length 100 -value [expr {$selected ? 50 : 0}]
            }
            forms-* {formsFixture $kind $selected}
            editor-* {editorFixture .w $kind $selection}
            workspace-* {workspaceFixture $kind $selected}
            menus-* {set posted [menusFixture $kind $selected]}
            tree-* {set posted [treeFixture $kind $active $pressed $focused $disabled $selected $selection]}
            combo-* {set posted [comboFixture $kind $active $pressed $focused $disabled $selected $selection]}
            default {error "unknown widget kind: $kind"}
        }
        if {[string match combo-popup* $kind]} {
            # ttk explicitly requests the anchor's mapped width for its popdown window.
            reportWidget $posted [winfo width .w]
        } elseif {[string match menus-* $kind] || [string match tree-* $kind] || [string match combo-* $kind]} {
            reportWidget $posted
        } else {
            if {$disabled} {
                .w configure -state disabled
            } elseif {$active && $kind ne "entry"} {
                .w configure -state active
            }
            pack .w
            wm deiconify .
            update
            if {$focused} {focus -force .w} else {focus -force .}
            if {$pressed} {
                event generate .w <Enter> -x 1 -y 1
                event generate .w <ButtonPress-1> -x 1 -y 1
            }
            if {$kind eq "forms-select" && $selected} {
                # The flush option menu is an independent X window, not a child in pack.
                tk::MbPost .w
                reportWidget [.w cget -menu]
            } else {
                reportWidget .w
            }
        }
    } message options]} {
        puts stderr $message
        puts stderr [dict get $options -errorinfo]
        exit 1
    }
}
exit
