# Use the default-theme ttk combobox and its own native popdown and bindings.
proc comboFixture {kind active pressed focused disabled selected selection} {
    set values {50% 75% 85% 100% 125%}
    set height 10
    if {$kind eq "combo-popup-scroll"} {
        set values {25% 50% 60% 70% 75% 85% 90% 100% 125% 150%}
        set height 4
    }
    ttk::combobox .w -width 12 -height $height -values $values -font {{DejaVu Sans} -12}
    .w set 85%
    .w icursor end
    if {$kind eq "combo-readonly"} {.w state readonly}
    if {$disabled} {.w state disabled}
    pack .w
    wm deiconify .
    update
    if {$focused} {focus -force .w} else {focus -force .}
    if {$active} {.w state active}
    if {$selection || $selected} {.w selection range 0 end}
    update
    if {[string match combo-popup* $kind]} {
        focus -force .w
        update
        event generate .w <KeyPress-Down>
        update
        if {$kind eq "combo-popup-key"} {
            event generate .w.popdown.f.l <KeyPress-Down>
            update
        }
        return .w.popdown
    }
    if {$kind eq "combo-pick-pointer"} {
        set arrow [expr {[winfo width .w] - 6}]
        event generate .w <ButtonPress-1> -x $arrow -y 9
        update
        event generate .w <ButtonRelease-1> -x $arrow -y 9
        set listbox .w.popdown.f.l
        event generate $listbox <Motion> -x 10 -y 59
        event generate $listbox <ButtonPress-1> -x 10 -y 59
        event generate $listbox <ButtonRelease-1> -x 10 -y 59
        update
        if {[.w get] ne "125%" || [winfo ismapped .w.popdown]} {
            error "Combobox pointer selection failed in the native reference"
        }
        # Synthetic X11 grab release may queue a focus change after the selection.
        if {$focused} {focus -force .w}
        update
    }
    return .w
}
