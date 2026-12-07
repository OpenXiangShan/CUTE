if {[catch {
    set top $env(CUTE_EDA_TOP)
    source $env(CUTE_EDA_LIBRARIES)
    if {$env(CUTE_EDA_SRAM_MODE) eq "macro"} {
        source $env(CUTE_EDA_SRAM_LIBRARIES)
    }
    set filelist [open $env(CUTE_EDA_FILELIST) r]
    set rtl_files [split [string trim [read $filelist]] "\n"]
    close $filelist
    if {![analyze -format sverilog $rtl_files] || ![elaborate $top]} {
        error "Failed to elaborate $top"
    }
    current_design $top
    if {![link]} {
        error "Failed to link $top"
    }

    create_clock -name clock -period $env(CUTE_EDA_CLOCK_NS) [get_ports clock]
    source $env(CUTE_EDA_CONSTRAINTS)
    if {[info exists env(CUTE_EDA_SETUP_UNCERTAINTY_NS)] && $env(CUTE_EDA_SETUP_UNCERTAINTY_NS) ne ""} {
        set_clock_uncertainty -setup $env(CUTE_EDA_SETUP_UNCERTAINTY_NS) [get_clocks clock]
    }
    check_timing > check_timing.rpt
    set compile_options {-no_autoungroup -no_seq_output_inversion -gate_clock}
    if {[shell_is_in_topographical_mode]} {
        lappend compile_options -spg
    }
    if {![compile_ultra {*}$compile_options]} {
        error "$top synthesis failed"
    }

    if {![sizeof_collection [get_timing_paths -delay_type max -max_paths 1]]} {
        error "$top has no constrained setup paths"
    }
    report_qor > report_qor.rpt
    report_timing -delay_type max -max_paths 20 > report_setup.rpt
    report_timing -delay_type min -max_paths 20 > report_hold.rpt
    report_area -hierarchy > report_area.rpt
    write -format verilog -hierarchy -output "${top}.syn.v"
    write_sdc "${top}.sdc"
} message]} {
    puts stderr $message
    exit 1
}
exit 0
