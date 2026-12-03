if {[catch {
    source $env(CUTE_EDA_LIBRARIES)
    if {$env(CUTE_EDA_SRAM_MODE) eq "macro"} {
        source $env(CUTE_EDA_SRAM_LIBRARIES)
    }
    set filelist [open $env(CUTE_EDA_FILELIST) r]
    set rtl_files [split [string trim [read $filelist]] "\n"]
    close $filelist
    if {![analyze -format sverilog $rtl_files] || ![elaborate TestTop]} {
        error "Failed to elaborate TestTop"
    }
    current_design TestTop
    if {![link]} {
        error "Failed to link TestTop"
    }

    create_clock -name clock -period $env(CUTE_EDA_CLOCK_NS) [get_ports clock]
    source $env(CUTE_EDA_CONSTRAINTS)
    check_timing > check_timing.rpt
    if {![compile_ultra]} {
        error "TestTop synthesis failed"
    }

    if {![sizeof_collection [get_timing_paths -delay_type max -max_paths 1]]} {
        error "TestTop has no constrained setup paths"
    }
    report_qor > report_qor.rpt
    report_timing -delay_type max -max_paths 20 > report_setup.rpt
    report_timing -delay_type min -max_paths 20 > report_hold.rpt
    report_area -hierarchy > report_area.rpt
    write -format verilog -hierarchy -output TestTop.syn.v
    write_sdc TestTop.sdc
} message]} {
    puts stderr $message
    exit 1
}
exit 0
