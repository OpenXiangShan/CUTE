if {[catch {
    source $env(CUTE_EDA_LIBRARIES)
    source $env(CUTE_EDA_SRAM_LIBRARIES)
    set_app_var power_enable_analysis true
    set_app_var power_analysis_mode time_based
    read_verilog $env(CUTE_EDA_NETLIST)
    current_design TestTop
    if {![link]} {
        error "Failed to link the TestTop netlist"
    }
    read_sdc $env(CUTE_EDA_SDC)

    read_fsdb -strip_path $env(CUTE_EDA_WAVE_SCOPE) -zero_delay \
        -time [list $env(CUTE_EDA_WAVE_BEGIN) $env(CUTE_EDA_WAVE_END)] $env(CUTE_EDA_FSDB)
    check_power > check_power.rpt
    update_power
    report_switching_activity -list_not_annotated > report_switching_activity.rpt
    report_units > report_units.rpt
    report_power > report_power.rpt
    report_power -hierarchy -nosplit > report_power_hierarchy.rpt
} message]} {
    puts stderr $message
    exit 1
}
exit 0
