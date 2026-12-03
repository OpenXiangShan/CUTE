#!/usr/bin/env bash
set -euo pipefail

export PATH="/nfs/tools/synopsys/syn/W-2024.09-SP1/bin:$PATH"
SNPSLMD_LICENSE_FILE=$(/usr/bin/tclsh8.6 <<'TCL'
# Read the Synopsys setting without loading unrelated vendor licenses.
proc module-whatis {args} {}
proc conflict {args} {}
proc setenv {name value} {
    if {$name eq "SNPSLMD_LICENSE_FILE"} {
        set ::synopsys_license $value
    }
}
set site_module /nfs/tools/modulefiles/license
if {[catch {source $site_module}] ||
    ![info exists synopsys_license] ||
    $synopsys_license eq ""} {
    puts stderr "Missing Synopsys license setting in $site_module"
    exit 1
}
puts $synopsys_license
TCL
)
export SNPSLMD_LICENSE_FILE

exec "$@"
