# CUTE timing, area and power evaluations

Run **CUTE EDA** from the GitHub Actions page on `master` and select
`timing` for timing and area or `power` for power. Leave the revision
blank to evaluate the dispatch commit, or supply a full commit SHA reachable
from CUTE `master`. Set `difftest_revision` to a full SHA reachable from
OpenXiangShan/difftest `master` to rerun with a specific version. The default
fetches difftest `master` and uses its tip for the entire run.
For timing and area, enter a `clock_period_ps` value
of at least 333.333 (about 3 GHz). The default is 400 ps (2.5 GHz).
Use 500 ps for 2 GHz.
`setup_uncertainty_ps` defaults to 100 and accepts any finite nonnegative
value, including 0. Timing and area take any hold uncertainty from the site
constraints. Power uses the clock period and constraints from the site profile.
The workflow summary includes the CUTE and difftest SHAs, clock period, setup
uncertainty when set by the workflow, and measured values.

Timing and area use `CUTEV2Top` as the synthesis top. The driver builds
the standalone RTL file list via `make gen-test-top` and Design Compiler
elaborates the CUTE core from that file list. Power uses `TestTop` with
the site gate-level testbench.

## Self-hosted runner

Register a Linux x64 runner with access to `OpenXiangShan/CUTE` and assign it
the `cute-eda` label. One runner can execute both evaluations, one job at a time.
If the runner is managed through an organization runner group, restrict that
group to the CUTE repository and the evaluation workflow at
`OpenXiangShan/CUTE/.github/workflows/eda-evaluate.yml@refs/heads/master`.
The label selects a runner, and the runner group's access settings control
which workflows can use it.

Install Git, Make, Python 3, Mill, firtool and the Java version used by the
CUTE build. Make the tools available to the runner account on PATH.

Use these directories on node033 with the runner running as `cirunner`.

- `/nfs/share/cute-eda/node-env.sh` is the site-managed launcher. It sets up the
  EDA environment and runs the command passed by the workflow. The runner
  account needs read access. If the launcher script changes, update its
  SHA-256 checksum in the workflow.
- `/nfs/home/cirunner/ci-runner-cute/profile` holds the site profile described below.
- `/nfs/home/cirunner/ci-runner-cute/state` holds evaluation logs and artifacts outside
  the checkout. The runner can write to it and the `kunminghu` group can
  read evaluation products. Provision space for netlists and FSDB waveforms.

The GitHub job log shows phase progress and a generic failure message. After
a successful evaluation, the job publishes the approved summary fields.
Site profile metadata, full diagnostics and tool output stay on the runner.
Under the state directory, `runs/<run-id>-<attempt>/` holds the driver log and
per-attempt reports, and `netlists/` holds cached netlists and synthesis reports.
The job evaluates the selected revision in the runner's checkout. Before each
run it clears the submodule working trees and keeps their Git objects in
`.git/modules`, so `make init` can reuse them on the same runner.

## Site profile

Provide these files in the profile directory.

- `profile.json` contains `id`, `corner`, `toolset_id`, and `clock_ns`.
  Use a positive clock period in ns for power and local runs without a period
  override. For local runs, point `difftest_checkout` at a clean Git checkout
  or supply its path with `--difftest-checkout`. Give each tool and standard-cell
  library bundle a distinct `toolset_id`. For power runs, also identify the
  SRAM library and simulation model bundle.
  Change that ID when referenced library, model, Tcl or tool content changes.
- `libraries.tcl` sets up the standard-cell libraries for Design Compiler
  and PrimeTime. Use timing units of ns. Timing and area runs do not require
  SRAM libraries.
- `power_libraries.tcl` sets up the SRAM macro libraries used by power runs.
  The power evaluation uses this file for synthesis and PrimeTime, and has a
  separate cache key from the black-box timing and area evaluation.
- `constraints.tcl` adds the input and output constraints, uncertainty and
  justified timing exceptions for the selected top. The top is available
  as `CUTE_EDA_TOP` for any port-specific constraints. The driver creates
  the clock before sourcing this file and applies any setup uncertainty
  from the timing override afterward. The power flow passes the synthesized
  SDC to PrimeTime.
- Timing and area runs skip behavioral SRAM generation. Design Compiler
  reads the generated RTL and one file of empty SRAM modules.
  Power runs require executable `prepare-rtl BUILD_DIR FILELIST`, which maps
  the generated memories to site SRAM models and writes one absolute source
  path per line. The helper receives `CUTE_EDA_SRAM_MODE=macro`.
- Executable `simulate NETLIST RESULTS_DIR int8-mma` runs the site's VCS
  gate-level testbench with the matching cell and SRAM simulation models and
  `CUTE_EDA_CLOCK_NS`. Drive a fixed matrix load, INT8 MMA and store, check the
  result, and return a failing exit code on a timeout or mismatch. Write
  `activity.fsdb` and `window.json` into the results directory. In the JSON,
  give the synthesized design's `scope` in the wave and the workload's
  `begin_ns` and `end_ns` markers.

## Local trial

With the profile ready, run either analysis from a fresh disposable CUTE
checkout at the commit to evaluate. Choose a new results directory each time.

```sh
python3 scripts/eda/run.py timing /work/CUTE /private/cute-profile /private/netlists /private/timing-run \
  --clock-period-ps 400 --setup-uncertainty-ps 100
python3 scripts/eda/run.py power /work/CUTE /private/cute-profile /private/netlists /private/power-run
```

The cache key includes the CUTE and difftest commits, profile,
SRAM mode, clock period, setup uncertainty override, synthesis scripts and
memory generator. Timing uses empty SRAM black boxes, so synthesis avoids
expanding SRAM storage into registers. The reported area excludes SRAM cells
and timing paths inside the SRAMs. Power uses a separate macro-mapped netlist
and cache key. Use the same profile, clock period, setup uncertainty and
workload when comparing revisions. The results retain the setup, hold and
area reports. The power job retains the switching activity report for checking
FSDB annotation.

The EDA site supplies PDK libraries, power-run SRAM mapping and the VCS
testbench. Configure the site inputs for each analysis before dispatching the job.
