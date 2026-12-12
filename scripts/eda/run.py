#!/usr/bin/env python3
"""Run a CUTE evaluation in a clean, disposable checkout on the EDA host."""

import argparse
from datetime import timedelta
import fcntl
from hashlib import sha256
import json
import math
import os
from pathlib import Path
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time


SCRIPTS = Path(__file__).resolve().parent
# Use the driver revision of the generator even when evaluating older RTL.
SRAM_GENERATOR = SCRIPTS.parent / "vlsi_mem_gen"
MIN_CLOCK_PERIOD_PS = 333.333
PROGRESS_INTERVAL = 120
TOOLS_TIMEOUT = {"timing": 24 * 3600, "power": 7 * 3600}
NUMBER = r"[-+]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][-+]?\d+)?"


GITHUB_SUMMARY_FIELDS = (
    "CUTE commit",
    "Difftest commit",
    "Top",
    "Clock period (ns)",
    "Setup clock uncertainty (ns)",
    "SRAM implementation",
    "Reused synthesis",
    "Setup WNS (ns)",
    "Setup TNS (ns)",
    "Setup violating paths",
    "Logic area excluding SRAM (library units)",
    "Workload",
    "Analysis window (ns)",
    "Nets annotated from FSDB (%)",
)
GITHUB_POWER_FIELD = re.compile(
    rf"(?:Total|Dynamic|Leakage) power \((?:(?:{NUMBER}[ \t]*)?[fpnumkMGT]?W|report units)\)"
)


def git(checkout, *args):
    return subprocess.check_output(["git", "-C", checkout, *args], text=True).strip()


def require_tool(tool):
    if shutil.which(tool) is None:
        raise FileNotFoundError(f"{tool} is not on PATH. Configure it for the EDA runner account.")


def eda_tool_env(env):
    # Let EDA tools reach the site license servers directly.
    clean = {key: value for key, value in env.items()
             if not key.startswith("PROXYCHAINS_")}
    if "LD_PRELOAD" in clean:
        libraries = re.split(r"[:\s]+", clean.pop("LD_PRELOAD").strip())
        libraries = [lib for lib in libraries
                     if lib and not Path(lib).name.startswith("libproxychains")]
        if libraries:
            clean["LD_PRELOAD"] = ":".join(libraries)
    return clean


def session_cpu_seconds(session_id):
    ticks = 0
    for stat in Path("/proc").glob("[0-9]*/stat"):
        try:
            fields = stat.read_bytes().rsplit(b")", 1)[1].split()
        except OSError:
            continue
        # Sum user and system time, including children already reaped.
        if int(fields[3]) == session_id:
            ticks += sum(int(value) for value in fields[11:15])
    return ticks / os.sysconf("SC_CLK_TCK")


def run_command(command, cwd, log, timeout, env):
    print(f"Starting {log.stem}", flush=True)
    with log.open("wb") as output:
        with subprocess.Popen(
            command, cwd=cwd, env=env, stdout=output,
            stderr=subprocess.STDOUT, start_new_session=True,
        ) as process:
            started = time.monotonic()
            deadline = started + timeout
            last_cpu = 0.0
            try:
                while True:
                    remaining = deadline - time.monotonic()
                    try:
                        status = process.wait(timeout=min(PROGRESS_INTERVAL, remaining))
                        break
                    except subprocess.TimeoutExpired:
                        now = time.monotonic()
                        if now >= deadline:
                            raise subprocess.TimeoutExpired(command, timeout) from None

                    cpu = max(last_cpu, session_cpu_seconds(process.pid))
                    elapsed = timedelta(seconds=int(now - started))
                    meta = os.fstat(output.fileno())
                    log_state = "no tool output yet"
                    if meta.st_size:
                        log_age = timedelta(seconds=max(0, int(time.time() - meta.st_mtime)))
                        log_state = f"last log write {log_age} ago"
                    print(
                        f"{log.stem} running: elapsed {elapsed}, "
                        f"CPU +{cpu - last_cpu:.1f}s since last update, {log_state}",
                        flush=True,
                    )
                    last_cpu = cpu
            except (subprocess.TimeoutExpired, KeyboardInterrupt):
                os.killpg(process.pid, signal.SIGKILL)
                raise
            if status:
                raise subprocess.CalledProcessError(status, command)
    print(f"Finished {log.stem}", flush=True)


def require_files(directory, names):
    for name in names:
        path = directory / name
        if not path.is_file() or path.stat().st_size == 0:
            raise ValueError(f"Missing or empty evaluation output: {path}")


def timing_metrics(directory):
    report = (directory / "report_qor.rpt").read_text()
    setup = re.search(
        rf"Design\s+WNS:\s*({NUMBER})\s+TNS:\s*({NUMBER})\s+"
        rf"Number of Violating Paths:\s*(\d+)\b", report,
    )
    area = re.search(rf"Design Area:\s*({NUMBER})", report)
    if not setup or not area:
        raise ValueError("DC QoR report is missing the design timing or area summary")
    return {
        "Setup WNS (ns)": -abs(float(setup[1])) if float(setup[1]) else 0,
        "Setup TNS (ns)": -abs(float(setup[2])) if float(setup[2]) else 0,
        "Setup violating paths": int(setup[3]),
        "Logic area excluding SRAM (library units)": float(area[1]),
    }


def power_metrics(directory):
    report = (directory / "report_power.rpt").read_text()
    powers = {}
    for name in ("Net Switching Power", "Cell Internal Power", "Cell Leakage Power", "Total Power"):
        match = re.search(rf"^\s*{name}\s*=\s*({NUMBER})", report, re.MULTILINE)
        if not match:
            raise ValueError(f"PrimeTime report is missing {name}")
        powers[name] = float(match[1])
    units = (directory / "report_units.rpt").read_text()
    unit = re.search(r"^[ \t]*Power(?:[ \t]+Units?)?[ \t]*[:=][ \t]*(\S[^\r\n]*)", units, re.MULTILINE)
    suffix = f" ({unit[1].rstrip()})" if unit else " (report units)"
    activity = (directory / "report_switching_activity.rpt").read_text()
    coverage = re.search(r"^[ \t]*Nets[ \t]+(\d+)\(\s*(\d+(?:\.\d+)?)%\)", activity, re.MULTILINE)
    if not coverage or int(coverage[1]) == 0:
        raise ValueError("PrimeTime reported no FSDB-annotated nets")
    return {
        "Total power" + suffix: powers["Total Power"],
        "Dynamic power" + suffix: powers["Net Switching Power"] + powers["Cell Internal Power"],
        "Leakage power" + suffix: powers["Cell Leakage Power"],
        "Nets annotated from FSDB (%)": float(coverage[2]),
    }


def write_blackbox_filelist(checkout, filelist, results, env):
    build = (checkout / "build").resolve()
    blackboxes = results / "sram-blackboxes.v"
    run_command(
        [sys.executable, SRAM_GENERATOR, build / "TestTop.sv.conf", "--blackbox", "-o", blackboxes],
        checkout, results / "blackbox-srams.log", 300, env,
    )
    generated = blackboxes.read_text()
    empty_module = re.compile(
        r"\bmodule\s+([A-Za-z_][A-Za-z0-9_$]*)\s*\([^()]*\);\s*endmodule\b"
    )
    names = empty_module.findall(generated)
    if not names or len(names) != len(set(names)) or empty_module.sub("", generated).strip():
        raise ValueError("Expected unique SRAM modules with empty bodies")

    behavioral_models = {(build / f"{name}.v").resolve() for name in names}
    sources = []
    for line in (build / "filelist.f").read_text().splitlines():
        name = line.strip()
        if not name:
            continue
        source = (build / name).resolve()
        if source in behavioral_models:
            continue
        if build not in source.parents or not source.is_file():
            raise ValueError(f"Generated RTL source is missing or outside build: {name}")
        sources.append(source)
    if not sources:
        raise ValueError("The generated TestTop source list is empty")
    sources.append(blackboxes)
    filelist.write_text("".join(f"{path}\n" for path in sources))


def synthesize(checkout, difftest, profile_dir, netlist, results, env):
    top = env["CUTE_EDA_TOP"]
    outputs = (f"{top}.syn.v", f"{top}.sdc", "report_qor.rpt", "report_setup.rpt", "report_hold.rpt", "report_area.rpt")
    if netlist.exists():
        require_files(netlist, outputs)
        print("Reusing cached synthesis", flush=True)
        return True

    require_tool("dc_shell")
    (checkout / "difftest").symlink_to(difftest, target_is_directory=True)
    with tempfile.TemporaryDirectory(prefix=".synth-", dir=netlist.parent) as scratch:
        dc_work = Path(scratch) / "dc"
        dc_work.mkdir()
        run_command(["make", "init"], checkout, results / "init.log", 3600, env)
        use_blackboxes = env["CUTE_EDA_SRAM_MODE"] == "blackbox"
        elaborate = ["make", "gen-test-top"]
        if use_blackboxes:
            elaborate.append("MEM_GEN_SEP=true")
        run_command(elaborate, checkout, results / "elaborate.log", 3600, env)
        require_files(checkout / "build", (f"{top}.sv", "filelist.f"))
        filelist = dc_work / "rtl.f"
        tool_env = eda_tool_env(env)
        if use_blackboxes:
            write_blackbox_filelist(checkout, filelist, results, env)
        else:
            run_command(
                [profile_dir / "prepare-rtl", checkout / "build", filelist],
                dc_work, results / "prepare-rtl.log", 3600, tool_env,
            )
        require_files(dc_work, ("rtl.f",))
        run_command(
            ["dc_shell", "-f", SCRIPTS / "timing.tcl"], dc_work,
            results / "dc.log", TOOLS_TIMEOUT["timing"],
            dict(tool_env, CUTE_EDA_FILELIST=str(filelist)),
        )
        require_files(dc_work, outputs)
        timing_metrics(dc_work)
        dc_work.rename(netlist)

    return False


def power(netlist, profile_dir, results, env):
    env = eda_tool_env(env)
    run_command(
        [profile_dir / "simulate", netlist / "TestTop.syn.v", results, "int8-mma"],
        results, results / "vcs.log", 7 * 3600, env,
    )
    require_files(results, ("activity.fsdb", "window.json"))
    window = json.loads((results / "window.json").read_text())
    begin, end = window["begin_ns"], window["end_ns"]
    scope = window["scope"]
    if not (
        type(begin) in (int, float) and type(end) in (int, float)
        and math.isfinite(end) and 0 <= begin < end
        and isinstance(scope, str) and re.fullmatch(r"[A-Za-z0-9_./\[\]-]+", scope)
    ):
        raise ValueError("Invalid FSDB hierarchy or analysis window")
    run_command(
        ["pt_shell", "-f", SCRIPTS / "power.tcl"], results, results / "pt.log", TOOLS_TIMEOUT["power"],
        dict(
            env, CUTE_EDA_NETLIST=str(netlist / "TestTop.syn.v"), CUTE_EDA_SDC=str(netlist / "TestTop.sdc"),
            CUTE_EDA_FSDB=str(results / "activity.fsdb"), CUTE_EDA_WAVE_SCOPE=scope,
            CUTE_EDA_WAVE_BEGIN=str(begin), CUTE_EDA_WAVE_END=str(end),
        ),
    )
    require_files(results, ("report_power.rpt", "report_switching_activity.rpt", "report_units.rpt"))
    return {
        "Workload": "int8-mma",
        "Analysis window (ns)": f"{begin}–{end}",
        **power_metrics(results),
    }


def make_group_readable(directory):
    subprocess.run(["chmod", "-R", "g+rX", directory], check=True)


def evaluate(
    analysis, checkout, profile_dir, cache, results, *,
    difftest_checkout=None, clock_period_ps=None, setup_uncertainty_ps=None, group_readable=False,
):
    if clock_period_ps is not None and (
        analysis != "timing" or not math.isfinite(clock_period_ps) or clock_period_ps < MIN_CLOCK_PERIOD_PS
    ):
        raise ValueError(
            f"--clock-period-ps requires timing and a finite period of at least {MIN_CLOCK_PERIOD_PS:g} ps"
        )
    if setup_uncertainty_ps is not None and (
        analysis != "timing" or not math.isfinite(setup_uncertainty_ps) or setup_uncertainty_ps < 0
    ):
        raise ValueError("--setup-uncertainty-ps requires timing and a finite nonnegative value")
    if setup_uncertainty_ps is None and clock_period_ps is not None:
        setup_uncertainty_ps = 100

    revision = git(checkout, "rev-parse", "HEAD")
    if git(checkout, "status", "--porcelain", "--untracked-files=no"):
        raise ValueError("The CUTE checkout has tracked changes")

    profile_file = profile_dir / "profile.json"
    profile = json.loads(profile_file.read_text())
    clock = profile["clock_ns"] if clock_period_ps is None else clock_period_ps / 1000
    if type(clock) not in (int, float) or not math.isfinite(clock) or clock <= 0:
        raise ValueError("profile.json clock_ns must be positive")
    setup_uncertainty = None if setup_uncertainty_ps is None else setup_uncertainty_ps / 1000
    for field in ("id", "corner", "toolset_id"):
        if not isinstance(profile[field], str) or not re.fullmatch(r"[A-Za-z0-9_.-]+", profile[field]):
            raise ValueError(f"Invalid profile field {field}")

    difftest = (difftest_checkout or Path(profile["difftest_checkout"])).resolve()
    difftest_sha = git(difftest, "rev-parse", "HEAD")
    if git(difftest, "status", "--porcelain", "--untracked-files=all"):
        raise ValueError("The difftest checkout must be clean")

    if analysis == "power":
        require_tool("pt_shell")
    top = "CUTEV2Top" if analysis == "timing" else "TestTop"
    sram_mode = "blackbox" if analysis == "timing" else "macro"
    github_commands = {"GH_TOKEN", "GITHUB_TOKEN", "GITHUB_ENV", "GITHUB_OUTPUT",
                       "GITHUB_PATH", "GITHUB_STATE", "GITHUB_STEP_SUMMARY"}
    env = {key: value for key, value in os.environ.items() if key not in github_commands}
    env.update(
        CUTE_EDA_TOP=top, CUTE_EDA_CLOCK_NS=str(clock), CUTE_EDA_CORNER=profile["corner"],
        CUTE_EDA_SETUP_UNCERTAINTY_NS="" if setup_uncertainty is None else str(setup_uncertainty),
        CUTE_EDA_LIBRARIES=str(profile_dir / "libraries.tcl"),
        CUTE_EDA_CONSTRAINTS=str(profile_dir / "constraints.tcl"),
        CUTE_EDA_SRAM_MODE=sram_mode,
    )
    inputs = [profile_file, profile_dir / "libraries.tcl", profile_dir / "constraints.tcl",
              SCRIPTS / "timing.tcl", SCRIPTS / "run.py"]
    if sram_mode == "blackbox":
        inputs.append(SRAM_GENERATOR)
    else:
        sram_libraries = profile_dir / "power_libraries.tcl"
        env["CUTE_EDA_SRAM_LIBRARIES"] = str(sram_libraries)
        inputs.extend((profile_dir / "prepare-rtl", sram_libraries))
    fingerprint = sha256(
        f"{revision}\n{difftest_sha}\n{profile_dir}\n{sram_mode}\n{clock}\n{setup_uncertainty}\n".encode()
    )
    for item in inputs:
        fingerprint.update(sha256(item.read_bytes()).digest())
    key = fingerprint.hexdigest()

    cache.mkdir(parents=True, exist_ok=True)
    results.mkdir(parents=True)
    netlist = cache / key
    with (cache / f"{key}.lock").open("a") as lock:
        fcntl.flock(lock, fcntl.LOCK_EX)
        reused = synthesize(checkout, difftest, profile_dir, netlist, results, env)
        if group_readable:
            make_group_readable(netlist)
    summary = {
        "CUTE commit": revision, "Difftest commit": difftest_sha, "Top": top,
        "Profile": profile["id"], "Tool and library bundle": profile["toolset_id"],
        "Clock period (ns)": clock, "Corner": profile["corner"],
        "SRAM implementation": (
            "empty black boxes, SRAM area excluded" if analysis == "timing"
            else "site-provided SRAM macro mapping"
        ),
        "Reused synthesis": "yes" if reused else "no",
    }
    if setup_uncertainty is not None:
        summary["Setup clock uncertainty (ns)"] = setup_uncertainty
    if analysis == "power":
        summary.update(power(netlist, profile_dir, results, env))
    else:
        summary.update(timing_metrics(netlist))
    (results / "netlist-cache-key").write_text(key + "\n")
    (results / "summary.json").write_text(json.dumps(summary, indent=2, allow_nan=False) + "\n")
    if group_readable:
        make_group_readable(results)
    return summary


def write_github_summary(path, summary):
    # The runner report can contain site metadata. Only publish approved fields.
    with path.open("a", encoding="utf-8") as output:
        output.write("## CUTE EDA evaluation\n\n")
        for name, value in summary.items():
            if name in GITHUB_SUMMARY_FIELDS or GITHUB_POWER_FIELD.fullmatch(name):
                output.write(f"- **{name}** · {value}\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("analysis", choices=("timing", "power"))
    for argument in ("checkout", "profile", "cache", "results"):
        parser.add_argument(argument, type=lambda value: Path(value).resolve())
    parser.add_argument("--difftest-checkout", type=Path, help="use this difftest checkout instead of the profile path")
    parser.add_argument(
        "--clock-period-ps", type=float,
        help=f"override the timing clock period ({MIN_CLOCK_PERIOD_PS:g} ps or longer)",
    )
    parser.add_argument("--setup-uncertainty-ps", type=float, help="override setup clock uncertainty for timing")
    parser.add_argument("--github-summary", type=Path, help="append the evaluation summary as Markdown")
    parser.add_argument("--group-readable", action="store_true", help="share results with the runner group")
    args = parser.parse_args()
    os.umask(0o027 if args.group_readable else 0o077)
    summary = evaluate(
        args.analysis, args.checkout, args.profile, args.cache, args.results,
        difftest_checkout=args.difftest_checkout,
        clock_period_ps=args.clock_period_ps, setup_uncertainty_ps=args.setup_uncertainty_ps,
        group_readable=args.group_readable,
    )
    if args.github_summary is not None:
        write_github_summary(args.github_summary, summary)


if __name__ == "__main__":
    main()
