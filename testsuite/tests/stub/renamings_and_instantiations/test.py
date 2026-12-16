from pathlib import Path
import subprocess

units = ["alias", "pkg_alias", "gen_run_alias", "run_alias", "pkg", "run_inst"]

for options in ([], ["--subunits"]):
    print("gnatstub", *options, flush=True)
    for unit in units:
        result = subprocess.run(["gnatstub", *options, f"{unit}.ads"])
        assert result.returncode == 1
        assert not Path(f"{unit}.adb").exists()
