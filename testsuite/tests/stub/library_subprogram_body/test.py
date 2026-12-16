from pathlib import Path
import subprocess

body = Path("p-run.adb")
original = body.read_bytes()
result = subprocess.run(["gnatstub", "p-run.ads"])
assert result.returncode == 1
assert body.read_bytes() == original

subprocess.run(["gnatstub", "--force", "p-run.ads"], check=True)
assert "raise Program_Error" in body.read_text()
