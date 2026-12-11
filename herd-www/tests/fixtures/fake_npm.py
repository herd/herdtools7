"""Stand in for npm in simulator tests without installing dependencies."""

import json
import os
from pathlib import Path
import shutil
import sys


args = sys.argv[1:]
with open(os.environ["SIMULATOR_NPM_LOG"], "a") as log:
    log.write(json.dumps({"args": args, "cwd": str(Path.cwd())}) + "\n")

if os.environ.get("SIMULATOR_FAIL_NPM") in args:
    sys.exit(9)
if args[:2] == ["run", "build"]:
    if args == ["run", "build"]:
        output = Path("dist")
    elif len(args) == 5 and args[2:4] == ["--", "--outDir"]:
        output = Path(args[4])
    else:
        sys.exit(f"Unexpected npm command: {args}")
    if output.exists():
        shutil.rmtree(output)
    shutil.copytree("public", output)
    if os.environ.get("SIMULATOR_SKIP_INDEX") != "1":
        (output / "index.html").write_text("<html>built</html>")
elif args != ["ci", "--no-audit", "--no-fund"]:
    sys.exit(f"Unexpected npm command: {args}")
