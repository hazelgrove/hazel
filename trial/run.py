"""Run from the disposable Hazel root with the manifest and a new log directory."""
import json
import multiprocessing
import os
from pathlib import Path
import resource
import subprocess
import sys


def cpu():
    usage = resource.getrusage(resource.RUSAGE_CHILDREN)
    return usage.ru_utime + usage.ru_stime


def run(job):
    number, directory = job
    env = dict(os.environ, QCHECK_SEED="42", HAZEL_TEST_SHARDS="1")
    env.pop("MUTAML_MUTANT", None)
    if isinstance(number, int):
        env["MUTAML_MUTANT"] = f"src/language/statics/Coverage:{number}"
    log = directory / f"{number}.log"
    before = cpu()
    with log.open("w") as out:
        try:
            code = subprocess.run(
                ["bash", "test/run_node.sh", "test", "Pattern Coverage", "-q"],
                env=env, stdout=out, stderr=subprocess.STDOUT, timeout=20
            ).returncode
        except subprocess.TimeoutExpired:
            code = "timeout"
    return number, code, round(cpu() - before, 3)


if __name__ == "__main__":
    manifest, output = map(Path, sys.argv[1:])
    output.mkdir()
    numbers = [m["number"] for m in json.loads(manifest.read_text())]
    with multiprocessing.Pool(4) as pool:
        for result in pool.imap_unordered(run, [(i, output) for i in ["base", "base2"] + numbers]):
            print(*result, flush=True)
