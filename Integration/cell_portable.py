"""Build-free execution of signed native cells via Linen's CLI, HTTP and DAG."""

import argparse
import hashlib
import json
from pathlib import Path
import subprocess
import warnings
import zipfile
import tempfile
import urllib.request
import os
import select


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("binary", type=Path, help="compiled linen executable")
    parser.add_argument("--output", type=Path, help="retain the public fixture packages and plan in a new directory")
    options = parser.parse_args()
    binary = options.binary.resolve(strict=True)
    compiler = binary.with_name("cell-integration")
    worker = binary.with_name("cell-unary-fixture")
    with tempfile.TemporaryDirectory(prefix="linen-portable-") as temporary:
        root = Path(temporary)
        gnupg = root / "keys"
        if options.output:
            root = options.output.resolve()
            root.mkdir()
        gnupg.mkdir(mode=0o700)
        env = dict(os.environ, GNUPGHOME=str(gnupg))

        def run(*args, input=None, check=True):
            return subprocess.run(args, input=input, env=env, text=True, capture_output=True,
                                  check=check, timeout=30)

        def write(name, value):
            path = root / name
            path.write_text(json.dumps(value))
            return path

        try:
            run("gpg", "--batch", "--passphrase", "", "--quick-generate-key",
                "Portable cell fixture <fixture@cell.example>", "ed25519", "sign", "1d")
            listing = run("gpg", "--batch", "--with-colons", "--list-secret-keys").stdout
            fingerprint = next(line.split(":")[9] for line in listing.splitlines()
                               if line.startswith("fpr:"))
            keyring = root / "compiler.gpg"
            with keyring.open("wb") as public:
                subprocess.run(["gpg", "--batch", "--export", fingerprint], env=env,
                               check=True, stdout=public, timeout=30)
            selections = []
            for version in ("1.0.0", "1.1.0"):
                location = root / version
                pin = run(compiler, "publish-unary", location, worker, fingerprint, version).stdout.strip()
                manifest = json.loads((location / "manifest.json").read_text())
                selections.append(dict(location=str(location), pin=pin, runtime=manifest["runtime"]))
            selection = write("increment.json", selections[0])
            upgraded = write("increment-new.json", selections[1])

            def cell(command, *args, **kwargs):
                return run(binary, "cell", command, keyring, *args, **kwargs)

            assert [v["manifest"]["release"]["version"] for v in
                    json.loads(cell("inspect", selection, upgraded).stdout)] == ["1.0.0", "1.1.0"]
            assert len(json.loads(cell("verify", selection, upgraded).stdout)) == 2
            records = json.loads(cell("records", selection).stdout)
            assert records["contract"]["signature"] == "Nat → Nat"
            assert "def main" in records["intent"]["source"]
            intent = Path(selections[0]["location"]) / "intent.json"
            saved = intent.read_bytes()
            intent.write_text("{}")
            assert "does not match the manifest" in cell("records", selection, check=False).stderr
            intent.write_bytes(saved)

            archive = root / "increment.cell"
            cell("pack", selection, archive)
            archived = dict(selections[0], location=str(archive))
            archive_selection = write("increment-archive.json", archived)
            assert cell("pack", selection, archive, check=False).returncode
            assert cell("verify", archive_selection).returncode == 0
            assert json.loads(cell("records", archive_selection).stdout) == records
            assert cell("run", archive_selection, input="41\n").stdout == "42\n"
            unpacked = root / "unpacked"
            cell("unpack", archive_selection, unpacked)
            package_dir = Path(selections[0]["location"])
            assert {p.name for p in unpacked.iterdir()} == {p.name for p in package_dir.iterdir()}
            assert all(p.read_bytes() == (package_dir / p.name).read_bytes() for p in unpacked.iterdir())
            assert cell("unpack", archive_selection, unpacked, check=False).returncode

            invalid_archive = root / "invalid.cell"
            invalid_selection = write("invalid-archive.json", dict(archived, location=str(invalid_archive)))
            for invalid_name in ("../outside", "worker"):
                with zipfile.ZipFile(invalid_archive, "w") as malformed:
                    for member in package_dir.iterdir():
                        malformed.write(member, member.name)
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore", UserWarning)
                        malformed.writestr(invalid_name, b"unexpected member")
                refused = root / "refused"
                assert cell("unpack", invalid_selection, refused, check=False).returncode
                assert not refused.exists()
                assert not (root / "outside").exists()

            # Corrupt only the stored worker. The manifest and records are still directly readable.
            with zipfile.ZipFile(invalid_archive, "w") as malformed:
                for member in package_dir.iterdir():
                    malformed.write(member, member.name)
                worker_offset = malformed.getinfo("worker").header_offset + 30 + len("worker")
            with invalid_archive.open("r+b") as handle:
                handle.seek(worker_offset)
                byte = handle.read(1)
                handle.seek(worker_offset)
                handle.write(bytes([byte[0] ^ 1]))
            assert cell("inspect", invalid_selection).returncode == 0
            assert cell("records", invalid_selection).returncode == 0
            assert cell("verify", invalid_selection, check=False).returncode

            first = cell("run", selection, input="40\n").stdout
            assert cell("run", upgraded, input=first).stdout == "42\n"
            assert cell("run", selection, input='"bad input"\n', check=False).returncode
            req = dict(jsonrpc="2.0", method="call", id=7, params=[41])
            assert json.loads(cell("rpc", selection, input=json.dumps(req) + "\n").stdout)["result"] == 42

            topology = dict(format="linen.reactive.graph/1", functions=["inc"], nodes=[
                dict(label="input", op="subject"),
                dict(label="first", op="map", function="inc", args=["input"]),
                dict(label="second", op="map", function="inc", args=["first"])])
            events = write("events.json", [dict(subject="input", time=0, value=40),
                                            dict(subject="input", time=1, value=2**60)])
            for package in [*selections, archived]:
                plan = write("plan.json", dict(graph=topology, placements=[dict(label="inc", package=package)]))
                trace = json.loads(cell("graph", plan, events).stdout)
                assert [v["next"] for v in trace["nodes"][-1]["events"]] == [42, 2**60 + 2]

            chosen = selections[0]
            manifest = json.loads((Path(chosen["location"]) / "manifest.json").read_text())
            lock = dict(version=1, packages=[dict(pin=chosen["pin"], release=manifest["release"])])
            lock_pin = hashlib.sha256(json.dumps(lock, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
            query = dict(name="math.increment", version="1.0.0", runtime=chosen["runtime"],
                         contract=manifest["revision"]["contractSha256"],
                         policy=manifest["revision"]["constraintsSha256"])
            closure = dict(lock=lock, pin=lock_pin, roots=[query], packages=[chosen])
            locked = write("locked-plan.json", dict(graph=topology, closure=closure,
                                                    placements=[dict(label="inc", release="math.increment")]))
            assert json.loads(cell("graph", locked, events).stdout)["nodes"][-1]["events"][0]["next"] == 42
            closure["pin"] = "0" * 64
            invalid = write("invalid-plan.json", dict(graph=topology, closure=closure,
                                                     placements=[dict(label="inc", release="math.increment")]))
            assert "lock differs" in cell("graph", invalid, events, check=False).stderr

            with subprocess.Popen([binary, "cell", "serve", keyring, archive_selection, "0"], env=env,
                                  stdout=subprocess.DEVNULL, stderr=subprocess.PIPE, text=True) as server:
                try:
                    assert select.select([server.stderr], [], [], 10)[0], "HTTP server did not start"
                    line = server.stderr.readline()
                    assert line.startswith("linen cell listening on "), line
                    base = "http://" + line.strip().rsplit(" ", 1)[1]
                    def http(path, value):
                        request = urllib.request.Request(base + path, json.dumps(value).encode(),
                                                         {"Content-Type": "application/json"})
                        with urllib.request.urlopen(request, timeout=5) as response:
                            return json.load(response)
                    assert http("/invoke", [41]) == 42
                    envelope = dict(version=1, pin=selections[0]["pin"])
                    assert http("/call", dict(req, params=[envelope, 41]))["result"] == dict(cell=envelope, value=42)
                    assert "error" in http("/call", dict(req, params=[dict(envelope, pin="0" * 64), 41]))
                finally:
                    server.terminate()
                    server.wait(timeout=5)
            print("PASS: signed .cell archives, metadata and tamper rejection, JSON pipes, JSON-RPC, HTTP and precompiled DAG replay")
            if options.output:
                print(f"Signed demo packages and graph: {root}")
        finally:
            run("gpgconf", "--kill", "gpg-agent", check=False)


if __name__ == "__main__":
    main()
