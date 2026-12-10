"""Build-free execution of signed native cells via Linen's CLI, HTTP and DAG."""

import argparse
import hashlib
import json
from pathlib import Path
import shutil
import subprocess
import warnings
import zipfile
import tempfile
import tomllib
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

        def run(*args, input=None, check=True, cwd=None, timeout=30):
            return subprocess.run(args, input=input, env=env, text=True, capture_output=True,
                                  check=check, cwd=cwd, timeout=timeout)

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

            def pack(archive, *inputs, **kwargs):
                return cell("pack", fingerprint, archive, *inputs, **kwargs)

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
            pack(archive, selection)
            archived = dict(selections[0], location=str(archive))
            archive_selection = write("increment-archive.json", archived)
            assert pack(archive, selection, check=False).returncode
            assert cell("verify", archive_selection).returncode == 0
            assert json.loads(cell("records", archive_selection).stdout) == records
            assert cell("run", archive_selection, input="41\n").stdout == "42\n"
            assert cell("exec", archive_selection, "[41]").stdout == "42\n"
            unpacked = root / "unpacked"
            cell("unpack", archive_selection, unpacked)
            package_dir = Path(selections[0]["location"])
            assert (unpacked / "workers" / "0").read_bytes() == (package_dir / "worker").read_bytes()
            assert not (unpacked / "source").exists()
            for name in ("intent.json", "contract.json", "constraints.json", "system-spec.lean"):
                assert (unpacked / name).read_bytes() == (package_dir / name).read_bytes()
            assert cell("unpack", archive_selection, unpacked, check=False).returncode

            project = root / "project"
            files = {
                "lean-toolchain": Path("lean-toolchain").read_bytes(),
                "lakefile.toml": b'name = "increment"\n',
                "Cell/Implementation.lean": b"def increment (n : Nat) : Nat := n + 1\n",
                "Cell/data.bin": b"\x00\xff\n",
            }
            for name, content in {**files, ".git/config": b"local", ".lake/build/cache": b"local"}.items():
                path = project / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(content)
            repo = Path(__file__).resolve().parent.parent
            run("lake", "build", "--wfail", "CellNativeFixture:static", cwd=repo, timeout=120)
            shim = root / "cell_native.o"
            lean_prefix = Path(run("lean", "--print-prefix", cwd=repo).stdout.strip())
            run("cc", "-fPIC", "-I", lean_prefix / "include", "-c", repo / "Integration" / "cell_native.c",
                "-o", shim, cwd=repo)
            lib = root / "libfixture.a"
            shutil.copyfile(repo / ".lake" / "build" / "lib" / "liblinen_CellNativeFixture.a", lib)
            run("ar", "rcs", lib, shim)
            targets = []
            for name, target in (("primary", "-"), ("secondary", "test-other-target")):
                location = root / name
                if target == "-":
                    pin = run(compiler, "publish-linkable-unary", location, worker, fingerprint,
                              "2.0.0", project, lib).stdout.strip()
                else:
                    pin = run(compiler, "publish-unary", location, worker, fingerprint,
                              "2.0.0", target, project).stdout.strip()
                manifest = json.loads((location / "manifest.json").read_text())
                targets.append(dict(location=str(location), pin=pin, runtime=manifest["runtime"]))
            inputs = [write(f"target-{i}.json", item) for i, item in enumerate(targets)]
            release_archive = root / "increment-release.cell"
            assert pack(release_archive, inputs[0], inputs[0], check=False).returncode
            assert pack(release_archive, inputs[0], upgraded, check=False).returncode
            pack(release_archive, *inputs)
            extracted = root / "release-tree"
            release_selections = [write(f"release-target-{i}.json", dict(item, location=str(release_archive)))
                                  for i, item in enumerate(targets)]
            assert cell("run", release_selections[0], input="41\n").stdout == "42\n"
            assert cell("run", release_selections[1], check=False).returncode
            assert len(json.loads(cell("verify", *release_selections).stdout)) == 2
            cell("unpack", release_selections[1], extracted)
            with (extracted / "manifest.toml").open("rb") as stream:
                manifest = tomllib.load(stream)
            assert manifest["version"] == "2.0.0"
            assert manifest["dependencies"] == []
            assert [item["worker"] for item in manifest["targets"]] == ["workers/0", "workers/1"]
            assert manifest["targets"][0]["library"]["path"] == "lib/0.a"
            assert (extracted / "lib" / "0.a").read_bytes() == lib.read_bytes()
            restored = extracted / "source"
            assert {str(p.relative_to(restored)): p.read_bytes()
                    for p in restored.rglob("*") if p.is_file()} == files
            signed_source = Path(targets[0]["location"]) / "source" / "Cell" / "data.bin"
            signed_source.write_bytes(b"edited")
            assert "does not match the manifest" in pack(root / "bad-source.cell", *inputs, check=False).stderr
            signed_source.write_bytes(files["Cell/data.bin"])
            wrong_source = root / "altered-source.cell"
            with zipfile.ZipFile(release_archive) as original, zipfile.ZipFile(wrong_source, "w") as changed:
                for member in original.namelist():
                    changed.writestr(member, b"wrong source" if member == "source.bundle" else original.read(member))
            changed_selection = write("altered-source.json", dict(targets[0], location=str(wrong_source)))
            assert cell("inspect", changed_selection).returncode == 0
            assert cell("run", changed_selection, input="41\n").stdout == "42\n"
            assert "does not match the manifest" in cell("verify", changed_selection, check=False).stderr
            assert cell("unpack", changed_selection, root / "altered-tree", check=False).returncode
            assert not (root / "altered-tree").exists()

            client = root / "consumer"
            client.mkdir()
            binding = client / "Linked"
            contract = manifest["files"]["contract"]
            assert cell("link", release_selections[0], "0" * 64, binding, check=False).returncode
            assert cell("link", archive_selection, contract, binding, check=False).returncode
            cell("link", release_selections[0], contract, binding)
            assert (binding / "libcell.a").read_bytes() == lib.read_bytes()
            (client / "lean-toolchain").write_bytes(files["lean-toolchain"])
            (client / "lakefile.lean").write_text(f"""
import Lake
open Lake DSL
package consumer
require linen from {json.dumps(str(repo))}

input_file cellNative where
  path := "Linked/libcell.a"

lean_lib Linked where
  roots := #[`Linked.Binding]
  moreLinkObjs := #[`@/cellNative]

@[default_target]
lean_exe consumer where
  root := `Main
""")
            (client / "Main.lean").write_text("""
import Linked.Binding

open System.Cell
open CellLink.linen_cell_fixture_increment (interface)

abbrev unary : Signature := ⟨Nat, fun _ => Nat, []⟩

def checked (value : Except String α) : IO α :=
  IO.ofExcept (value.mapError IO.userError)

def fixtureCodecs : Codecs unary :=
  let contract := (Digest.check interface.contract).toOption.get (by native_decide)
  let codec := (Digest.check interface.codec).toOption.get (by native_decide)
  Codecs.ofJson ⟨contract⟩ ⟨codec⟩ (.one Nat)

def fixture := CellLink.linen_cell_fixture_increment.link fixtureCodecs

def main (args : List String) : IO Unit := do
  unless (← fixture.call 41).toOption == some 42 do
    throw (IO.userError "linked library returned the wrong answer")
  if let [selection, keyring] := args then
    let text ← IO.FS.readFile ⟨selection⟩
    let target : PackageRef ← checked (Lean.Json.parse text >>= Lean.fromJson?)
    let wrong ← checked (Digest.check (String.ofList (List.replicate 64 '0')))
    let result ← (target.openTyped ⟨keyring⟩ { fixtureCodecs with contract := ⟨wrong⟩ }).toBaseIO
    if result.isOk then throw (IO.userError "incompatible contract was loaded")
    let loaded ← target.openTyped ⟨keyring⟩ fixtureCodecs
    unless (← loaded.run (Local.call (sig := unary) 41)).toOption == some 42 do
      throw (IO.userError "dynamically loaded Cell returned the wrong answer")
""")
            built = run("lake", "build", "--wfail", cwd=client, check=False, timeout=150)
            assert built.returncode == 0, built.stdout + built.stderr
            consumer = client / ".lake" / "build" / "bin" / "consumer"
            run(consumer, release_selections[0], keyring)
            moved = release_archive.with_suffix(".offline")
            release_archive.rename(moved)
            run(consumer)
            moved.rename(release_archive)

            altered_library = root / "altered-library.cell"
            with zipfile.ZipFile(release_archive) as original, zipfile.ZipFile(altered_library, "w") as changed:
                for member in original.namelist():
                    content = original.read(member)
                    if member == "lib/0.a":
                        content = content[:-1] + bytes([content[-1] ^ 1])
                    changed.writestr(member, content)
            altered_selection = write("altered-library.json", dict(targets[0], location=str(altered_library)))
            refused_link = client / "Refused"
            result = cell("link", altered_selection, contract, refused_link, check=False)
            assert "static library does not match" in result.stderr
            assert not refused_link.exists()
            assert cell("exec", altered_selection, "[41]").stdout == "42\n"

            invalid_archive = root / "invalid.cell"
            invalid_selection = write("invalid-archive.json", dict(archived, location=str(invalid_archive)))
            for invalid_name in ("../outside", "workers/0", "worker"):
                with zipfile.ZipFile(archive) as original, zipfile.ZipFile(invalid_archive, "w") as malformed:
                    for member in original.namelist():
                        malformed.writestr(member, original.read(member))
                    with warnings.catch_warnings():
                        warnings.simplefilter("ignore", UserWarning)
                        malformed.writestr(invalid_name, b"unexpected member")
                refused = root / "refused"
                assert cell("unpack", invalid_selection, refused, check=False).returncode
                assert not refused.exists()
                assert not (root / "outside").exists()

            # Corrupt only the stored worker. The manifest and records are still directly readable.
            with zipfile.ZipFile(archive) as original, zipfile.ZipFile(invalid_archive, "w") as malformed:
                for member in original.namelist():
                    malformed.writestr(member, original.read(member))
                worker_offset = malformed.getinfo("workers/0").header_offset + 30 + len("workers/0")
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

            dependent_dir = root / "dependent"
            dependent_pin = run(compiler, "publish-dependent-unary", dependent_dir, worker,
                                fingerprint).stdout.strip()
            dependent_manifest = json.loads((dependent_dir / "manifest.json").read_text())
            dependent = dict(location=str(dependent_dir), pin=dependent_pin,
                             runtime=dependent_manifest["runtime"])
            dependent_input = write("dependent-input.json", dependent)
            dependent_archive = root / "dependent.cell"
            pack(dependent_archive, dependent_input)
            dependent["location"] = str(dependent_archive)
            dependent_selection = write("dependent-archive.json", dependent)
            assert cell("run", dependent_selection, check=False).returncode
            with zipfile.ZipFile(dependent_archive) as zipped:
                release_manifest = tomllib.loads(zipped.read("manifest.toml").decode())
            assert release_manifest["dependencies"][0]["name"] == "math.increment"
            assert release_manifest["dependencies"][0]["version"] == "^1.0.0"
            manifest = json.loads((package_dir / "manifest.json").read_text())
            lock = dict(version=1, packages=[
                dict(pin=archived["pin"], release=manifest["release"]),
                dict(pin=dependent_pin, release=dependent_manifest["release"]),
            ])
            lock_pin = hashlib.sha256(json.dumps(lock, sort_keys=True, separators=(",", ":")).encode()).hexdigest()
            query = dict(name="math.dependent", version="1.0.0", runtime=dependent["runtime"],
                          contract=manifest["revision"]["contractSha256"],
                          policy=manifest["revision"]["constraintsSha256"])
            closure = dict(lock=lock, pin=lock_pin, roots=[query], packages=[archived, dependent])
            locked = write("locked-plan.json", dict(graph=topology, closure=closure,
                                                    placements=[dict(label="inc", release="math.dependent")]))
            assert json.loads(cell("graph", locked, events).stdout)["nodes"][-1]["events"][0]["next"] == 42
            closure["pin"] = "0" * 64
            invalid = write("invalid-plan.json", dict(graph=topology, closure=closure,
                                                     placements=[dict(label="inc", release="math.dependent")]))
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
            print("PASS: signed TOML releases, optional source, native linking, typed runtime loading, CLI, HTTP and graph replay")
            if options.output:
                print(f"Signed demo packages and graph: {root}")
        finally:
            run("gpgconf", "--kill", "gpg-agent", check=False)


if __name__ == "__main__":
    main()
