#!/usr/bin/env python3
"""Headless vanilla Minecraft server for ground-truth testing.

Manages a dedicated server (no client, no rendering) in verify/.mcserver/
(git-ignored): downloads the official jar (SHA-1 checked against Mojang's
version manifest), writes a minimal config (tiny flat world, RCON on
localhost, random free ports), installs a test datapack, and talks to the
server over RCON.

The EULA (https://aka.ms/MinecraftEULA) was accepted by the repository
owner, who explicitly authorized writing `eula=true` (2026-12-08).

  python3 verify/server/mcserver.py start      # boot (or reuse) the server
  python3 verify/server/mcserver.py cmd '<command>'
  python3 verify/server/mcserver.py stop

Library use: `with Server() as s: s.cmd("...")`.
"""
import hashlib
import json
import os
import re
import secrets
import shutil
import signal
import socket
import struct
import subprocess
import sys
import time
import urllib.request

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(os.path.dirname(HERE), ".mcserver")
VERSION = os.environ.get("MCVERIFY_MC_VERSION", "26.3")
# Homebrew's openjdk is not on PATH (macOS's /usr/bin/java is then a stub
# that only prints an error); elsewhere take the `java` on PATH.
_BREW_JAVA = "/opt/homebrew/opt/openjdk/bin/java"
JAVA = os.environ.get("MCVERIFY_JAVA") or (
    _BREW_JAVA if os.path.exists(_BREW_JAVA) else "java")
MANIFEST = "https://piston-meta.mojang.com/mc/game/version_manifest_v2.json"
PACK = "mcverify"          # datapack folder name inside the world


def data_pack_format(version: str = VERSION) -> int:
    """The data pack format the server jar declares in its version.json
    (`data_major` from 1.21.9 on, `data` before)."""
    import io
    import zipfile
    with zipfile.ZipFile(ensure_jar(version)) as outer:
        inner = next(n for n in outer.namelist()
                     if n.startswith("META-INF/versions/") and n.endswith(".jar"))
        with zipfile.ZipFile(io.BytesIO(outer.read(inner))) as jar:
            pv = json.loads(jar.read("version.json"))["pack_version"]
    return pv["data_major"] if "data_major" in pv else pv["data"]


# Game rules were renamed to snake_case in 1.21.11 (data format 94). Each
# entry: (new name, old camelCase name); _init_world sends both and keeps
# whichever the running version accepts.
GAMERULES = [
    ("advance_weather", "doWeatherCycle", "false"),
    ("spawn_mobs", "doMobSpawning", "false"),
    ("random_tick_speed", "randomTickSpeed", "0"),
    ("send_command_feedback", "sendCommandFeedback", "false"),
    ("command_block_output", "commandBlockOutput", "false"),
    ("log_admin_commands", "logAdminCommands", "false"),
    ("max_command_sequence_length", "maxCommandChainLength", "2147483647"),
    ("max_command_forks", "maxCommandForkCount", "2147483647"),
]


def _free_port() -> int:
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


def unavailable(version: str = VERSION) -> str | None:
    """Why a server of [version] cannot be started here (no Java, or its jar
    is not downloaded), or None. Downloads nothing."""
    try:
        ok = subprocess.run([JAVA, "-version"], capture_output=True).returncode == 0
    except OSError:
        ok = False
    if not ok:
        return (f"no working Java at '{JAVA}' (install a JDK, or set "
                "MCVERIFY_JAVA=/path/to/java)")
    if not os.path.exists(os.path.join(ROOT, f"server-{version}.jar")):
        return (f"the Minecraft {version} server jar is not in {ROOT}; "
                f"`MCVERIFY_MC_VERSION={version} python3 "
                "verify/server/mcserver.py start` downloads it from Mojang and "
                "starts it (which accepts the Minecraft EULA, "
                "https://aka.ms/MinecraftEULA)")
    return None


def ensure_jar(version: str = VERSION) -> str:
    """Download the server jar once (SHA-1 verified)."""
    path = os.path.join(ROOT, f"server-{version}.jar")
    if os.path.exists(path):
        return path
    os.makedirs(ROOT, exist_ok=True)
    m = json.load(urllib.request.urlopen(MANIFEST))
    v = next(x for x in m["versions"] if x["id"] == version)
    srv = json.load(urllib.request.urlopen(v["url"]))["downloads"]["server"]
    data = urllib.request.urlopen(srv["url"]).read()
    if hashlib.sha1(data).hexdigest() != srv["sha1"]:
        raise RuntimeError("server jar SHA-1 mismatch")
    with open(path + ".part", "wb") as f:
        f.write(data)
    os.replace(path + ".part", path)
    return path


class Rcon:
    """Minimal Source-RCON client (the protocol vanilla implements)."""

    def __init__(self, port: int, password: str):
        self.sock = socket.create_connection(("127.0.0.1", port), timeout=30)
        self.rid = 0
        if self._req(3, password)[0] == -1:
            raise RuntimeError("RCON auth failed")

    def _send(self, kind: int, body: str) -> int:
        self.rid += 1
        payload = struct.pack("<ii", self.rid, kind) + body.encode() + b"\0\0"
        self.sock.sendall(struct.pack("<i", len(payload)) + payload)
        return self.rid

    def _recv(self) -> tuple[int, str]:
        n = struct.unpack("<i", self._read(4))[0]
        data = self._read(n)
        rid, _kind = struct.unpack("<ii", data[:8])
        return rid, data[8:-2].decode("utf-8", "replace")

    def _read(self, n: int) -> bytes:
        buf = b""
        while len(buf) < n:
            chunk = self.sock.recv(n - len(buf))
            if not chunk:
                raise ConnectionError("RCON closed")
            buf += chunk
        return buf

    def _req(self, kind: int, body: str) -> tuple[int, str]:
        self._send(kind, body)
        return self._recv()

    def cmd(self, command: str) -> str:
        """Run one command. Vanilla's RconClient (decompiled 26.3) does a
        SINGLE 1460-byte read per request and drops the connection unless it
        holds exactly one packet, so requests must never be pipelined and a
        command must stay under ~1440 bytes. Responses come in chunks of
        4096 chars; only a full chunk can be followed by more, and only then
        do we send a terminator (an unknown request type, answered with
        "Unknown request …") after the server has finished writing."""
        if len(command.encode()) > 1400:
            raise ValueError("RCON command too long for vanilla's single read")
        rid = self._send(2, command)
        r, text = self._recv()
        parts = [text]
        if len(text) < 4096:
            return text
        end = self._send(0, "")
        while True:
            r, text = self._recv()
            if r == end:
                return "".join(parts)
            if r == rid:
                parts.append(text)

    def close(self):
        self.sock.close()


class Server:
    def __init__(self, version: str = VERSION, heap: str = "1G"):
        self.version = version
        self.heap = heap
        self.dir = os.path.join(ROOT, version)
        self.state_file = os.path.join(self.dir, "mcverify_state.json")
        self.rcon: Rcon | None = None
        self.proc: subprocess.Popen | None = None   # if we started it

    # ---------- setup ----------
    def _configure(self) -> dict:
        os.makedirs(self.dir, exist_ok=True)
        with open(os.path.join(self.dir, "eula.txt"), "w") as f:
            f.write("# Accepted by the repository owner (explicit permission, "
                    "2026-12-08)\neula=true\n")
        state = {"rcon_port": _free_port(), "game_port": _free_port(),
                 "password": secrets.token_hex(16)}
        props = {
            "server-ip": "127.0.0.1",
            "server-port": state["game_port"],
            "enable-rcon": "true",
            "rcon.port": state["rcon_port"],
            "rcon.password": state["password"],
            "broadcast-rcon-to-ops": "false",
            "online-mode": "false",
            "level-name": "world",
            "level-type": "minecraft\\:flat",
            "generate-structures": "false",
            "spawn-protection": "0",
            "view-distance": "2",
            "simulation-distance": "2",
            "max-players": "1",
            "sync-chunk-writes": "false",
            "enable-status": "false",
            "function-permission-level": "4",
            "motd": "mcverify",
            # Vanilla stops ticking an EMPTY server after this many seconds
            # (default 60); with no players ever online, scheduled functions
            # would never run. 0 disables the pause.
            "pause-when-empty-seconds": "0",
        }
        with open(os.path.join(self.dir, "server.properties"), "w") as f:
            for k, v in props.items():
                f.write(f"{k}={v}\n")
        self._write_pack_skeleton()
        with open(self.state_file, "w") as f:
            json.dump(state, f)
        return state

    def pack_dir(self) -> str:
        return os.path.join(self.dir, "world", "datapacks", PACK)

    def function_dir(self) -> str:
        return os.path.join(self.pack_dir(), "data", "mcaml", "function")

    def _write_pack_skeleton(self):
        os.makedirs(self.function_dir(), exist_ok=True)
        fmt = data_pack_format(self.version)
        # Format 82+ (1.21.9+) uses `min_format`/`max_format` and REJECTS
        # `supported_formats` in a pack that only targets 82+; older
        # versions use `pack_format`.
        pack = {"description": "mcverify ground-truth tests"}
        if fmt >= 82:
            pack.update(min_format=fmt, max_format=fmt)
        else:
            pack.update(pack_format=fmt)
        with open(os.path.join(self.pack_dir(), "pack.mcmeta"), "w") as f:
            json.dump({"pack": pack}, f)

    # ---------- lifecycle ----------
    def _pid(self) -> int | None:
        if self.proc is not None and self.proc.poll() is not None:
            return None     # our child, exited (and now reaped)
        try:
            pid = json.load(open(self.state_file)).get("pid")
            if pid:
                os.kill(pid, 0)
                # A server that died without `stop` leaves its pid behind,
                # and the OS may have given it to another process.
                ps = subprocess.run(["ps", "-p", str(pid), "-o", "command="],
                                    capture_output=True, text=True).stdout
                return pid if f"server-{self.version}.jar" in ps else None
        except (OSError, ValueError, FileNotFoundError):
            pass
        return None

    def start(self, timeout: float = 300) -> "Server":
        jar = ensure_jar(self.version)
        if self._pid() is None:
            state = self._configure()
            log = open(os.path.join(self.dir, "stdout.log"), "w")
            t0 = time.time()
            p = subprocess.Popen(
                [JAVA, f"-Xmx{self.heap}", f"-Xms{self.heap}", "-jar", jar, "--nogui"],
                cwd=self.dir, stdin=subprocess.DEVNULL, stdout=log,
                stderr=subprocess.STDOUT, start_new_session=True)
            self.proc = p
            state["pid"] = p.pid
            with open(self.state_file, "w") as f:
                json.dump(state, f)
            while True:
                text = open(os.path.join(self.dir, "stdout.log")).read()
                if re.search(r"Done \([\d.]+s\)!", text):
                    break
                if p.poll() is not None:
                    raise RuntimeError("server exited during startup:\n" + text[-3000:])
                if time.time() - t0 > timeout:
                    raise TimeoutError("server did not start in time")
                time.sleep(0.5)
            self.startup_seconds = round(time.time() - t0, 1)
            self._connect()
            self._init_world()
        else:
            self._connect()
        return self

    def _connect(self):
        state = json.load(open(self.state_file))
        for _ in range(60):
            try:
                self.rcon = Rcon(state["rcon_port"], state["password"])
                return
            except OSError:
                time.sleep(0.5)
        raise RuntimeError("could not connect to RCON")

    def _init_world(self):
        self.cmd("tick freeze")                    # nothing advances unless we step
        for new, old, value in GAMERULES:
            out = self.cmd(f"gamerule {new} {value}")
            if "now set" not in out and "set to" not in out:
                self.cmd(f"gamerule {old} {value}")
        self.cmd("scoreboard objectives add vars dummy")

    def gamerule(self, new: str, old: str) -> str:
        """Query a game rule by whichever name this version uses."""
        out = self.cmd(f"gamerule {new}")
        return out if "currently set" in out else self.cmd(f"gamerule {old}")

    def stop(self):
        pid = self._pid()
        asked = False
        if self.rcon:
            try:
                self.rcon.cmd("stop")
                asked = True
            except OSError:
                pass
            self.rcon.close()
            self.rcon = None
        if pid:
            if not asked:       # not connected, still booting, or stuck
                os.kill(pid, signal.SIGTERM)    # vanilla saves and exits
            for _ in range(150):
                if self._pid() is None:
                    break
                time.sleep(0.2)
            else:
                os.killpg(pid, signal.SIGKILL)
                if self.proc is not None:
                    self.proc.wait()

    def __enter__(self):
        return self.start()

    def __exit__(self, *exc):
        pass  # keep the server running for the next call; `stop` explicitly

    # ---------- commands ----------
    def cmd(self, command: str) -> str:
        if self.rcon is None:
            self._connect()
        return self.rcon.cmd(command)

    def install_functions(self, files: dict[str, str]) -> None:
        """Replace the pack's functions with `files` (name -> text) and
        /reload. Function names are `mcaml:<name>`; a name may be a path
        (`fib/call1`, MCAML_NESTED_FILES=1)."""
        fdir = self.function_dir()
        shutil.rmtree(fdir, ignore_errors=True)
        os.makedirs(fdir)
        for name, text in files.items():
            path = os.path.join(fdir, name + ".mcfunction")
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w") as f:
                f.write(text)
        out = self.cmd("reload")
        self.cmd("scoreboard objectives add vars dummy")
        # /reload is synchronous on the server thread; confirm the pack loaded.
        listing = self.cmd("datapack list enabled")
        if PACK not in listing:
            raise RuntimeError(f"datapack not enabled after reload: {listing} {out}")


def main(argv):
    s = Server()
    if argv[:1] == ["start"]:
        s.start()
        print(f"server {s.version} up"
              + (f" (startup {s.startup_seconds}s)" if hasattr(s, "startup_seconds") else " (reused)"))
    elif argv[:1] == ["stop"]:
        s.stop()
        print("stopped")
    elif argv[:1] == ["cmd"] and len(argv) == 2:
        s.start()
        print(s.cmd(argv[1]))
    else:
        print(__doc__)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
