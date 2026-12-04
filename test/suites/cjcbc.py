import io
import os
from pathlib import Path

from .cj import CjTestSuite, mode_flags
from runner_lib import run_in_toolchain

# std packages given to cbc-compiler as CHIR inputs (colon-separated, in
# dependency order, std.core first). Only these are lowered into the test's
# cbc; everything else stays AOT. Extend via CBC_STD_PKGS.
DEFAULT_STD_PKGS = ":".join([
    "std.core",
    "std.binary",
    "std.collection",
    "std.collection.concurrent",
    "std.convert",
    "std.crypto.cipher",
    "std.crypto.digest",
    "std.deriving",
    "std.deriving.api",
    "std.deriving.builtins",
    "std.deriving.impl",
    "std.deriving.resolve",
    "std.env",
    "std.fs",
    "std.io",
    "std.math",
    "std.math.numeric",
    "std.net",
    "std.overflow",
    "std.random",
    "std.sort",
    "std.sync",
    "std.time",
    "std.unicode",
    "flatbuffers",
    "stdx.crypto.common",
    "stdx.crypto.crypto",
    "stdx.crypto.digest",
    "stdx.crypto.keys",
    "stdx.crypto.x509",
    "stdx.encoding.base64",
    "stdx.encoding.hex",
])
# CHIR lookup order: std packages live in tools/lib/std-packages, stdx ones
# (and flatbuffers) in tools/lib/stdx-packages.
STD_CHIR_DIRS = ("std-packages", "stdx-packages")
# Foreign libs resolving the @C symbols referenced by the CBC std packages:
# the Cangjie runtime itself. stdFFI supplies the std package native helpers,
# including the atexit list hooks, and is added to foreign libs by the compiler.
DEFAULT_FOREIGN_LIBS = "cangjie-runtime"


class CjCbcStdTestSuite(CjTestSuite):
    """The cj pipeline with the std packages compiled to CBC instead of AOT.

    Sources and discovery are reused from standalone/cj; the entry point is
    compiled to CHIR exactly as in the cj suite, then lowered together with
    the std package CHIRs (<toolchain>/tools/lib/std-packages) into a single
    cbc, so std core code comes from CBC and not from the AOT std library
    (libcangjie-std-*.so). Test ids look like cjcbc::fibonacci::default.
    """

    SUITE = "cjcbc"

    def _launcher_command(self, wdir: Path, name: str) -> str:
        # CBC builtins avoid the launcher's eager AOT stdlib loading.
        return f'launcher --cbc-only "{wdir}/{name}.cbc"'

    async def _link(self, wdir: Path, name: str, mode: str, log_io: io.StringIO,
                    aot_names: list[str], native_names: list[str], int_chir_files: list[str]) -> int:
        # Lower the main CHIR together with the std package CHIRs (in
        # dependency order, std.core first) into one cbc.
        tool_lib = Path(os.environ["TOOLCHAIN"]) / "tools/lib"
        pkgs = os.environ.get("CBC_STD_PKGS", DEFAULT_STD_PKGS).split(":")
        chir_files = []
        missing = []
        for p in pkgs:
            chir = next(
                (tool_lib / d / f"{p}.chir" for d in STD_CHIR_DIRS
                 if (tool_lib / d / f"{p}.chir").is_file()),
                None,
            )
            if chir is None:
                missing.append(p)
            else:
                chir_files.append(str(chir))
        if missing:
            log_io.write(f"Missing std CHIRs in {tool_lib}: {', '.join(missing)}\n")
            (wdir / "build.log").write_text(log_io.getvalue())
            return 1
        foreign_libs = os.environ.get("CBC_STD_FOREIGN_LIBS", DEFAULT_FOREIGN_LIBS)
        # Per-test native foreign libs are appended to the std ones.
        if native_names:
            foreign_libs += ":" + ":".join(native_names)
        aot_deps = [f"-cbcaotdeps={':'.join(aot_names)}"] if aot_names else []
        cbc_cmd = (["cbc-compiler", f"-outputname={name}", f"{name}.chir",
                    f"+IgnoreSourceFileNameForCbc {os.environ.get('CBC_JC_OPTIONS', '')}",
                    f"-foreignlibs={foreign_libs}"]
                   + aot_deps + chir_files
                   + int_chir_files + mode_flags(mode))
        log_io.write(" ".join(cbc_cmd) + "\n")
        res = await run_in_toolchain(cbc_cmd, cwd=str(wdir), log=log_io,
                                     stderr_log=log_io, timings=self.timings)
        log_io.write(f"\n[cbc {mode}] exit {res}\n")
        (wdir / "build.log").write_text(log_io.getvalue())
        return 0 if res == 0 else 1
