import io
import os
import shlex
from pathlib import Path

from .cj import CjTestSuite, mode_flags
from runner_lib import run_cjc, run_in_toolchain

# Foreign libs resolving the @C symbols referenced by the CBC std packages:
# the Cangjie runtime itself. stdFFI supplies the std package native helpers,
# including the atexit list hooks, and is added to foreign libs by the compiler.
DEFAULT_FOREIGN_LIBS = "cangjie-runtime"


class CjCbcStdTestSuite(CjTestSuite):
    """Run the cj tests with separately compiled CBC std packages in cbc-only mode.

    The entry point and its .aot.cj and .int.cj companions are lowered into
    one CBC. The launcher loads the precompiled std CBCs from
    <toolchain>/tools/lib/std-packages.
    """

    SUITE = "cjcbc"

    async def _build_aot_deps(self, wdir: Path, mode: str, log_io: io.StringIO) -> list[str] | None:
        chir_files = []
        for source in sorted(wdir.glob("*.aot.cj")):
            chir = source.with_suffix(".chir")  # keep .aot to avoid overwriting the entry point
            res = await run_cjc(str(source), str(chir), output_type="staticlib",
                                additional_args=["--emit-chir", "--import-path", str(wdir)] + mode_flags(mode),
                                log=log_io, timings=self.timings)
            log_io.write(f"\n[cjc {source.name} {mode}] exit {res}\n")
            if res != 0:
                return None
            chir_files.append(chir.name)
        return chir_files

    def _launcher_command(self, wdir: Path, name: str) -> str:
        # CBC builtins avoid the launcher's eager AOT stdlib loading.
        std_cbc_dir = Path(os.environ["TOOLCHAIN"]) / "tools/lib/std-packages"
        # Launcher options must precede the target; later arguments go to main.
        return f'launcher --cbc-only --cbc-path "{std_cbc_dir}" "{wdir}/{name}.cbc"'

    async def _link(self, wdir: Path, name: str, mode: str, log_io: io.StringIO,
                    aot_inputs: list[str], native_names: list[str], int_chir_files: list[str]) -> int:
        # Lower only the test's CHIR inputs; std CBCs are loaded at run time.
        foreign_libs = os.environ.get("CBC_STD_FOREIGN_LIBS", DEFAULT_FOREIGN_LIBS)
        # Per-test native foreign libs are appended to the std ones.
        if native_names:
            foreign_libs += ":" + ":".join(native_names)
        cbc_cmd = (["cbc-compiler", f"-outputname={name}", f"{name}.chir",
                    "+IgnoreSourceFileNameForCbc", "+CbcOnly",
                    f"-foreignlibs={foreign_libs}"]
                   + shlex.split(os.environ.get("CBC_JC_OPTIONS", ""))
                   + aot_inputs + int_chir_files + mode_flags(mode))
        log_io.write(shlex.join(cbc_cmd) + "\n")
        res = await run_in_toolchain(cbc_cmd, cwd=str(wdir), log=log_io,
                                     stderr_log=log_io, timings=self.timings)
        log_io.write(f"\n[cbc {mode}] exit {res}\n")
        (wdir / "build.log").write_text(log_io.getvalue())
        return 0 if res == 0 else 1
