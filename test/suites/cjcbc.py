import io
import os
import shlex
from pathlib import Path

from .cj import CjTestSuite, mode_flags
from runner_lib import DYLIB_EXT, PRELOAD_VAR, run_cjc, run_in_toolchain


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
        toolchain_lib = Path(os.environ["TOOLCHAIN"]) / "tools/lib"
        std_cbc_dir = toolchain_lib / "std-packages"
        # Launcher options must precede the target; later arguments go to main.
        cmd = shlex.join(["launcher", "--cbc-only", "--cbc-path", f"{toolchain_lib}:{std_cbc_dir}",
                          str(wdir / f"{name}.cbc")])

        # CBC-only skips -foreignlibs. Load C companions and register generated
        # callbacks before the launcher resolves symbols (kanban #276).
        stems = {source.stem for source in wdir.glob("*.c")}
        stems.add(f"{name}.wrappers")
        libs = [f"./lib{stem}{DYLIB_EXT}" for stem in sorted(stems)]
        preload = [lib for lib in libs if (wdir / lib).is_file()]
        if not preload:
            return cmd
        if inherited := os.environ.get(PRELOAD_VAR):
            preload.append(inherited)
        return f"{PRELOAD_VAR}={shlex.quote(':'.join(preload))} {cmd}"

    async def _link(self, wdir: Path, name: str, mode: str, log_io: io.StringIO,
                    aot_inputs: list[str], native_names: list[str], int_chir_files: list[str]) -> int:
        foreign_libs = [f"-foreignlibs={':'.join(native_names)}"] if native_names else []
        cbc_cmd = (["cbc-compiler", f"-outputname={name}", f"{name}.chir",
                    "+IgnoreSourceFileNameForCbc", "+CbcOnly"]
                   + foreign_libs
                   + shlex.split(os.environ.get("CBC_JC_OPTIONS", ""))
                   + aot_inputs + int_chir_files + mode_flags(mode))
        log_io.write(shlex.join(cbc_cmd) + "\n")
        res = await run_in_toolchain(cbc_cmd, cwd=str(wdir), log=log_io,
                                     stderr_log=log_io, timings=self.timings)
        log_io.write(f"\n[cbc {mode}] exit {res}\n")
        (wdir / "build.log").write_text(log_io.getvalue())
        return 0 if res == 0 else 1
