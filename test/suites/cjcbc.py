import io
import os
from pathlib import Path

from .cj import CjTestSuite, mode_flags
from runner_lib import DYLIB_PATH_VAR, run_in_toolchain

# Foreign libs resolving the @C symbols referenced by the CBC std packages:
# the Cangjie runtime itself. stdFFI supplies the std package native helpers,
# including the atexit list hooks, and is added to foreign libs by the compiler.
DEFAULT_FOREIGN_LIBS = "cangjie-runtime"


class CjCbcStdTestSuite(CjTestSuite):
    """The cj pipeline with the std packages compiled to CBC instead of AOT.

    Sources and discovery are reused from standalone/cj; the entry point is
    compiled to CHIR exactly as in the cj suite, then lowered together with
    the selected SDK package CHIRs into a single cbc. Test ids look like
    cjcbc::fibonacci::default.
    """

    SUITE = "cjcbc"

    def __init__(self, default_std_pkgs: tuple[str, ...] = ("std.core",)) -> None:
        super().__init__()
        self.default_std_pkgs = default_std_pkgs

    def _launcher_command(self, wdir: Path, name: str) -> str:
        # CBC builtins avoid the launcher's eager AOT stdlib loading.
        return (f'{DYLIB_PATH_VAR}="{wdir}:${DYLIB_PATH_VAR}" '
                f'launcher -c "{wdir}/{name}.cbc"')

    async def _link(self, wdir: Path, name: str, mode: str, log_io: io.StringIO,
                    aot_names: list[str], native_names: list[str], int_chir_files: list[str]) -> int:
        sdk_lib = Path(os.environ["TOOLCHAIN"]) / "tools/lib"
        chir_dirs = (sdk_lib / "std-packages", sdk_lib / "stdx-packages")
        pkgs = os.environ.get("CBC_STD_PKGS", ":".join(self.default_std_pkgs)).split(":")
        sdk_chir_files = []
        missing = []
        for pkg in pkgs:
            candidates = (directory / f"{pkg}.chir" for directory in chir_dirs)
            chir = next((path for path in candidates if path.is_file()), None)
            if chir is None:
                missing.append(pkg)
            else:
                sdk_chir_files.append(str(chir))
        if missing:
            log_io.write(f"Missing package CHIRs in {chir_dirs[0]} and {chir_dirs[1]}: {', '.join(missing)}\n")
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
                    + aot_deps + sdk_chir_files
                   + int_chir_files + mode_flags(mode))
        log_io.write(" ".join(cbc_cmd) + "\n")
        res = await run_in_toolchain(cbc_cmd, cwd=str(wdir), log=log_io,
                                     stderr_log=log_io, timings=self.timings)
        log_io.write(f"\n[cbc {mode}] exit {res}\n")
        (wdir / "build.log").write_text(log_io.getvalue())
        return 0 if res == 0 else 1
