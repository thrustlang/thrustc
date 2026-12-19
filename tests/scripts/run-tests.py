#!/usr/bin/env python3

#
#     Copyright (C) 2026  Stevens Benavides
#
#     This program is free software: you can redistribute it and/or modify
#     it under the terms of the GNU General Public License as published by
#     the Free Software Foundation, either version 3 of the License, or
#     (at your option) any later version.
#
#     This program is distributed in the hope that it will be useful,
#     but WITHOUT ANY WARRANTY; without even the implied warranty of
#     MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#     GNU General Public License for more details.
#
#     You should have received a copy of the GNU General Public License
#     along with this program.  If not, see <https://www.gnu.org/licenses/>.
#

import argparse
import difflib
import os
import platform
import re
import shutil
import subprocess
import sys
import time

from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path
from typing import Literal


IMPORT_PATH_RE: re.Pattern[str] = re.compile(r'import\s+"([^"]+)"')
IMPORT_C_RE: re.Pattern[str] = re.compile(r'^\s*importC\b', re.MULTILINE)
MAIN_FUNCTION_RE: re.Pattern[str] = re.compile(r'^\s*fn\s+main\b', re.MULTILINE)
STD_MATH_RE: re.Pattern[str] = re.compile(r'import\s+std::(?:math|ffi::c::math)\b')
FLOAT_VALUE_RE: re.Pattern[str] = re.compile(r'\bf(?:32|64)\b|\b\d+\.\d+')
NATIVE_VECTOR_RE: re.Pattern[str] = re.compile(r'\bNativeVector\b|\bnative\s*\[')
UNSTABLE_STD_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::net::(?:httpx|httpx_simd)\b')
ARC_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::rt::arc\b')
THREAD_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::threads\b')
ASYNC_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::async\b')
NET_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::net\b')
OPENSSL_RUNTIME_RE: re.Pattern[str] = re.compile(r'import\s+std::(?:net::(?:websocket|tls|httpx)|ffi::c::openssl|cryptography::(?:rsa|x25519))\b')
TEST_REQUIRES_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-requires:\s*(.+)$', re.MULTILINE)
TEST_CPU_FEATURES_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-cpu-features:\s*(.+)$', re.MULTILINE)
TEST_EXPECT_ERROR_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-expect-error:\s*(E\d+)\s*$', re.MULTILINE)
TEST_EXPECT_WARNING_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-expect-warning:\s*(W\d+(?:\s*,\s*W\d+)*)\s*$', re.MULTILINE)
TEST_EXPECT_NO_WARNING_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-expect-no-warning:\s*(W\d+(?:\s*,\s*W\d+)*)\s*$', re.MULTILINE)
TEST_COMPILER_ARGS_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-compiler-args:\s*(.+)$', re.MULTILINE)
TEST_EXPECT_CLI_ERROR_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-expect-cli-error:\s*(.+)$', re.MULTILINE)
TEST_COMPILE_ONLY_RE: re.Pattern[str] = re.compile(r'^\s*//\s*test-compile-only:\s*(true|false)\s*$', re.MULTILINE)
SAFE_DIRECTIVE_RE: re.Pattern[str] = re.compile(r'directive\s+"-safe"')
ANSI_RE: re.Pattern[str] = re.compile(r'\x1b\[[0-9;]*m')
TIMING_LINE_RE: re.Pattern[str] = re.compile(
    r'^(Thrust Compiler(?: - Frontend| - Backend \([^)]*\))?|Linking):\s*(\d+(?:\.\d+)?)\s*ms\s*$',
    re.MULTILINE,
)
TIMING_PHASES: tuple[str, ...] = ("Compiler", "Frontend", "Backend", "Linking")
# Optional per-test metadata:
# test-requires lists the host architecture and CPU features needed to run the test.
# test-cpu-features passes its value to this test's -cpu-features invocation.
# test-expect-error compiles without running and expects the listed diagnostic code.
# test-expect-warning compiles without running and expects the listed warning code(s).
# test-expect-no-warning compiles without running and forbids the listed warning code(s).
# A test that misses test-requires is reported as skipped and counts as passed.

@dataclass
class TestResult:
    path: Path
    kind: str
    passed: bool
    compile_code: int
    run_code: int | None
    elapsed: float
    message: str
    compile_stdout: str
    compile_stderr: str
    run_stdout: str
    run_stderr: str


def parse_args() -> argparse.Namespace:

    parser = argparse.ArgumentParser(
        description="Compile and run Thrust tests."
    )

    parser.add_argument(
        "--compiler",
        type=Path,
        help="Path to a prebuilt thrustc binary.",
    )

    parser.add_argument(
        "--cc-args",
        default="",
        help="Extra arguments forwarded to the external linker compiler.",
    )

    parser.add_argument(
        "--emit",
        action="append",
        default=[],
        help="Forward a -emit value to thrustc. Can be repeated.",
    )

    parser.add_argument(
        "--compiler-arg",
        action="append",
        default=[],
        help="Forward a raw argument directly to thrustc. Can be repeated.",
    )

    parser.add_argument(
        "--filter",
        default="",
        help="Only run tests whose relative path contains this text.",
    )

    parser.add_argument(
        "--exclude-only",
        default="",
        help="Exclude tests whose relative path contains this text.",
    )

    parser.add_argument(
        "--fail-fast",
        action="store_true",
        help="Stop after the first failed test.",
    )

    parser.add_argument(
        "--keep-dist",
        action="store_true",
        help="Keep tests/dist after the run for debugging.",
    )

    parser.add_argument(
        "--no-build",
        action="store_true",
        help="Do not build thrustc before running tests.",
    )

    parser.add_argument(
        "--force-arc-runtime-link",
        action="store_true",
        help="Fail instead of skipping ARC tests when the ARC runtime static library is unavailable.",
    )

    parser.add_argument(
        "--compile-timeout",
        default=120,
        type=float,
        help="Maximum seconds allowed for each compilation.",
    )

    parser.add_argument(
        "--run-timeout",
        default=30,
        type=float,
        help="Maximum seconds allowed for each test binary execution.",
    )

    parser.add_argument(
        "--show-timings",
        action="store_true",
        help="Print the compiler-reported compile time breakdown for each test.",
    )

    parser.add_argument(
        "--show-timing-summary",
        action="store_true",
        help="Print total and average compile times per phase at the end.",
    )

    return parser.parse_args()

def project_root() -> Path:
    return Path(__file__).resolve().parents[2]

def tests_root(root: Path) -> Path:
    return root / "tests"

def dist_root(root: Path) -> Path:
    return tests_root(root) / "dist"

def should_skip_path(path: Path, tests_dir: Path) -> bool:
    skipped_parts: set[str] = {
        "dist",
        "scripts",
        "build",
        "c_transpile",
        "jit",
        "stdroot",
        "stress",
    }

    relative_parts: tuple[str, ...] = path.relative_to(tests_dir).parts
    relative_path: str = path.relative_to(tests_dir).as_posix()

    return any(part in skipped_parts for part in relative_parts)

def has_main_function(path: Path) -> bool:
    return MAIN_FUNCTION_RE.search(path.read_text(encoding="utf-8")) is not None

def discover_test_roots(
    tests_dir: Path,
    filter_text: str,
    exclude_text: str,
) -> list[Path]:

    test_roots: list[Path] = []

    for path in sorted(tests_dir.rglob("*.thrust")):

        if should_skip_path(path, tests_dir):
            continue

        relative: str = path.relative_to(tests_dir).as_posix()

        if filter_text and filter_text not in relative:
            continue

        if exclude_text and exclude_text in relative:
            continue

        if (
            has_main_function(path)
            or test_expected_error(path) is not None
            or test_expected_cli_error(path) is not None
            or test_expected_warnings(path)
            or test_forbidden_warnings(path)
            or test_is_compile_only(path)
        ):
            test_roots.append(path)

    return test_roots

def discover_c_transpile_tests(
    tests_dir: Path,
    filter_text: str,
    exclude_text: str,
) -> list[Path]:
    test_roots: list[Path] = []
    root: Path = tests_dir / "c_transpile"

    if not root.exists():
        return test_roots

    for path in sorted(root.rglob("*.c")):

        relative: str = path.relative_to(tests_dir).as_posix()

        if filter_text and filter_text not in relative:
            continue

        if exclude_text and exclude_text in relative:
            continue

        if path.with_suffix(".expected.thrust").exists():
            test_roots.append(path)

    return test_roots

def discover_jit_tests(
    tests_dir: Path,
    filter_text: str,
    exclude_text: str,
) -> list[Path]:
    test_roots: list[Path] = []
    root: Path = tests_dir / "jit"

    if not root.exists():
        return test_roots

    for path in sorted(root.rglob("*.thrust")):

        relative: str = path.relative_to(tests_dir).as_posix()

        if filter_text and filter_text not in relative:
            continue

        if exclude_text and exclude_text in relative:
            continue

        if has_main_function(path):
            test_roots.append(path)

    return test_roots

def resolve_import_path(source_path: Path, imported: str) -> Path:
    import_path = Path(imported)

    if import_path.is_absolute():
        return import_path.resolve()

    return (source_path.parent / import_path).resolve()

def discover_user_dependencies(root_file: Path) -> list[Path]:
    dependencies: list[Path] = []
    visited: set[Path] = {root_file.resolve()}

    def visit(source_path: Path) -> None:
        content: str = source_path.read_text(encoding="utf-8")

        for import_match in IMPORT_PATH_RE.finditer(content):
            dependency: Path = resolve_import_path(source_path, import_match.group(1))

            if dependency in visited:
                continue

            visited.add(dependency)

            dependencies.append(dependency)

            if dependency.exists() and dependency.is_file():
                visit(dependency)

    visit(root_file.resolve())

    return dependencies

def uses_import_c(test_path: Path) -> bool:
    return IMPORT_C_RE.search(test_path.read_text(encoding="utf-8")) is not None

def detect_clang_system_include_dirs() -> list[str]:
    include_dirs: list[str] = []

    for command in ("clang", "clang-17", "clang-18"):

        try:
            result = subprocess.run(
                [command, "-E", "-x", "c", "-", "-v"],
                input="",
                capture_output=True,
                text=True,
                timeout=10,
            )
        except (FileNotFoundError, subprocess.TimeoutExpired):
            continue

        output: str = result.stderr or ""
        lines: list[str] = output.splitlines()
        in_search_list = False

        for line in lines:
            stripped: str = line.strip()

            if stripped == "#include <...> search starts here:":
                in_search_list = True
                continue

            if stripped == "End of search list.":
                in_search_list = False
                break

            if not in_search_list:
                continue

            normalized: str = stripped.replace(" (framework directory)", "").strip()

            if not normalized:
                continue

            path = Path(normalized)

            if path.is_dir():
                resolved = str(path.resolve())

                if resolved not in include_dirs:
                    include_dirs.append(resolved)

        if include_dirs:
            return include_dirs

    for command in ("clang", "clang-17", "clang-18"):

        try:
            result: subprocess.CompletedProcess[str] = subprocess.run(
                [command, "-print-resource-dir"],
                capture_output=True,
                text=True,
                timeout=10,
            )
        except (FileNotFoundError, subprocess.TimeoutExpired):
            continue

        if result.returncode != 0:
            continue

        resource_dir: str = result.stdout.strip()

        if not resource_dir:
            continue

        include_dir: Path = Path(resource_dir) / "include"

        if include_dir.is_dir():
            resolved = str(include_dir.resolve())

            if resolved not in include_dirs:
                include_dirs.append(resolved)

            if include_dirs:
                return include_dirs

    return include_dirs

def uses_native_vector(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if NATIVE_VECTOR_RE.search(content) is not None:
            return True

    return False

def uses_unstable_std_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if UNSTABLE_STD_RUNTIME_RE.search(content) is not None:
            return True

    return False

def uses_arc_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if ARC_RUNTIME_RE.search(content) is not None:
            return True

    return False

def uses_thread_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if THREAD_RUNTIME_RE.search(content) is not None:
            return True

    return False


def uses_async_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if ASYNC_RUNTIME_RE.search(content) is not None:
            return True

    return False


def uses_net_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if NET_RUNTIME_RE.search(content) is not None:
            return True

    return False

def uses_openssl_runtime(files: list[Path]) -> bool:
    for path in files:
        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if OPENSSL_RUNTIME_RE.search(content) is not None:
            return True

    return False

def needs_math_linkage(files: list[Path]) -> bool:
    for path in files:

        if not path.exists():
            continue

        content: str = path.read_text(encoding="utf-8")

        if STD_MATH_RE.search(content) is not None:
            return True

        if "%" in content and FLOAT_VALUE_RE.search(content) is not None:
            return True

    return False


def compiletime_std_args(test_path: Path, root: Path) -> list[str]:

    tests_dir: Path = tests_root(root)
    relative: str = test_path.relative_to(tests_dir).as_posix()

    if not relative.startswith("compiletime/if_imports/if_std_import"):
        return ["-std", str(root / "std")]

    stdroot: Path = tests_dir / "compiletime" / "if_imports" / "stdroot"

    return [
        "-std",
        str(stdroot),
        "-std-version",
        "0.1.8",
    ]

def test_identifier(test_path: Path, root: Path) -> str:
    relative: Path = test_path.relative_to(tests_root(root)).with_suffix("")

    return "__".join(relative.parts)

@lru_cache(maxsize=None)
def host_cpu_features(compiler: Path) -> frozenset[str]:
    result: subprocess.CompletedProcess[str] = subprocess.run(
        [str(compiler), "--print-host-cpu-features"],
        cwd=compiler.parent,
        capture_output=True,
        text=True,
        timeout=10,
    )

    if result.returncode != 0:
        return frozenset()

    return frozenset(
        feature.strip().lstrip("+").lower()
        for feature in result.stdout.strip().split(",")
        if feature.strip()
    )

def host_architecture() -> str:
    machine: str = platform.machine().lower()

    if machine in {"amd64", "x86_64"}:
        return "x86_64"

    return machine

def test_requirements(test_path: Path) -> list[str]:
    content: str = test_path.read_text(encoding="utf-8")
    requirements: list[str] = []

    for match in TEST_REQUIRES_RE.finditer(content):
        requirements.extend(match.group(1).replace(",", " ").split())

    return requirements

def test_cpu_features(test_path: Path) -> list[str]:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_CPU_FEATURES_RE.search(content)

    if match is None:
        return []

    return ["-cpu-features", match.group(1).strip()]

def test_expected_error(test_path: Path) -> str | None:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_EXPECT_ERROR_RE.search(content)

    if match is None:
        return None

    return match.group(1)

def test_expected_warnings(test_path: Path) -> list[str]:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_EXPECT_WARNING_RE.search(content)

    if match is None:
        return []

    return [code.strip() for code in match.group(1).split(",") if code.strip()]

def test_forbidden_warnings(test_path: Path) -> list[str]:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_EXPECT_NO_WARNING_RE.search(content)

    if match is None:
        return []

    return [code.strip() for code in match.group(1).split(",") if code.strip()]

def diagnostic_code_present(output: str, code: str) -> bool:
    clean: str = strip_ansi_codes(output)
    pattern: re.Pattern[str] = re.compile(rf'(?<![A-Za-z0-9_]){re.escape(code)}(?![A-Za-z0-9_])')

    return pattern.search(clean) is not None

def test_compiler_args(test_path: Path) -> list[str]:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_COMPILER_ARGS_RE.search(content)

    if match is None:
        return []

    return match.group(1).split()

def test_expected_cli_error(test_path: Path) -> str | None:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_EXPECT_CLI_ERROR_RE.search(content)

    if match is None:
        return None

    return match.group(1).strip()

def test_requires_arc_runtime(
    test_path: Path,
    root: Path,
    args: argparse.Namespace,
) -> bool:
    relative_parts: tuple[str, ...] = test_path.relative_to(tests_root(root)).parts
    path_requires_runtime: bool = (
        ("runtime" in relative_parts and "arc" in relative_parts)
        or relative_parts[:3] == ("std", "rt", "weak")
    )

    if path_requires_runtime:
        return True

    compiler_args: list[str] = [*args.compiler_arg, *test_compiler_args(test_path)]

    if "-safe" in compiler_args:
        return True

    content: str = test_path.read_text(encoding="utf-8")

    return SAFE_DIRECTIVE_RE.search(content) is not None

def test_is_compile_only(test_path: Path) -> bool:
    content: str = test_path.read_text(encoding="utf-8")
    match = TEST_COMPILE_ONLY_RE.search(content)

    if match is None:
        return False

    return match.group(1) == "true"

def missing_requirements(requirements: list[str], compiler: Path) -> list[str]:
    architecture: str = host_architecture()
    features: frozenset[str] = host_cpu_features(compiler)
    missing: list[str] = []

    for requirement in requirements:
        normalized: str = requirement.lower().lstrip("+")

        if normalized in {"x86_64", "x86", "aarch64", "arm64"}:
            if architecture != normalized:
                missing.append(normalized)
            continue

        if normalized not in features:
            missing.append(normalized)

    return missing

def compiler_path(args: argparse.Namespace, root: Path) -> Path:
    if args.compiler is not None:
        return args.compiler.resolve()

    return root / "target" / "debug" / "thrustc"

def arc_runtime_static_library_name() -> str:
    if sys.platform == "win32":
        return "thrustc_arc_runtime.lib"

    return "libthrustc_arc_runtime.a"

def find_arc_runtime_static_library(compiler: Path) -> Path | None:
    explicit: str | None = os.environ.get("THRUSTC_ARC_RUNTIME_LIB")

    if explicit:
        path: Path = Path(explicit)

        if path.is_file():
            return path

    candidate: Path = compiler.resolve().parent / arc_runtime_static_library_name()

    if candidate.is_file():
        return candidate

    return None

def build_compiler(root: Path, force_arc_runtime_link: bool) -> tuple[int, bool]:

    print("Building thrustc...", flush=True)

    result: subprocess.CompletedProcess[str] = subprocess.run(
        ["cargo", "build", "--bin", "thrustc"],
        cwd=root,
        text=True,
    )

    if result.returncode != 0:
        return result.returncode, False

    print("Building thrustc_runtime...", flush=True)

    runtime_build: subprocess.CompletedProcess[str] = subprocess.run(
        ["cargo", "build", "-p", "thrustc_runtime"],
        cwd=root,
        text=True,
    )

    if runtime_build.returncode != 0:
        if force_arc_runtime_link:
            return runtime_build.returncode, False

        print(
            "warning: failed to build thrustc_runtime; ARC tests will be skipped unless the static library is found.",
            file=sys.stderr,
            flush=True,
        )

        return 0, False

    return 0, True

def quote_cc_arg(argument: str) -> str:
    if not any(char.isspace() or char == ";" for char in argument):
        return argument

    return "'" + argument.replace("'", "'\\''") + "'"

def merge_cc_args(auto_args: list[str], user_args: str) -> str:

    all_args: list[str] = []

    all_args.extend(quote_cc_arg(argument) for argument in auto_args)

    if user_args.strip():
        all_args.append(user_args.strip())

    return ";".join(all_args)

def timeout_output(value: str | bytes | None) -> str:
    if value is None:
        return ""

    if isinstance(value, bytes):
        return value.decode("utf-8", errors="replace")

    return value


def compile_test(
    test_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
) -> tuple[subprocess.CompletedProcess[str], Path, list[Path]]:

    identifier: str = test_identifier(test_path, root)
    build_dir: Path = dist_root(root) / "build" / identifier
    binary_path: Path = dist_root(root) / "bin" / identifier
    dependencies: list[Path] = discover_user_dependencies(test_path)
    files: list[Path] = [test_path.resolve(), *dependencies]
    auto_cc_args: list[str] = []
    import_c_test: bool = uses_import_c(test_path)
    native_vector_test: bool = uses_native_vector(files)
    unstable_std_test: bool = uses_unstable_std_runtime(files)
    arc_runtime_test: bool = uses_arc_runtime(files)
    relative_parts: tuple[str, ...] = test_path.relative_to(tests_root(root)).parts
    arc_memory_test: bool = (
        ("runtime" in relative_parts and "arc" in relative_parts)
        or relative_parts[:3] == ("std", "rt", "weak")
    )
    thread_runtime_test: bool = uses_thread_runtime(files)
    async_runtime_test: bool = uses_async_runtime(files)

    auto_cc_args.extend(["-o", str(binary_path)])

    if sys.platform != "win32" or needs_math_linkage(files):
        auto_cc_args.append("-lm")

    if (thread_runtime_test or async_runtime_test) and sys.platform != "win32":
        auto_cc_args.append("-pthread")

    if uses_net_runtime(files) and sys.platform == "win32":
        auto_cc_args.append("ws2_32.lib")

    if uses_openssl_runtime(files):
        auto_cc_args.extend(["-lssl", "-lcrypto"])

    cc_args: str = merge_cc_args(auto_cc_args, args.cc_args)
    command: list[str] = [
        str(compiler),
        "-build-dir",
        str(build_dir),
    ]

    command.extend(compiletime_std_args(test_path, root))
    command.extend(args.compiler_arg)
    command.extend(test_compiler_args(test_path))
    command.extend(test_cpu_features(test_path))

    for emit in args.emit:
        command.extend(["-emit", emit])

    if (
        "asm" in test_path.parts
        or "atomics" in test_path.parts
        or import_c_test
        or native_vector_test
        or unstable_std_test
        or arc_runtime_test
        or arc_memory_test
        or thread_runtime_test
        or async_runtime_test
    ):
        command.extend(["-mode", "unstable"])

        if arc_memory_test:
            command.extend(["-safe", "-workers", "1"])

    if import_c_test:
        for include_dir in detect_clang_system_include_dirs():
            command.extend(["--import-c-system-include", include_dir])

    command.extend(str(path) for path in files)

    if cc_args:
        command.extend(["-cc-args", cc_args])

    result: subprocess.CompletedProcess[str] = subprocess.run(
        command,
        cwd=root,
        capture_output=True,
        text=True,
        timeout=args.compile_timeout,
    )

    return result, binary_path, dependencies


def compile_translated_output(
    source_test_path: Path,
    translated_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
) -> subprocess.CompletedProcess[str]:

    identifier: str = test_identifier(source_test_path, root) + "__translated"
    build_dir: Path = dist_root(root) / "build" / identifier
    command: list[str] = [
        str(compiler),
        "-build-dir",
        str(build_dir),
        "-emit",
        "ast",
    ]

    command.extend(compiletime_std_args(source_test_path, root))
    command.append(str(translated_path))

    return subprocess.run(
        command,
        cwd=root,
        capture_output=True,
        text=True,
        timeout=args.compile_timeout,
    )


def compile_runtime_driver(
    source_test_path: Path,
    driver_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
    identifier: str,
) -> tuple[subprocess.CompletedProcess[str], Path]:

    build_dir: Path = dist_root(root) / "build" / identifier
    binary_path: Path = dist_root(root) / "bin" / identifier
    dependencies: list[Path] = discover_user_dependencies(driver_path)
    files: list[Path] = [driver_path.resolve(), *dependencies]
    auto_cc_args: list[str] = ["-o", str(binary_path)]
    import_c_test: bool = any(uses_import_c(path) for path in files if path.exists())
    runtime_shim_path: Path = source_test_path.with_suffix(".shim.c")

    if runtime_shim_path.exists():
        auto_cc_args.append(str(runtime_shim_path.resolve()))

    if needs_math_linkage(files):
        auto_cc_args.append("-lm")

    cc_args: str = merge_cc_args(auto_cc_args, args.cc_args)
    command: list[str] = [
        str(compiler),
        "-build-dir",
        str(build_dir),
        "-std",
        str(root / "std"),
    ]

    command.extend(args.compiler_arg)

    for emit in args.emit:
        command.extend(["-emit", emit])

    if import_c_test:
        command.extend(["-mode", "unstable"])

        for include_dir in detect_clang_system_include_dirs():
            command.extend(["--import-c-system-include", include_dir])

    command.extend(str(path) for path in files)

    if cc_args:
        command.extend(["-cc-args", cc_args])

    result: subprocess.CompletedProcess[str] = subprocess.run(
        command,
        cwd=root,
        capture_output=True,
        text=True,
        timeout=args.compile_timeout,
    )

    return result, binary_path

def should_skip_translated_compile_check(translated_path: Path) -> bool:

    content: str = translated_path.read_text(encoding="utf-8")

    for line in content.splitlines():
        stripped: str = line.strip()

        if stripped.startswith("directive "):
            return True

        if stripped.startswith("importC "):
            return True

        if stripped.startswith("union "):
            return True

        if stripped.startswith("enum "):
            return True

        if stripped.startswith("deref ") and " = " in stripped:
            return True

    return False

def runtime_driver_path_for_c_transpile(test_path: Path) -> Path:
    return test_path.with_suffix(".run.thrust")

def materialize_c_transpile_runtime_driver(
    test_path: Path,
    translated_path: Path,
    output_dir: Path,
) -> Path:
    source_driver_path: Path = runtime_driver_path_for_c_transpile(test_path)
    materialized_driver_path: Path = output_dir / source_driver_path.name

    translated_source: str = translated_path.read_text(encoding="utf-8")
    driver_source: str = source_driver_path.read_text(encoding="utf-8")
    materialized_driver_path.write_text(
        translated_source + "\n\n" + driver_source,
        encoding="utf-8",
    )

    return materialized_driver_path

def run_translated_runtime(
    source_test_path: Path,
    translated_root: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
    identifier: str,
    start: float,
) -> TestResult:

    runtime_identifier: str = identifier + "__translated_runtime"

    try:
        runtime_compile_result, runtime_binary_path = compile_runtime_driver(
            source_test_path,
            translated_root,
            compiler,
            root,
            args,
            runtime_identifier,
        )
    except subprocess.TimeoutExpired as error:

        elapsed: float = time.monotonic() - start

        return TestResult(
            path=source_test_path,
            kind="c-transpile",
            passed=False,
            compile_code=-1,
            run_code=None,
            elapsed=elapsed,
            message=f"translated program compile timeout after {args.compile_timeout:.2f}s",
            compile_stdout=timeout_output(error.stdout),
            compile_stderr=timeout_output(error.stderr),
            run_stdout="",
            run_stderr="",
        )

    if runtime_compile_result.returncode != 0:

        elapsed = time.monotonic() - start

        return TestResult(
            path=source_test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translated program failed to compile",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    if not runtime_binary_path.exists():

        elapsed = time.monotonic() - start

        return TestResult(
            path=source_test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translated program binary was not generated",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    try:
        runtime_run_result: subprocess.CompletedProcess[str] = run_binary(runtime_binary_path, root, runtime_identifier, args)
    except subprocess.TimeoutExpired as error:

        elapsed = time.monotonic() - start

        return TestResult(
            path=source_test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=-1,
            elapsed=elapsed,
            message=f"translated program runtime timeout after {args.run_timeout:.2f}s",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout=timeout_output(error.stdout),
            run_stderr=timeout_output(error.stderr),
        )

    elapsed = time.monotonic() - start
    passed: bool = runtime_run_result.returncode == 0
    message: Literal['ok', 'translated program runtime failure, expected 0'] = "ok" if passed else "translated program runtime failure, expected 0"

    return TestResult(
        path=source_test_path,
        kind="c-transpile",
        passed=passed,
        compile_code=runtime_compile_result.returncode,
        run_code=runtime_run_result.returncode,
        elapsed=elapsed,
        message=message,
        compile_stdout=runtime_compile_result.stdout,
        compile_stderr=runtime_compile_result.stderr,
        run_stdout=runtime_run_result.stdout,
        run_stderr=runtime_run_result.stderr,
    )


def run_binary(
    binary_path: Path,
    root: Path,
    identifier: str,
    args: argparse.Namespace,
) -> subprocess.CompletedProcess[str]:

    run_dir: Path = dist_root(root) / "run" / identifier
    run_dir.mkdir(parents=True, exist_ok=True)

    return subprocess.run(
        [str(binary_path)],
        cwd=run_dir,
        capture_output=True,
        text=True,
        timeout=args.run_timeout,
    )


def run_test(
    test_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
) -> TestResult:

    start: float = time.monotonic()
    missing: list[str] = missing_requirements(test_requirements(test_path), compiler)

    if missing:
        return TestResult(
            path=test_path,
            kind="skip",
            passed=True,
            compile_code=0,
            run_code=None,
            elapsed=time.monotonic() - start,
            message=f"skipped: missing {', '.join(missing)}",
            compile_stdout="",
            compile_stderr="",
            run_stdout="",
            run_stderr="",
        )

    expected_cli_error: str | None = test_expected_cli_error(test_path)
    expected_error: str | None = test_expected_error(test_path)
    requires_arc_runtime: bool = test_requires_arc_runtime(test_path, root, args)

    if (
        requires_arc_runtime
        and not getattr(args, "arc_runtime_available", True)
        and expected_cli_error is None
        and expected_error is None
    ):
        return TestResult(
            path=test_path,
            kind="skip",
            passed=True,
            compile_code=0,
            run_code=None,
            elapsed=time.monotonic() - start,
            message="skipped: ARC runtime static library not found",
            compile_stdout="",
            compile_stderr="",
            run_stdout="",
            run_stderr="",
        )

    if expected_cli_error is not None:
        try:
            compile_result, _binary_path, _dependencies = compile_test(
                test_path, compiler, root, args
            )
        except subprocess.TimeoutExpired as error:
            elapsed = time.monotonic() - start

            return TestResult(
                path=test_path,
                kind="diagnostic",
                passed=False,
                compile_code=-1,
                run_code=None,
                elapsed=elapsed,
                message=f"cli compile timeout after {args.compile_timeout:.2f}s",
                compile_stdout=timeout_output(error.stdout),
                compile_stderr=timeout_output(error.stderr),
                run_stdout="",
                run_stderr="",
            )

        output: str = compile_result.stdout + compile_result.stderr
        passed: bool = compile_result.returncode != 0 and expected_cli_error in output
        elapsed = time.monotonic() - start
        message: str = (
            f"ok ({expected_cli_error})"
            if passed
            else f"expected command line error with {expected_cli_error}"
        )

        return TestResult(
            path=test_path,
            kind="diagnostic",
            passed=passed,
            compile_code=compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message=message,
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    if expected_error is not None:
        try:
            compile_result, _binary_path, _dependencies = compile_test(
                test_path, compiler, root, args
            )
        except subprocess.TimeoutExpired as error:
            elapsed = time.monotonic() - start

            return TestResult(
                path=test_path,
                kind="diagnostic",
                passed=False,
                compile_code=-1,
                run_code=None,
                elapsed=elapsed,
                message=f"diagnostic compile timeout after {args.compile_timeout:.2f}s",
                compile_stdout=timeout_output(error.stdout),
                compile_stderr=timeout_output(error.stderr),
                run_stdout="",
                run_stderr="",
            )

        output: str = compile_result.stdout + compile_result.stderr
        passed: bool = compile_result.returncode != 0 and expected_error in output
        elapsed = time.monotonic() - start
        message: str = (
            f"ok ({expected_error})"
            if passed
            else f"expected compile failure with {expected_error}"
        )

        return TestResult(
            path=test_path,
            kind="diagnostic",
            passed=passed,
            compile_code=compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message=message,
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    expected_warnings: list[str] = test_expected_warnings(test_path)
    forbidden_warnings: list[str] = test_forbidden_warnings(test_path)

    if expected_warnings or forbidden_warnings:
        try:
            compile_result, _binary_path, _dependencies = compile_test(
                test_path, compiler, root, args
            )
        except subprocess.TimeoutExpired as error:
            elapsed = time.monotonic() - start

            return TestResult(
                path=test_path,
                kind="diagnostic",
                passed=False,
                compile_code=-1,
                run_code=None,
                elapsed=elapsed,
                message=f"warning compile timeout after {args.compile_timeout:.2f}s",
                compile_stdout=timeout_output(error.stdout),
                compile_stderr=timeout_output(error.stderr),
                run_stdout="",
                run_stderr="",
            )

        output: str = compile_result.stdout + compile_result.stderr
        missing_warnings: list[str] = [
            code
            for code in expected_warnings
            if not diagnostic_code_present(output, code)
        ]
        forbidden_found: list[str] = [
            code
            for code in forbidden_warnings
            if diagnostic_code_present(output, code)
        ]
        passed: bool = (
            compile_result.returncode == 0
            and not missing_warnings
            and not forbidden_found
        )
        elapsed = time.monotonic() - start

        if passed:
            codes: list[str] = expected_warnings + forbidden_warnings
            message = f"ok ({', '.join(codes)})"
        elif compile_result.returncode != 0:
            message = "expected warning diagnostic but compile failed"
        elif missing_warnings:
            message = f"missing expected warning(s): {', '.join(missing_warnings)}"
        else:
            message = f"unexpected warning(s): {', '.join(forbidden_found)}"

        return TestResult(
            path=test_path,
            kind="diagnostic",
            passed=passed,
            compile_code=compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message=message,
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    try:
        compile_result, binary_path, _dependencies = compile_test(test_path, compiler, root, args)
    except subprocess.TimeoutExpired as error:

        elapsed: float = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="positive",
            passed=False,
            compile_code=-1,
            run_code=None,
            elapsed=elapsed,
            message=f"compile timeout after {args.compile_timeout:.2f}s",
            compile_stdout=timeout_output(error.stdout),
            compile_stderr=timeout_output(error.stderr),
            run_stdout="",
            run_stderr="",
        )

    elapsed = time.monotonic() - start

    if compile_result.returncode != 0:
        return TestResult(
            path=test_path,
            kind="positive",
            passed=False,
            compile_code=compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="compile failed",
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    if not binary_path.exists():
        if args.emit or test_is_compile_only(test_path):
            return TestResult(
                path=test_path,
                kind="positive",
                passed=True,
                compile_code=compile_result.returncode,
                run_code=None,
                elapsed=elapsed,
                message="compile emitted artifact",
                compile_stdout=compile_result.stdout,
                compile_stderr=compile_result.stderr,
                run_stdout="",
                run_stderr="",
            )

        return TestResult(
            path=test_path,
            kind="positive",
            passed=False,
            compile_code=compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="binary was not generated",
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    identifier: str = test_identifier(test_path, root)

    try:
        run_result: subprocess.CompletedProcess[str] = run_binary(binary_path, root, identifier, args)
    except subprocess.TimeoutExpired as error:

        elapsed = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="positive",
            passed=False,
            compile_code=compile_result.returncode,
            run_code=-1,
            elapsed=elapsed,
            message=f"run timeout after {args.run_timeout:.2f}s",
            compile_stdout=compile_result.stdout,
            compile_stderr=compile_result.stderr,
            run_stdout=timeout_output(error.stdout),
            run_stderr=timeout_output(error.stderr),
        )

    elapsed = time.monotonic() - start
    passed = run_result.returncode == 0
    message = "ok" if passed else "runtime failure, expected 0"

    return TestResult(
        path=test_path,
        kind="positive",
        passed=passed,
        compile_code=compile_result.returncode,
        run_code=run_result.returncode,
        elapsed=elapsed,
        message=message,
        compile_stdout=compile_result.stdout,
        compile_stderr=compile_result.stderr,
        run_stdout=run_result.stdout,
        run_stderr=run_result.stderr,
    )


def run_c_transpile_test(
    test_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
) -> TestResult:

    start: float = time.monotonic()
    identifier: str = test_identifier(test_path, root)
    output_dir: Path = dist_root(root) / "c_transpile" / identifier
    expected_path: Path = test_path.with_suffix(".expected.thrust")
    output_path: Path = output_dir / test_path.with_suffix(".thrust").name
    command: list[str] = [
        str(compiler),
        "-mode",
        "unstable",
        "--translate-c-to-thrust",
        str(test_path),
        "--translate-c-out-dir",
        str(output_dir),
    ]

    try:
        result: subprocess.CompletedProcess[str] = subprocess.run(
            command,
            cwd=root,
            capture_output=True,
            text=True,
            timeout=args.compile_timeout,
        )
    except subprocess.TimeoutExpired as error:

        elapsed = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=-1,
            run_code=None,
            elapsed=elapsed,
            message=f"translate timeout after {args.compile_timeout:.2f}s",
            compile_stdout=timeout_output(error.stdout),
            compile_stderr=timeout_output(error.stderr),
            run_stdout="",
            run_stderr="",
        )

    elapsed: float = time.monotonic() - start

    if result.returncode != 0:
        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translate failed",
            compile_stdout=result.stdout,
            compile_stderr=result.stderr,
            run_stdout="",
            run_stderr="",
        )

    if not output_path.exists():
        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=result.returncode,
            run_code=None,
            elapsed=elapsed,
            message=f"missing output: {output_path.name}",
            compile_stdout=result.stdout,
            compile_stderr=result.stderr,
            run_stdout="",
            run_stderr="",
        )

    expected: str = expected_path.read_text(encoding="utf-8")
    actual: str = output_path.read_text(encoding="utf-8")

    if actual != expected:

        diff: str = "".join(difflib.unified_diff(
            expected.splitlines(keepends=True),
            actual.splitlines(keepends=True),
            fromfile=expected_path.name,
            tofile=output_path.name,
        ))

        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translated output differs",
            compile_stdout=result.stdout,
            compile_stderr=result.stderr,
            run_stdout=diff,
            run_stderr="",
        )

    if not should_skip_translated_compile_check(output_path):
        translated_compile_result: subprocess.CompletedProcess[str] = compile_translated_output(
            test_path,
            output_path,
            compiler,
            root,
            args,
        )

        if translated_compile_result.returncode != 0:
            return TestResult(
                path=test_path,
                kind="c-transpile",
                passed=False,
                compile_code=translated_compile_result.returncode,
                run_code=None,
                elapsed=elapsed,
                message="translated output does not parse",
                compile_stdout=translated_compile_result.stdout,
                compile_stderr=translated_compile_result.stderr,
                run_stdout="",
                run_stderr="",
            )

    if has_main_function(output_path):
        return run_translated_runtime(
            test_path,
            output_path,
            compiler,
            root,
            args,
            identifier,
            start,
        )

    runtime_driver_source_path: Path = runtime_driver_path_for_c_transpile(test_path)

    if not runtime_driver_source_path.exists():
        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=True,
            compile_code=result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="ok",
            compile_stdout=result.stdout,
            compile_stderr=result.stderr,
            run_stdout="",
            run_stderr="",
        )

    runtime_driver_path: Path = materialize_c_transpile_runtime_driver(
        test_path,
        output_path,
        output_dir,
    )
    runtime_identifier: str = identifier + "__runtime"

    try:
        runtime_compile_result, runtime_binary_path = compile_runtime_driver(
            test_path,
            runtime_driver_path,
            compiler,
            root,
            args,
            runtime_identifier,
        )
    except subprocess.TimeoutExpired as error:
        elapsed = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=-1,
            run_code=None,
            elapsed=elapsed,
            message=f"runtime driver compile timeout after {args.compile_timeout:.2f}s",
            compile_stdout=timeout_output(error.stdout),
            compile_stderr=timeout_output(error.stderr),
            run_stdout="",
            run_stderr="",
        )

    if runtime_compile_result.returncode != 0:
        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translated runtime driver failed to compile",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    if not runtime_binary_path.exists():
        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=None,
            elapsed=elapsed,
            message="translated runtime binary was not generated",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout="",
            run_stderr="",
        )

    try:
        runtime_run_result: subprocess.CompletedProcess[str] = run_binary(runtime_binary_path, root, runtime_identifier, args)
    except subprocess.TimeoutExpired as error:

        elapsed = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="c-transpile",
            passed=False,
            compile_code=runtime_compile_result.returncode,
            run_code=-1,
            elapsed=elapsed,
            message=f"translated runtime timeout after {args.run_timeout:.2f}s",
            compile_stdout=runtime_compile_result.stdout,
            compile_stderr=runtime_compile_result.stderr,
            run_stdout=timeout_output(error.stdout),
            run_stderr=timeout_output(error.stderr),
        )

    elapsed = time.monotonic() - start
    passed: bool = runtime_run_result.returncode == 0
    message: Literal['ok', 'translated output runtime failure, expected 0'] = "ok" if passed else "translated output runtime failure, expected 0"

    return TestResult(
        path=test_path,
        kind="c-transpile",
        passed=passed,
        compile_code=runtime_compile_result.returncode,
        run_code=runtime_run_result.returncode,
        elapsed=elapsed,
        message=message,
        compile_stdout=runtime_compile_result.stdout,
        compile_stderr=runtime_compile_result.stderr,
        run_stdout=runtime_run_result.stdout,
        run_stderr=runtime_run_result.stderr,
    )


def prepare_dist(root: Path) -> None:

    dist: Path = dist_root(root)

    shutil.rmtree(dist, ignore_errors=True)
    (dist / "bin").mkdir(parents=True, exist_ok=True)
    (dist / "build").mkdir(parents=True, exist_ok=True)
    (dist / "run").mkdir(parents=True, exist_ok=True)

def cleanup_dist(root: Path, keep_dist: bool) -> None:

    if keep_dist:
        return

    shutil.rmtree(dist_root(root), ignore_errors=True)


def strip_ansi_codes(text: str) -> str:

    return ANSI_RE.sub("", text)


def parse_compile_timings(compile_stdout: str) -> dict[str, float]:

    clean: str = strip_ansi_codes(compile_stdout).replace("\r", "\n")
    timings: dict[str, float] = {}

    for match in TIMING_LINE_RE.finditer(clean):
        label: str = match.group(1)
        value: float = float(match.group(2))

        if label == "Thrust Compiler":
            timings["Compiler"] = value
        elif label == "Thrust Compiler - Frontend":
            timings["Frontend"] = value
        elif label.startswith("Thrust Compiler - Backend"):
            timings["Backend"] = value
        elif label == "Linking":
            timings["Linking"] = value

    return timings


def print_test_result(result: TestResult, root: Path, args: argparse.Namespace) -> None:

    relative: str = result.path.relative_to(tests_root(root)).as_posix()
    status: Literal['FAIL', 'PASS', 'SKIP'] = (
        "SKIP" if result.kind == "skip" else "PASS" if result.passed else "FAIL"
    )
    run_code: str = "-" if result.run_code is None else str(result.run_code)

    print(
        f"[{status}] {relative} "
        f"kind={result.kind} "
        f"compile={result.compile_code} "
        f"run={run_code} "
        f"time={result.elapsed:.2f}s "
        f"{result.message}",
        flush=True,
    )

    if args.show_timings and result.kind != "skip":
        timings: dict[str, float] = parse_compile_timings(result.compile_stdout)

        if timings:
            parts: list[str] = [
                f"{phase.lower()}={timings[phase]:.2f}ms"
                for phase in TIMING_PHASES
                if phase in timings
            ]

            print(f"[timings] {relative} {' '.join(parts)}", flush=True)


def print_running_test(test_path: Path, root: Path) -> None:
    relative: str = test_path.relative_to(tests_root(root)).as_posix()
    print(f"[RUNNING] {relative}", flush=True)


def print_failure_details(result: TestResult, root: Path) -> None:
    relative: str = result.path.relative_to(tests_root(root)).as_posix()

    print(f"\n--- {relative} ---")
    print(f"message: {result.message}")
    print(f"compile exit: {result.compile_code}")

    if result.run_code is not None:
        print(f"run exit: {result.run_code}")

    if result.compile_stdout.strip():
        print("\ncompile stdout:")
        print(result.compile_stdout.rstrip())

    if result.compile_stderr.strip():
        print("\ncompile stderr:")
        print(result.compile_stderr.rstrip())

    if result.run_stdout.strip():
        print("\nrun stdout:")
        print(result.run_stdout.rstrip())

    if result.run_stderr.strip():
        print("\nrun stderr:")
        print(result.run_stderr.rstrip())


def run_jit_test(
    test_path: Path,
    compiler: Path,
    root: Path,
    args: argparse.Namespace,
) -> TestResult:
    start: float = time.monotonic()
    identifier: str = test_identifier(test_path, root)
    build_dir: Path = dist_root(root) / "build" / identifier

    command: list[str] = [
        str(compiler),
        "-build-dir",
        str(build_dir),
        "-std",
        str(root / "std"),
    ]

    command.extend(args.compiler_arg)
    command.extend(["-jit", str(test_path.resolve())])

    try:
        result: subprocess.CompletedProcess[str] = subprocess.run(
            command,
            cwd=root,
            capture_output=True,
            text=True,
            timeout=args.compile_timeout,
        )
    except subprocess.TimeoutExpired as error:
        elapsed: float = time.monotonic() - start

        return TestResult(
            path=test_path,
            kind="jit",
            passed=False,
            compile_code=-1,
            run_code=None,
            elapsed=elapsed,
            message=f"jit timeout after {args.compile_timeout:.2f}s",
            compile_stdout=timeout_output(error.stdout),
            compile_stderr=timeout_output(error.stderr),
            run_stdout="",
            run_stderr="",
        )

    elapsed: float = time.monotonic() - start
    passed: bool = result.returncode == 0
    message: str = "ok" if passed else f"jit exited with status {result.returncode}"

    return TestResult(
        path=test_path,
        kind="jit",
        passed=passed,
        compile_code=result.returncode,
        run_code=None,
        elapsed=elapsed,
        message=message,
        compile_stdout=result.stdout,
        compile_stderr=result.stderr,
        run_stdout="",
        run_stderr="",
    )

def print_summary(results: list[TestResult], root: Path, args: argparse.Namespace) -> None:

    total: int = len(results)
    passed: int = sum(1 for result in results if result.passed)
    failed: int = total - passed
    positives: int = sum(1 for result in results if result.kind == "positive")
    c_transpiles: int = sum(1 for result in results if result.kind == "c-transpile")
    jits: int = sum(1 for result in results if result.kind == "jit")
    diagnostics: int = sum(1 for result in results if result.kind == "diagnostic")
    skipped: int = sum(1 for result in results if result.kind == "skip")

    print("\nTest report", flush=True)
    print(f"total: {total}", flush=True)
    print(f"passed: {passed}", flush=True)
    print(f"failed: {failed}", flush=True)
    print(f"positive: {positives}", flush=True)
    print(f"c-transpile: {c_transpiles}", flush=True)
    print(f"jit: {jits}", flush=True)
    print(f"diagnostic: {diagnostics}", flush=True)
    print(f"skipped: {skipped}", flush=True)

    failures: list[TestResult] = [result for result in results if not result.passed]

    if failures:
        print("\nFailures", flush=True)
        for result in failures:
            print_failure_details(result, root)

    if args.show_timing_summary:
        totals: dict[str, float] = {}
        counts: dict[str, int] = {}

        for result in results:
            if result.kind == "skip":
                continue

            for phase, value in parse_compile_timings(result.compile_stdout).items():
                totals[phase] = totals.get(phase, 0.0) + value
                counts[phase] = counts.get(phase, 0) + 1

        if totals:
            print("\nTiming summary (ms)", flush=True)

            for phase in TIMING_PHASES:
                if phase in totals:
                    count: int = counts[phase]
                    total: float = totals[phase]
                    average: float = total / count

                    print(
                        f"{phase}: total={total:.2f}ms ({total / 1000.0:.2f}s) "
                        f"average={average:.2f}ms ({average / 1000.0:.2f}s) (n={count})",
                        flush=True,
                    )


def main() -> int:

    args: argparse.Namespace = parse_args()
    root: Path = project_root()
    tests_dir: Path = tests_root(root)
    compiler: Path = compiler_path(args, root)
    runtime_build_succeeded: bool = True

    if not args.no_build and args.compiler is None:

        build_code, runtime_build_succeeded = build_compiler(root, args.force_arc_runtime_link)
        if build_code != 0:
            return build_code

    if not compiler.exists():
        print(f"compiler not found: {compiler}", file=sys.stderr)
        return 1

    arc_runtime_path: Path | None = (
        find_arc_runtime_static_library(compiler) if runtime_build_succeeded else None
    )
    args.arc_runtime_available = arc_runtime_path is not None

    if args.force_arc_runtime_link and not args.arc_runtime_available:
        print(
            f"ARC runtime static library '{arc_runtime_static_library_name()}' was not found next to the compiler or in THRUSTC_ARC_RUNTIME_LIB.",
            file=sys.stderr,
        )
        return 1

    if not args.arc_runtime_available:
        print(
            f"warning: ARC runtime static library '{arc_runtime_static_library_name()}' not found; ARC tests will be skipped.",
            file=sys.stderr,
            flush=True,
        )

    test_roots: list[Path] = discover_test_roots(tests_dir, args.filter, args.exclude_only)
    c_transpile_roots: list[Path] = discover_c_transpile_tests(
        tests_dir,
        args.filter,
        args.exclude_only,
    )
    jit_roots: list[Path] = discover_jit_tests(
        tests_dir,
        args.filter,
        args.exclude_only,
    )

    if not test_roots and not c_transpile_roots and not jit_roots:
        print("no tests found", file=sys.stderr)
        return 1

    prepare_dist(root)
    results: list[TestResult] = []

    try:

        for test_path in test_roots:
            print_running_test(test_path, root)

            result: TestResult = run_test(test_path, compiler, root, args)
            results.append(result)

            print_test_result(result, root, args)

            if args.fail_fast and not result.passed:
                break

        if not (args.fail_fast and results and not results[-1].passed):

            for test_path in c_transpile_roots:

                print_running_test(test_path, root)

                result = run_c_transpile_test(test_path, compiler, root, args)
                results.append(result)

                print_test_result(result, root, args)

                if args.fail_fast and not result.passed:
                    break

        if not (args.fail_fast and results and not results[-1].passed):

            for test_path in jit_roots:

                print_running_test(test_path, root)

                result = run_jit_test(test_path, compiler, root, args)
                results.append(result)

                print_test_result(result, root, args)

                if args.fail_fast and not result.passed:
                    break

        print_summary(results, root, args)

        return 0 if all(result.passed for result in results) else 1

    finally:
        cleanup_dist(root, args.keep_dist)


if __name__ == "__main__":

    raise SystemExit(main())
