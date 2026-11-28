# Changelog

All notable changes to the Thrust Compiler (thrustc) are documented here.

## [thrustc-x86_64-linux-ubuntu-v0.2.6] - 2026-11-28

### Documentation
- **doc**: (feat(lsp), refac(frontend), feat(doc)) Adding SIMD support to the language server

Add stable and unstable LSP configuration, SIMD completion and hover, E0001/E0060/E0061 diagnostics, CPU settings, syntax highlighting, and the updated spec pointer. ([`56cf384`](https://github.com/thrustlang/thrustc/commit/56cf384d833b0364a4ac4420ec803794db1a8f1b))
- **doc**: Feat(doc) Updating the syntax documentation submodule

Pick up the @simd and pointer cast comparison documentation. ([`07f4fed`](https://github.com/thrustlang/thrustc/commit/07f4fedc97fd9c6f640dbef517d9f160a4171f15))


### Features
- **std**: Feat(std) Adding tarray, collection conversions and hashmap snapshots ([`7aeb9ea`](https://github.com/thrustlang/thrustc/commit/7aeb9eaf5ee62ee3918119f8e192bd2fb2708226))
- **std**: (feat(std), fix(lsp)) Adding length aliases and qualified top-level definition resolution

Adds tstring::length and path::len, and restricts local definition fallbacks to unqualified or current-module references. ([`6ff5e33`](https://github.com/thrustlang/thrustc/commit/6ff5e334a5caf5d7f22d78e4ecb62661332d7f31))
- **frontend**: (feat(frontend), feat(preprocessador), feat(std), feat(lsp), feat(project-visual), feat(fuzzing), feat(project), feat(doc)) Adding deferred builtin diagnostics, renaming target builtins and removing elif

Give every compiler builtin an explicit BuiltinKind and defer compileError, compileWarning and staticAssert past @if pruning so discarded branches no longer fail; add introspection tests and style rules. Rename target builtins to isDebugBuild, isX86_64, isRiscV64, isPPC, isPPC64, isSystemZ and hasSysVABI across the compiler, std, tests, docs, highlighting, LSP and fuzz dicts with no aliases. Remove elif and @elif syntax from the lexer, tokens, parser and preprocessor, keeping else if and @else if; update the syntax documentation submodule pointer. ([`b372f01`](https://github.com/thrustlang/thrustc/commit/b372f01254303a8cdbcfbdf311e7a584cb9a8aa4))
- **std**: (refac(frontend), refac(doc), feat(std)) Move resolve helpers to resolve module, rename to build_qualified_*, and add path/file std modules ([`d40ed6e`](https://github.com/thrustlang/thrustc/commit/d40ed6ec0acac813f5683d008b21ba39c267d493))
- **std**: (feat(std), refac(std), feat(project)) Adding cstring utilities and migrating std CString logic

Add std::cstring with SearchResult, length, comparison, search, copy and termination helpers. Migrate tstring, hashmap, hashset and env to the shared CString primitives and update the affected tests. ([`2743c0c`](https://github.com/thrustlang/thrustc/commit/2743c0c6acfffac8ce5c195e57bc51d0a0f7dd5c))
- **frontend**: (feat(frontend), feat(lsp), feat(preprocessador), feat(std), feat(project)) Adding C macro recursion, redefinition, volatile support and runtime tests

Add hide-set macro expansion with recursion and parse depth limits, last-active macro redefinition, limited volatile metadata and access lowering, C runtime drivers and include shims, and the current LSP and standard library updates. ([`4847002`](https://github.com/thrustlang/thrustc/commit/4847002d47577fb7116919997be838bf444c2a89))
- **frontend**: (feat(abi), feat(std), feat(frontend), feat(preprocessador)) Adding x86_64 SIMD ABI support and std wrappers

Classify NativeVector sizes up to 512 bits, handle float-combine and integer-per-element values, gate @simd to unstable mode, and add the x86_64 std SIMD APIs with their ABI test fixtures. ([`94b9963`](https://github.com/thrustlang/thrustc/commit/94b996379293ebf6b9069d210c6fcd332c109933))


### Refactoring
- **lsp**: Refac(lsp) Extract lexing and default completion helpers, inline lookups

Moves text-scanning helpers into LSPLexing and static completion items into completion_default, inlines resolve_symbol_type and hover field lookups, and uses new() for LSPConfiguration. ([`892e024`](https://github.com/thrustlang/thrustc/commit/892e024e8bd8822343cedfd84baee4d25d8a78ef))
- **std**: Refac(std) Reorder tstring by size, inline lengthRaw into length and len ([`f748506`](https://github.com/thrustlang/thrustc/commit/f7485060103705368fa5f39724150f60c36189f0))
- **frontend**: Refac(frontend) Standardize getter prefixes and extract import lowering helpers ([`88eb537`](https://github.com/thrustlang/thrustc/commit/88eb5373fc30c2e191d66d87a7fc171f7318a6d1))
- **frontend**: Refac(frontend) Annotating the packed layout flag

Mark the non-natural alignment field as the LLVM packed case. ([`23f3ae4`](https://github.com/thrustlang/thrustc/commit/23f3ae4823bee50b0724349a3de3af35ef49d27c))
- **std**: Refac(std) Separating integer wrapping helpers ([`32ff784`](https://github.com/thrustlang/thrustc/commit/32ff7842625ba58f07a48ebc97a6722e8c4dfa1b))
- **doc**: Refac(doc) Removing the NativeVector mapping section

Leave LLVM_REFERENCE.md as a list of external LLVM resources. ([`af8a09a`](https://github.com/thrustlang/thrustc/commit/af8a09a54c7530c5966071ae9fcfc200ddd89da2))
- **doc**: Refac(doc) Rewriting the test runner README

Remove duplicated sections, normalize headings, and tighten the prose while keeping commands and behavior unchanged. ([`21c6ecf`](https://github.com/thrustlang/thrustc/commit/21c6ecf66ebb6537ed4ce49f6df7f1824a0f7319))
- **std**: Refac(std) Moving x86_64 SIMD intrinsic declarations to the header

Keep every intrinsic declaration before the wrapper functions so the low-level module has one stable declaration section. ([`6252ac8`](https://github.com/thrustlang/thrustc/commit/6252ac87fc4b11fcf920003243dd5e91d1a949f2))


## [thrustc-x86_64-windows-msvc-v0.2.5] - 2026-11-12

### Refactoring
- **fuzzing**: (refac(doc), refac(project-visual), refac(fuzzing)) Renaming the compiler guides and fixing their links

- Renaming the compiler guides to drop the COMPILER_ prefix

- Updating the README and continuous fuzzing links to the new names

- Rewriting the releasing guide around the current scripts and workflows ([`1747658`](https://github.com/thrustlang/thrustc/commit/1747658adb05fbb0fd12c90d4fcfa5057aefab1f))


---
*Thrust Compiler (thrustc) Changelog*

## Command Line
```console
Thrust Compiler

Usage: thrustc [-flags|--flags] [files..]

General Commands:

• -h, --help optional[opt|emit|print|code-model|
	reloc-model|sanitizer|symbol-linkage-strategy|
	denormal-floating-point-behavior|
	denormal-floating-point-32-bits-behavior] Show help message.
• -v, --version Show the version.
• --explain [E0001|W0001] Show the explanation of a compiler error or warning code.

Linkage flags:

• -link-with-clang [path/to/clang] Specifies the path for use of an external Clang for linking purpose.
• -link-with-gcc [path/to/gcc] Specifies GNU Compiler Collection (GCC) for linking purpose.
• -cc-args ["-lm;-lz"] Specifies arguments to forward to the active external linking compiler (Clang or GCC). Arguments are separated by spaces or semicolons.

Compiler flags:

• -build-dir Specify the compiler artifacts directory.
• -tools-dir Specify the compiler tools directory for search tools and expand compiler capatibilities.
• -target [x86_64] Set the target arquitecture.
• -target-triple [x86_64-pc-linux-gnu|x86_64-pc-windows-msvc] Set the target triple. For more information, see 'https://clang.llvm.org/docs/CrossCompilation.html'.
• -cpu [haswell|alderlake|ivybridge|pentium|pantherlake] It specify the CPU to optimize.
• -cpu-enable-features [sse2;cx16;sahf;tbm] It specify to enable certain CPU features to use.
• -cpu-disable-features [sse2;cx16;sahf;tbm] It specify to disable certain CPU features to use.
• -cpu-features [+sse2,+cx16,+sahf,-tbm] It overwrites the CPU features to use.
• -emit [llvm-bc|llvm-ir|asm|unopt-llvm-ir|unopt-llvm-bc|unopt-asm|obj|unchecked-pretty-ast|unchecked-ast|pretty-ast|ast|pretty-tokens|tokens] Compile the code into specified representation.
• -print [llvm-ir|unopt-llvm-ir|asm|unopt-asm|unchecked-pretty-ast|unchecked-ast|pretty-ast|ast|pretty-tokens|tokens] Displays the final compilation on standard output.
• -opt [O0|O1|O2|O3|Os|Oz] Optimization level.
• -stop-at [lexing|parsing|scope-analysis|ast-verification|type-checking|general-analysis|attribute-checking|linter|compiler-intrinsic-checking|compiler-callconventions-checking|codegen] Stop the compilation at specific stage.
• -reloc-model [static|pic|dynamic] Indicate how references to memory addresses and linkage symbols are handled.
• -code-model [small|medium|large|kernel] Define how code is organized and accessed at machine code level.
• -macos-version [15.0.0] Specify the MacOS SDK version.
• -ios-version [17.4.0] Specify the iOS SDK version.
• -cuda-version [2.0] Specify the Nvidia CUDA version.
• -jit Enable the use of the JIT compiler for code execution.
• -jit-libc [path/to/libc.so] Specify the C runtime to link for code execution via the JIT compiler.
• -jit-link [path/to/raylib.so] Specify, add, and link an external dynamic library for code execution via the JIT compiler.
• -jit-entry [main] Specify the entry point name for the JIT compiler.
• -jit-args ["--foo;bar"] Specifies the arguments passed to the program executed via the JIT compiler. Arguments are separated by spaces or semicolons.
• -abi [system-v|nvidia-cuda|webassembly] Configure the use of a specific ABI (Application Binary Interface) for code generation. This can affect how functions are called, how data is passed, and how the generated code interacts with other libraries and system components.
• -mode [stable|unstable] Enable or disable compiler features to limit to stable features only or add support to unstable features.
• -std [path/to/std] Set the standard library root path.
• -std-version [x.x.x] Set the standard library version to use.
• -dbg Enable generation of debug information (DWARF).
• -dbg-for-inlining Enable debug information specifically optimized for inlined functions.
• -dbg-for-profiling Emit extra debug info to support source-level profiling tools.
• -dbg-dwarf-version [v4|v5] Configure the Dwarf version for debugging purposes.
• --disable-abi Disable the ABI detection and utilization, which may lead to less optimized code but can be useful for debugging or targeting non-standard environments.
• --denormal-floating-point-behavior ["IEEE|preserve-sign-signature|transform-to-positive-zero|dynamic,IEEE|preserve-sign-signature|transform-to-positive-zero|dynamic"] Configure how denormal floating-point values are handled during calculations.
• --denormal-floating-point-32-bits-behavior ["IEEE|preserve-sign-signature|transform-to-positive-zero|dynamic,IEEE|preserve-sign-signature|transform-to-positive-zero|dynamic"] Configure how denormal 32-bit floating-point values are handled during calculations.
• --symbol-linkage-strategy [any|exact|large|samesize|noduplicates] Configure the symbol linkage merge strategy.
• --stack-protector It built a stack state guard that battles memory hacks and prevents memory corruptions.
• --sanitizer [address|hwaddress|memory|thread|memtag] Enable the specified sanitizer. Adds runtime checks for bugs like memory errors, data races and others, with potential performance overhead.
• --no-sanitize [bounds;coverage] Modifies certain code emissions for the selected sanitizer.
• --opt-passes [-p{passname,passname}] Pass a list of custom optimization passes. For more information, see: 'https://releases.llvm.org/17.0.1/docs/CommandGuide/opt.html#cmdoption-opt-passname'.
• --modificator-passes [loopvectorization;loopunroll;loopinterleaving;loopsimplifyvectorization;mergefunctions;callgraphprofile;forgetallscevinloopunroll;licmmssaaccpromcap=0;licmmssaoptcap=0;] Pass a list of custom modificator optimization passes.
• --target-triple-darwin-variant [arm64-apple-ios15.0-macabi] Specify the darwin target variant triple.
• --enable-ansi-color It allows ANSI color formatting in compiler diagnostics.

Disable compiler flags:

• --disable-frame-pointer Regardless of the optimization level, it omits the emission of the frame pointer.
• --disable-uwtable It omits the unwind table required for exception handling and stack tracing.
• --disable-direct-access-external-data It omits direct access to external data references, forcing all external data loads to be performed indirectly via the Global Offset Table (GOT).
• --disable-rtlib-got It omits the runtime library dependency on the Global Offset Table (GOT), essential when generating non-Position Independent Code (PIC) with ARM.
• --disable-safe-trapping-math It allow trapping math operations that can cause exceptions. Useful for floating-point operations.
• --disable-safe-math Disable safe math for integer operations (allows overflow and undefined behavior).
• --disable-default-optimizations It omits default optimization that occurs even without specified optimization.
• --disable-all-sanitizers Disable all sanitizers.
• --disable-all-cpu-features Disable the all CPU features.

C transpiler flags:

• --emit-c-bindings-thrust [header.h] Emit C bindings as a .thrust file and exit.
• --emit-c-bindings-out-dir [out/] Directory where generated bindings will be written.
• --emit-c-bindings-output [path/to/file.thrust] Explicit output file path for generated bindings.

• --import-c-include [path/] Add an include directory (-I) for importC.
• --import-c-system-include [path/] Add a system include directory (-isystem) for importC.
• --import-c-define [NAME[=VALUE]] Define a macro (-D) for importC.
• --import-c-undef [NAME] Undefine a macro (-U) for importC.
• --import-c-scope [main-only|transitive-no-system|transitive-all] Set the declaration import scope used by importC and emitted C bindings.
• --import-c-target [triple] Set the clang target triple for importC (--target=...).
• --import-c-sysroot [path/] Set the clang sysroot for importC (--sysroot=...).
• --import-c-std [c11|gnu11|c99|...] Set the C standard for importC (-std=...).
• --import-c-arg [<clang-arg>] Append a raw clang argument for importC.

• --translate-c-to-thrust [file.c] Translate a C source file into a .thrust file and exit. Can be repeated.
• --translate-c-include [path/] Add an include directory (-I) for translateC.
• --translate-c-system-include [path/] Add a system include directory (-isystem) for translateC.
• --translate-c-define [NAME[=VALUE]] Define a macro (-D) for translateC.
• --translate-c-undef [NAME] Undefine a macro (-U) for translateC.
• --translate-c-target [triple] Set the clang target triple for translateC (--target=...).
• --translate-c-sysroot [path/] Set the clang sysroot for translateC (--sysroot=...).
• --translate-c-std [c11|gnu11|c99|...] Set the C standard for translateC (-std=...).
• --translate-c-arg [<clang-arg>] Append a raw clang argument for translateC.
• --translate-c-out-dir [out/] Directory where translated .thrust files will be written.
• --translate-c-output [path/to/file.thrust] Explicit output file path for a single translated C input.

Warning compiler flags:

• --disable-warnings  W0001;W0005;W0010 Disable the specified warnings.
• --disable-all-warnings Disable all the general and specific warnings.

Other compiler flags:

• --quiet Suppress compiler progress and timing output while preserving diagnostics.
• --debug-clang-command Displays the generated command for Clang in the phase of linking.
• --debug-gcc-command Displays the generated command for GCC in the phase of linking.
• --export-compiler-errors Export compiler error diagnostics to files.
• --export-compiler-warnings Export compiler warning diagnostics to files.
• --export-diagnostics-path [diagnostics/] Specify the path where diagnostic files will be exported.
• --clean-exported-diagnostics Clean the exported diagnostics directory.
• --clean-build Clean the compiler build folder that holds everything.
• --clean-tokens Clean the compiler folder that holds the lexical analysis tokens.
• --clean-assembler Clean the compiler folder containing emitted assembler.
• --clean-llvm-ir Clean the compiler folder containing the emitted LLVM IR.
• --clean-llvm-bitcode Clean the compiler folder containing emitted LLVM bitcode.
• --clean-objects Clean the compiler folder containing emitted object files.
• --dump-compiler-version It writes the compiler version into flat .txt file, named as 'COMPILER_VERSION.txt'.
• --no-obfuscate-archive-names Stop generating name obfuscation for each file; this does not apply to the final build.
• --no-obfuscate-ir Stop generating name obfuscation in the emitted IR code.
• --print-targets Show the current target supported.
• --print-supported-cpus Show the current supported CPUs for the current target.
• --print-host-target-triple Show the host target triple.
• --print-host-cpu-features Show the host CPU features used by the compiler.
• --print-opt-passes Show all available optimization passes through '--opt-passes=p{passname, passname}'.
```
