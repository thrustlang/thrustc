# Changelog

All notable changes to the Thrust Compiler (thrustc) are documented here.

## [thrustc-x86_64-windows-msvc-v0.4.0] - 2026-12-26

### Bug Fixes
- **project**: Fix(project) Fixing linking issue on Windows build and dependecies installation issue on macos ([`35cc051`](https://github.com/thrustlang/thrustc/commit/35cc0511bf32341731494926404d54efcf861026))


### Features
- **frontend**: (feat(std),feat(llvm_codegen),feat(frontend)) Adding ARC std autodrop functionality, a ton of testing. ([`c6bf582`](https://github.com/thrustlang/thrustc/commit/c6bf5829328da74ac713f80abdd0b7ea71119e8e))
- **std**: Feat(std) Featuring v0.4.1 ([`caab57a`](https://github.com/thrustlang/thrustc/commit/caab57a7253ebea8b41038fd215d5c808803b6dd))


### Project
- **project**: Feat(project) Lowering to v0.4.0 for windows and macos releases. ([`8b50f32`](https://github.com/thrustlang/thrustc/commit/8b50f32886fde1d9868c69dc0af70132e2f6f6b4))


## [thrustc-x86_64-linux-ubuntu-v0.4.0] - 2026-12-25

### Bug Fixes
- Fix(llvm_codegen) ARC misaligning in rt weak handling ([`87cd054`](https://github.com/thrustlang/thrustc/commit/87cd054b869fa8dd4556d609ceb3f4d3de08d7d1))
- Fix(llvm_codegen) Fixing agressive optimization skip when --disable-default-optimization flag is not present. ([`5c6b75a`](https://github.com/thrustlang/thrustc/commit/5c6b75aa1c7a6d094252888a563beea8779489e6))
- **abi**: Fix(abi) Fixing a rare issue when the ABI split a u218 interger in two registers, however the callee doesnt expect that and crash. ([`b251814`](https://github.com/thrustlang/thrustc/commit/b251814ab80f8933ad7e03b548614afceea47863))
- **frontend**: Fix(frontend) Fixing duplicated functions in the same module ([`779b791`](https://github.com/thrustlang/thrustc/commit/779b7914117a6e9ad37d221afb2aa62d8b93a990))
- **abi**: Fix(abi) Fixing found issue when the a function receive a structure with 3 booleans and 2 float, resulting in malformed call arguments passing in System-V (fixed using a pointer to the real first call llvm index) ([`596cf4b`](https://github.com/thrustlang/thrustc/commit/596cf4ba3011df689b806cc9f9f069913dcfe575))
- **frontend**: Fix(frontend) Increasing type depth limit in type checker ([`f2ded1e`](https://github.com/thrustlang/thrustc/commit/f2ded1e0c2c05dce0252adb15192246adb5d720a))
- **frontend**: Fix(frontend) Adding a SharedModuleRegistry to save more ram between compilations. ([`2056e3d`](https://github.com/thrustlang/thrustc/commit/2056e3daf65af380a2bddad97c4b653b2ba05d2a))
- Fix(`frontend`) Fixing an issue found when the frontend does not evaluate correctly property deref when the source is RValue instead of LValue mandatory. ([`bc42316`](https://github.com/thrustlang/thrustc/commit/bc423164f36806c4df24846811518269219d9416))
- **frontend**: Fix(frontend) Removing unnecessary clones in the frontend. ([`ad6c98a`](https://github.com/thrustlang/thrustc/commit/ad6c98a444786eceeb36216e2b6c4d152e1da933))
- Fix(fronted) Accelerating std parsing and compilation in parallel workers. ([`a664b1d`](https://github.com/thrustlang/thrustc/commit/a664b1d6a1afc7368b1a89a9a40902aa8432086e))
- Fix(llvm_codegen) Fixing issues found when you use fixed arrays in the experimental `-safe` mode and hardening the arc tests. ([`2a9f9e4`](https://github.com/thrustlang/thrustc/commit/2a9f9e426e00bede7fcc1b31e8a78d2df8011e12))
- **project-visual**: Fix(project-visual) Adding an image separator above AI usage advertisement ([`e873bed`](https://github.com/thrustlang/thrustc/commit/e873bedfdc808cd5e2b2e1e1cdaa56bd0f006546))
- Fix(llvm_codegen) Fixing NativeVector type debug information generation. ([`c42d6e5`](https://github.com/thrustlang/thrustc/commit/c42d6e504255091d7908f8ca3af7b47939a7a691))
- **frontend**: (fix(frontend), fix(preprocessador), fix(llvm_backend), fix(project)) Short circuit logical gates, signed constant folding, operator precedence, and JIT imports

Logical && and || now build a conditional CFG in expression and return positions through the new short_circuit module, so the right operand is only evaluated when needed. Eager bitwise lowering is gone from the boolean operation path.

Cross module constants fold with wrapping and signed arithmetic. fold_signed receives the declared type signedness, so subtraction, division, shifts and comparisons keep the correct value at the module boundary instead of clamping negatives to zero.

Unary !, - and ~ bind looser than property and index postfix, making !a->b equal to !(a->b) and !a[i] equal to !(a[i]).

The JIT compiles the project import closure before running, so cross module calls and deallocators resolve, and it verifies unresolved external symbols before execution instead of jumping to address 0. Worker threads use 16 MB stacks. The runner gains a dedicated tests/jit phase that invokes thrustc -jit with only the root.

Tests: three short circuit cases, two precedence cases, two cross module negative constant cases, and three JIT cases for project imports, unused import bodies and cross module deallocators. Also remove the unused find_executable helper and walkdir dependency from thrustc_utils. ([`c8e27e2`](https://github.com/thrustlang/thrustc/commit/c8e27e21cdade3025f422ccc5351d32c51b5e7b9))
- **project**: Fix(project) Fix debug locations, module aliases, imported warnings, and async scheduling ([`0a66e7f`](https://github.com/thrustlang/thrustc/commit/0a66e7f7da0080b5ff52b7f70e003ac5f2e56f62))
- **llvm_backend**: Fix(llvm_backend) Add E0121 entrypoint-not-found diagnostic ([`2cda283`](https://github.com/thrustlang/thrustc/commit/2cda283fc5c6ceda97dc780e7b50567e6d18dd80))
- **llvm_backend**: Fix(llvm_backend) Fix metadata, TLS, symbol resolution, sanitizers, generics, and optimization ([`80bd42f`](https://github.com/thrustlang/thrustc/commit/80bd42f5b181fca228cc5c1cf9731080df6919b2))


### Documentation
- **project-visual**: Feat(project-visual) Add image to README under License section (#7)

<img width="264" height="84" alt="image"
src="https://github.com/user-attachments/assets/ababf4c1-a542-46b2-8b72-54a5098bfd40"
/> ([`3fc7632`](https://github.com/thrustlang/thrustc/commit/3fc7632a85bf98f51a4f920b52a9b94f23e7de97))


### Features
- **frontend**: Feat(frontend) Adding ASM validation to AT&T and Intel Syntax at the frontend level. ([`c36b8f2`](https://github.com/thrustlang/thrustc/commit/c36b8f28e7161f4cdaa5f5a8cb9b39150f5c565c))
- **frontend**: Feat(frontend) Adding a function assembler checker and name-based register usage validation in frontend level. ([`2b39f0f`](https://github.com/thrustlang/thrustc/commit/2b39f0f573c4bebd6c5fe5b526580ea8676e1c8d))
- **frontend**: (feat(frontend),feat(llvm_codegen)) Adding `@noSafeMath` attribute for math security manipulation per LLVM IR function. ([`e2ae1a0`](https://github.com/thrustlang/thrustc/commit/e2ae1a063291c29f79a9a2b80d0e278876a31887))
- **frontend**: Feat(frontend) Caching modules by path. ([`da48606`](https://github.com/thrustlang/thrustc/commit/da48606c1de8197cd8ba180e79b7ffbd9925e804))
- **frontend**: (feat(llvm_codegen),feat(frontend)) Showcasing an early version of Automatic Memory Referece Counter mechanism for automatic deallocation and memory safety. It is not fully complete yet. ([`98a4778`](https://github.com/thrustlang/thrustc/commit/98a47788ae8e9dcb48242fc0d9c5d380c6d77e97))
- **frontend**: (feat(frontend), feat(preprocessador), feat(llvm_backend), feat(std), feat(project)) Add -workers parallel compilation

The new -workers flag defaults to 4. AOT builds compile input files in parallel, each in its own compiler instance, and merge objects, sanitizers, output flags, and timings in input order before a single link. JIT ignores the flag, and importC, translate-c, a single input file, or -workers 1 fall back to serial.

Imported std modules compile in parallel waves until no new imports appear, and pending generic instantiations are reprocessed in parallel waves. The std registry uses Arc<RwLock<ModuleRegistry>> and the prepared library uses a keyed OnceLock<Mutex<HashMap<(root, version), Arc<StdLibrary>>>> built once by StdLibrary::prepare_std_library. Pending instantiations move from thread_local to a global Mutex, and logging serializes writes with a mutex.

inkwell LLVMString now implements Send and Sync; it owns an immutable LLVM message. The test runner gains test-compiler-args, test-expect-cli-error, and test-compile-only. tests/compiler-workers covers worker counts, multi file and many file builds, cross module generics, std heavy imports, optimization with debug, emission, and CLI rejections (18 tests). vector.thrust disables W0030 for its private ensureCapacity. ([`6cbd740`](https://github.com/thrustlang/thrustc/commit/6cbd740bdd823d032f066021dfa3565ae94d31e1))
- **std**: Feat(std) Add AES-CFB8, HMAC-MD5, PBKDF2, RSA, and X25519 with tests ([`1b9cdd7`](https://github.com/thrustlang/thrustc/commit/1b9cdd7f0f1b3478b144ee1c3359be48471a7086))


### Project
- **project**: Feat(project) Adding the ARC runtime vendoring in Github releases as a static lib. ([`4331445`](https://github.com/thrustlang/thrustc/commit/43314452549906bcc2e66e3b00e2dd854cd87c91))
- **project**: Feat(project) Pushing v0.4.0. ([`fb708ff`](https://github.com/thrustlang/thrustc/commit/fb708ffb47a02c2100e280b16373e61b1332ee49))


### Refactoring
- Refac(llvm_codegen) Removing unncessary function in dbg module. ([`b70ac7e`](https://github.com/thrustlang/thrustc/commit/b70ac7e8029be8d90c4cfa6d55b1acf840431e76))
- **llvm_backend**: (fix(frontend), fix(preprocessador), fix(std), refac(abi), refac(llvm_backend), refac(project)) Fixing linter SIMD coverage, standard library paths, and naming

Analyze NativeVector and qualified intrinsic calls in the linter.
Normalize the standard library root and print real preparation errors.
Rename ABI accessors and pending generics processing. ([`9132176`](https://github.com/thrustlang/thrustc/commit/9132176e941d1328c8aec68a4c18cd6b1bfb04d6))


## [thrustc-x86_64-macos-v0.3.1] - 2026-12-10

### Bug Fixes
- **project**: Fix(project) Back againt to 0.3.1 ([`596b934`](https://github.com/thrustlang/thrustc/commit/596b93474df145cf1549ac1fdd184b1e9a3036bc))


### Features
- **std**: Feat(std) Add async, mutex, TOML, random, and fix 64-bit literals ([`8da8e4e`](https://github.com/thrustlang/thrustc/commit/8da8e4e12f288c949b4cbb804f360e7926f902ab))


## [thrustc-aarch64-macos-v0.3.0] - 2026-12-10

### Bug Fixes
- **project**: Fix(project) Downgrading compiler to v0.3.0 ([`a140468`](https://github.com/thrustlang/thrustc/commit/a140468bcea2da875593d8485cd671dfb11ec355))


### Features
- **std**: ((feat(std)), (feat(project)), (feat(lsp))) Adding HTTPS/TLS, option setters, and x86_64 SIMD to httpx ([`89248f0`](https://github.com/thrustlang/thrustc/commit/89248f03f562242c87cc034cd48560235764d19f))


### Project
- **project**: Feat(project) Updating mimalloc to be able to override the heap implementation in C/C++ LLVM. ([`3a44a23`](https://github.com/thrustlang/thrustc/commit/3a44a2305c3341396a9aa0a405faf8b534ff88d0))


## [thrustc-x86_64-macos-v0.3.0] - 2026-12-08

### Features
- **std**: Feat(std) Bumping std v0.3.1. ([`dd89da6`](https://github.com/thrustlang/thrustc/commit/dd89da6a0eab06f53921edff042bec08365f1811))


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
• -workers [num|4] Number of worker threads used to compile files in parallel.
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
• -stop-at [lexing|parsing|scope-analysis|ast-verification|type-checking|general-analysis|attribute-checking|assembler-function-checking|linter|compiler-intrinsic-checking|compiler-callconventions-checking|codegen] Stop the compilation at specific stage.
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
• -safe Enable the ARC memory safety feature. Requires '-mode unstable'.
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
