# Changelog

All notable changes to the Thrust Compiler (thrustc) are documented here.

## [thrustc-x86_64-linux-ubuntu-v0.3.0] - 2026-12-07

### Bug Fixes
- **frontend**: Fix(frontend) Updating macro table style ([`0138c78`](https://github.com/thrustlang/thrustc/commit/0138c7860edfc82c616d217d15926eb203a74af9))
- **frontend**: Fix(frontend): zero-clone substitution paths and single-pass template split in monomorphization

thrustc_generics borrows where it used to clone. substitute_ast takes &Ast, FixedArray metadata is rebuilt fresh, fingerprint keys borrow &str, and SolveResult drops its Clone derive.

thrustc_generics_monomorphization keeps a lightweight DeallocatorMetadata list (new metadata.rs) instead of cloning the whole Vec<Ast> per file. resolve_generics splits templates from remaining nodes in one pass, so nothing gets scanned twice. The deallocator lookup runs over metadata with an owned ty, and file_path is borrowed.

thrustc_parser: deallocator derive wiring follows the new metadata-based lookup.

std: readAll/writeAll renames plus readAllToPath/writeAllToPath, readBytesInnerImplementation/writeBytesInnerImplementation in websocket, and the InKey/InIndex verify helpers (JsonKindInKeyIs, JsonKindInIndexIs, keyExists, nullInKeyIs, nullInIndexIs, isValidNumber). json_pointer carries an RFC 6901 header comment, and process.thrust uses Allman indentation. Tests updated to match. Verified: generics 70/70, json 50/50. ([`c0e6ccf`](https://github.com/thrustlang/thrustc/commit/c0e6ccffab0b29f26e0ae8e6a6fb5da3c9618b3d))
- **doc**: Fix(doc) Clarifying more 'what problem the language solves'.

Clarified the description of Thrust's functionality and improvements over C APIs. ([`7382752`](https://github.com/thrustlang/thrustc/commit/73827527435f136a342ebf3ef61a639972afa2db))


### Features
- **std**: (feat(std), refac(std)) TLS support, TCP timeouts, and descriptive renames in v0.3.0

New net/tls.thrust with TLS client and server handshake, plus tests under tests/std/net/tls. New SSL bindings in ffi/c/openssl.thrust: SNI and version constants, sslCtrl, sslCtxCtrl, sslSet1Host, verify path helpers, quiet shutdown. TCP gains connectWithTimeout, setReadTimeout and setWriteTimeout, with tests under tests/std/net/httpx. New net/httpx.thrust HTTP client with its test suite. The test runner links -lssl and -lcrypto for openssl tests.

Renames: cstring termination helpers are now endItWithNullByteWithoutMoreCapacity, setNullTerminator and isNullTerminatedBeforeEnd, with env and test callsites updated. json makeNode is now createNode. random ensureRandomInitialized is now ensureIfRandomIsInitializedCorrectly. vector and vecdeque ensureCapacity are private. httpx parses Content-Length with int::U64_MAX and drops a dead overflow check. WEBSOCKET_GUID carries an RFC 6455 comment. md5 docs say hash instead of fingerprint. ([`b2b0a4b`](https://github.com/thrustlang/thrustc/commit/b2b0a4b67ab5282dfdb162705c6bf50adff06dcc))
- **std**: Feat(std) Bumping early v0.3.0 std. ([`2e29bd4`](https://github.com/thrustlang/thrustc/commit/2e29bd4e6845030f59ef1cc15cbab9ace7cf0b0a))
- **std**: Feat(std): new json and codec modules, vector collect family, twins and renames

Adds the json module (parser, value, serialization and helpers) with tests, plus codec modules base64url, crc32, hex, hmac_sha256 and sha256 with their tests.

Adds a collect family to vector (collect, collectIterator, collectTArray, collectVector) with tests.

Adds duplicated-body len and length twins next to getLength in vector, vecdeque, tarray, stack and queue, get twins next to at in vector, vecdeque and tarray, and encodedLen and decodedLen twins in base64, base64url and hex.

Hardens base64 decode padding checks and documents crc32, hmac_sha1, hmac_sha256 and md5 with plain-language headers and source links.

Renames fileTimeToUnix to fileTimeToUnixTime, writeAllBytesCore to writeAllBytesInnerFunctionality and openFileCore to openFileInnerFunctionality in file.thrust. ([`a88ebaa`](https://github.com/thrustlang/thrustc/commit/a88ebaa1bc1496d23f3991f086535ad1be5bf08e))
- **std**: Feat(std): new net, codec and cryptography modules plus renames and len variants

Adds std::net (socket, tcp, udp, websocket), std::codec (base64) and std::cryptography (sha1, sha256, md5, hmac) modules. Renames allocateZeroedMemory to allocateInitializedMemory, ensureInit to initSocket, createSockaddr to createSocketAddress and tcp writeAll to writeAllBytes. Adds encodedLen and decodedLen variants in base64. Also includes pending parser, preprocessor, generics and linter changes plus E0019 to E0001 for empty compile-time branches. ([`35aef91`](https://github.com/thrustlang/thrustc/commit/35aef915ae5f248c2b5bf9f2069be5d782a6512b))
- **std**: Feat(std) Adding the error and result modules with try and finally helpers.

Result lives in std::result as a generic Result[T, E] container. std::error reuses it with a global ErrorKind taxonomy aligned with file::FileErrorKind, plus fromErrno, lastOsError, setError, clearError and the tryCatch helpers driven by arbitrary arguments. Adds 15 error tests and 10 result tests. ([`904c396`](https://github.com/thrustlang/thrustc/commit/904c3960af3e041441a5e978a09f64e1305d7d72))
- **std**: (refac(lsp), refac(frontend), refac(preprocessador), refac(llvm_backend), feat(std), feat(project), refac(fuzzing), refac(project-visual)) Adding Rc/Arc runtime with derived deallocators, automatic releases and std rt modules

LSP (thrustc_lsp):
- New lexing.rs centralizes all text-scanning helpers in LSPLexing, grouped in
  name-based impl blocks ordered largest to smallest, with #[inline] on the
  tiniest functions.
- New completion_default.rs holds every static completion pusher (builtins,
  keywords, types, attributes, templates) plus local copies of the push_item
  and push_symbol primitives.
- Inlined resolve_symbol_type and the hover field/enum lookups into commented
  {} blocks; definition locations resolve through LSPLexing.
- LSPConfiguration drops impl Default in favor of the new() constructor
  convention; editor-facing renames in frontend (compilation_issue_to_editor_
  diagnostic, extract_and_reinterpret_unstable_std_import_issues) and server
  (read_message_event).
- Navigation regression tests for qualified types, aliases, constants, enums
  and statics.

Frontend/parser (thrustc_parser):
- New toplevel/derive/deallocator.rs with build_function_deallocator, which
  synthesizes __derived_drop_<Struct> field by field behind
  CompileTimeIf(HasDeallocator) using DeallocatorOf hooks and indirect calls.
- RuntimeDealloc attribute wiring in global_struct, attributes and builtins.

Linter (thrustc_linter):
- New ub/ module: warning.rs (UBFound), rule.rs (UndefinedBehaviorRule trait
  with get_issue_code) and rt_rules.rs (RuntimeHandler with identify and
  get_clone_hint, plus Copy/Return/Assignment rules).
- analyze_possible_undefined_behavior extracted in lib.rs; new
  ub_runtime_handle_* tests.

LLVM backend (thrustc_llvm_codegen):
- New rt.rs (RtRuntime, declare_release_function, emit_release_call,
  is_runtime_dealloction_type) and rt_dealloc.rs (RTPendingRelease,
  release_from with pop, release_expand_from peeking without pop).
- codegen, context, branch_context, loops and struct expressions track rt
  scopes and emit releases on scope exit, break/continue and return.

Standard library (std):
- New v0.2.7 rt/ modules: rc.thrust and arc.thrust with automatic
  retain/release, derived and explicit deallocators.

Project/tests/tooling:
- New tests/rt suite (Rc/Arc scopes, collections, generics, break/continue,
  early return), current_module_path introspection tests, atomic fence tests
  and linter UB tests; run-tests.py and README updates.
- generics-monomorphization deallocator builtins; callconventions renamed to
  call_conventions; Cargo.lock refresh.
- Fuzz dictionaries updated with the new tokens; editor grammars refreshed.

Note: the spec submodule has local uncommitted content and is left untouched. ([`2ed11ac`](https://github.com/thrustlang/thrustc/commit/2ed11ac2b58b3655e43f61cbfbe5630700e04b62))


### Refactoring
- **preprocessador**: Refac(preprocessador) Rename private std_library helpers to descriptive names

ensure_parsed is now ensure_std_is_parsed_one_time_without_recursion, find_std_module_building is now find_std_module_while_building_std_itself, ensure_built is now ensure_whole_std_is_built, and collect_compileable is now collect_compileable_folder_import. Long names wrapped their callsites. No behavior change. Verified: cargo build -p thrustc_preprocessor, cargo test -p thrustc_preprocessor std_library (2 passed). ([`c7d69f8`](https://github.com/thrustlang/thrustc/commit/c7d69f8ccc86056d9cc976ebd9c1fc07e6376e91))
- **std**: Refac(std), fix(frontend), feat(tests), perf(heap): json split, timing report, mimalloc

Splits the JSON core types: JsonFile moves to std/v0.2.7/json/json_file.thrust and JsonNode to json_node.thrust, with imports and tests rewired. Renames json_verify checks to InIndex/InKey forms and documents crc32, hmac_sha1, hmac_sha256 and md5 with plain-language headers plus encodedLen/decodedLen twins.

Renames process pipe readers to readAllWindowsPipe, readAllUnixPipe and readAllUnixDescriptor, file helpers to writeAllBytesInnerFunctionality/openFileInnerFunctionality and fileTimeToUnixTime, and adds len/length twins in collections.

Fixes cross-module nested struct field resolution in decompose_struct_property by reading field_names/fields from Type::Struct and keeping the name lookup as fallback. currentCallLocation now resolves with std::path::absolute and reports E0019 when it cannot.

Adds --show-timings and --show-timing-summary to run-tests.py, accumulates frontend/backend per file through finish_file_times, fixes the Finished time formatting, and switches the heap allocator to mimalloc 0.1.52 with alloc_zeroed/realloc while keeping the memory limit accounting. ([`015d503`](https://github.com/thrustlang/thrustc/commit/015d5036e60cd745f6c18787fd8d2934db017bb6))
- **frontend**: (refac(parser), refac(frontend), refac(preprocessador), refac(std), refac(project), refac(fuzzing)) Encapsulate generics solvers, conditional parsing helpers and preprocessor Symbol

Generics (thrustc_generics):
- solve becomes solve_generic_call and solve_explicit becomes
  solve_explicit_generic_arguments_only; re-export and 10 call sites updated.

Parser conditionals (thrustc_parser):
- statements/compiletime_conditional warning cleanup, branch helpers
  reordered largest to smallest, parse_branch_discarded becomes
  parse_discarded_branch, evaluate_condition widened from pub(crate) to pub.
- derive/deallocator hosts build_function_deallocator.

AST verifier (thrustc_ast_verifier):
- External declaration check becomes check_top_level_ast with actionable help
  plus a note carrying the first declaration location, simplified find_map
  match arms, and the ExternalFunctionDeclaration alias.

Preprocessor (thrustc_preprocessor):
- signatures::Symbol encapsulated behind new plus #[inline] getters
  (get_name, get_signature, get_variant, is_public); literals and reads
  migrated across submodule parsing, imports and the LSP.
- Conditional declaration helpers (parse_conditional_top_level_declaration,
  skip helpers) reordered by size; DeclarationPass becomes
  DeclarationPassMode with documented variants; skip_import inlined and its
  unused import removed.

LLVM backend (thrustc_llvm_codegen):
- RTPendingRelease, release_expand_from without consuming scopes,
  declare_release_function, is_runtime_dealloction_type hook renames.

Standard library and tests:
- time renames (TryDurationFromSecsF64, isDurationZero) and threads/time ffi
  modules; new generics, atomics and time tests; run-tests updates. ([`8678d60`](https://github.com/thrustlang/thrustc/commit/8678d60e9dccad3ecf4a1203fa21e8d423b628fb))
- **frontend**: (refac(lsp), refac(frontend), refac(preprocessador), refac(std)) Encapsulate preprocessor Symbol and rename LSP converters

Preprocessor signatures (thrustc_preprocessor):
- Symbol fields are now private with #[inline] getters get_name, get_signature
  and get_variant plus is_public for the bool, and a new() constructor.
- All 14 Symbol literals become Symbol::new calls across submodule_parsing
  and import_c.
- Every field read becomes a getter call: module, parser, typegeneration,
  expressions, external table, import synthesis and the LSP converters.
- ModuleRegistry::find becomes find_module.

LSP (thrustc_lsp):
- convert_module_symbol becomes
  convert_preprocessor_module_symbol_to_lsp_symbol, convert_imported_module
  becomes convert_preprocessor_module_to_lsp_module, convert_module_function
  becomes convert_preprocessor_function_symbol_to_lsp_function_symbol, and
  analyze_imported_modules becomes analyze_and_transform_imported_modules.
- definition, completion and analysis updated to the new converter names.

Toolchain runtime (thrustc_llvm_codegen):
- RtPendingRelease becomes RTPendingRelease; release_peek_from becomes
  release_expand_from without behavior changes.

Misc:
- Blank line after splitMix64 in std random; std-library unstable list
  formatting. ([`4db398d`](https://github.com/thrustlang/thrustc/commit/4db398d252a10d4935d00646060775d40915c6e3))
- **std**: Refac(std) Rewriting Rc and Arc header comments in plain words

Shortens the rt module headers without dropping any fact: box layout, move on copy, clone/retain to share, last release frees. ([`520f716`](https://github.com/thrustlang/thrustc/commit/520f716363c7e6ba76b0487a43dfae328ad4ff2c))
- **preprocessador**: Refac(preprocessador) Point spec at typeInfo metadata documentation

Updates the spec submodule pointer to include the typeInfo script format and isStructTypeFromModule docs consumed by std::debug. ([`546a793`](https://github.com/thrustlang/thrustc/commit/546a793211744a992ddba49b8e9cc4748664bb1f))
- **frontend**: (refac(llvm_backend), refac(lsp), refac(frontend), refac(std)) Encapsulate CPU target, rename generic key helpers and document debug typeInfo

llvm_backend: privatize LLVMTargetCPU fields, add new/is/get/get_mut/set, use constructor in LLVMBackend, rename set_processador_features to set_cpu_features. lsp: update cpu_features setter call sites in cli and lsp config. frontend: rename type_fingerprint to type_hash_fingerprint, type_env_fingerprint to get_type_env_hash_fingerprint, instantiation_key to get_key; inline build_enum_data at both call sites, remove helper and unused BuiltinValue import. std: document typeInfo script protocol with l/v/C header shapes and per-field headerCursor parsing comments in debug.thrust. ([`146b950`](https://github.com/thrustlang/thrustc/commit/146b95071dfdf4e2491d987ae09a599a1adee005))


## [thrustc-x86_64-windows-msvc-v0.2.6] - 2026-11-28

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
