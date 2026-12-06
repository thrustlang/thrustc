/*

    Copyright (C) 2026  Stevens Benavides

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <https://www.gnu.org/licenses/>.

*/

use std::collections::HashSet;

use serde_json::Value;

use crate::analysis::{CompletionKind, Symbol};

pub fn push_builtins(items: &mut Vec<Value>, seen: &mut HashSet<String>) {
    self::push_item(
        items,
        seen,
        "halloc",
        CompletionKind::Function,
        "builtin",
        Some("halloc($0)"),
    );
    self::push_item(
        items,
        seen,
        "abiSizeOf",
        CompletionKind::Function,
        "builtin",
        Some("abiSizeOf($0)"),
    );
    self::push_item(
        items,
        seen,
        "bitSizeOf",
        CompletionKind::Function,
        "builtin",
        Some("bitSizeOf($0)"),
    );
    self::push_item(
        items,
        seen,
        "abiAlignOf",
        CompletionKind::Function,
        "builtin",
        Some("abiAlignOf($0)"),
    );
    self::push_item(
        items,
        seen,
        "memcpy",
        CompletionKind::Function,
        "builtin",
        Some("memcpy($0)"),
    );
    self::push_item(
        items,
        seen,
        "memmove",
        CompletionKind::Function,
        "builtin",
        Some("memmove($0)"),
    );
    self::push_item(
        items,
        seen,
        "memset",
        CompletionKind::Function,
        "builtin",
        Some("memset($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArg",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArg($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgs",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgs($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgsStart",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgsStart($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgsCopy",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgsCopy($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgsEnd",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgsEnd($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgFrom",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgFrom($0)"),
    );
    self::push_item(
        items,
        seen,
        "arbitraryArgsCount",
        CompletionKind::Function,
        "builtin",
        Some("arbitraryArgsCount($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicStore",
        CompletionKind::Function,
        "builtin",
        Some("atomicStore($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicAdd",
        CompletionKind::Function,
        "builtin",
        Some("atomicAdd($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicSubtract",
        CompletionKind::Function,
        "builtin",
        Some("atomicSubtract($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicAnd",
        CompletionKind::Function,
        "builtin",
        Some("atomicAnd($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicNand",
        CompletionKind::Function,
        "builtin",
        Some("atomicNand($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicOr",
        CompletionKind::Function,
        "builtin",
        Some("atomicOr($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicXor",
        CompletionKind::Function,
        "builtin",
        Some("atomicXor($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicSignedMaximum",
        CompletionKind::Function,
        "builtin",
        Some("atomicSignedMaximum($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicSignedMinimum",
        CompletionKind::Function,
        "builtin",
        Some("atomicSignedMinimum($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicUnsignedMaximum",
        CompletionKind::Function,
        "builtin",
        Some("atomicUnsignedMaximum($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicUnsignedMinimum",
        CompletionKind::Function,
        "builtin",
        Some("atomicUnsignedMinimum($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicCompareAndSwap",
        CompletionKind::Function,
        "builtin",
        Some("atomicCompareAndSwap($0)"),
    );
    self::push_item(
        items,
        seen,
        "atomicFence",
        CompletionKind::Function,
        "builtin",
        Some("atomicFence($0)"),
    );

    for builtin in [
        "sizeOf",
        "alignOf",
        "file",
        "fileLine",
        "currentFuncName",
        "currentCallLocation",
        "currentModulePath",
        "staticAssert",
        "compileError",
        "compileWarning",
        "isSigned",
        "isUnsigned",
        "isInteger",
        "isFloat",
        "isBool",
        "isChar",
        "isPointer",
        "isArray",
        "isFixedArray",
        "isStruct",
        "isVoid",
        "isConst",
        "isNumeric",
        "isFunction",
        "typeWidth",
        "fieldCount",
        "fixedArraySize",
        "isSameType",
        "isPtrLike",
        "isFixedArrayOfSize",
        "compilerVersion",
        "isDebugBuild",
        "stringLength",
        "targetOS",
        "targetArch",
        "targetVendor",
        "targetAbi",
        "targetTriple",
        "isLinux",
        "isWindows",
        "isDarwin",
        "isApple",
        "isAix",
        "isUnix",
        "isBSD",
        "isFreeBSD",
        "isNetBSD",
        "isOpenBSD",
        "isAndroid",
        "isIOS",
        "isSolaris",
        "isHaiku",
        "isWasm32",
        "isWasm64",
        "is64Bit",
        "is32Bit",
        "isBigEndian",
        "isLittleEndian",
        "isX86",
        "isX86_64",
        "isArm",
        "isAarch64",
        "isRiscV64",
        "isPPC",
        "isPPC64",
        "isMips64",
        "isSystemZ",
        "isLoongarch64",
        "isWasm",
        "isElf",
        "isMachO",
        "isCoff",
        "hasPosixThreads",
        "hasSysVABI",
        "pointerWidth",
        "isizeWidth",
        "usizeWidth",
        "pointerAlign",
        "maxAlignment",
        "targetCPU",
        "targetCpuFeatures",
        "hasFeature",
        "hostOsName",
        "hostArch",
        "hostEndian",
        "currentTimestamp",
        "processorCount",
        "hostName",
    ] {
        self::push_item(
            items,
            seen,
            builtin,
            CompletionKind::Function,
            "compiler builtin",
            Some(&format!("{}($0)", builtin)),
        );
    }
}

pub fn push_attributes(items: &mut Vec<Value>, seen: &mut HashSet<String>, unstable: bool) {
    self::push_item(
        items,
        seen,
        "@heap",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@dealloc",
        CompletionKind::Keyword,
        "attribute",
        Some("@dealloc"),
    );
    self::push_item(
        items,
        seen,
        "@deallocator",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@extern",
        CompletionKind::Keyword,
        "attribute",
        Some("@extern(\"$0\")"),
    );
    self::push_item(
        items,
        seen,
        "@arbitraryArgs",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@noArgCount",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@public",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@entrypoint",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@minSize",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@noInline",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@alwaysInline",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@inline",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@hot",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@safeStack",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@weakStack",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@strongStack",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@preciseFloatingPoint",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@convention",
        CompletionKind::Keyword,
        "attribute",
        Some("@convention(\"$0\")"),
    );
    self::push_item(
        items,
        seen,
        "@noUnwind",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@noReturn",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@packed",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@optFuzzing",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@align",
        CompletionKind::Keyword,
        "attribute",
        Some("@align($0)"),
    );
    self::push_item(
        items,
        seen,
        "@linkage",
        CompletionKind::Keyword,
        "attribute",
        Some("@linkage(\"$0\")"),
    );
    self::push_item(
        items,
        seen,
        "@pure",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@cuda",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@thunk",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@constructor",
        CompletionKind::Keyword,
        "attribute",
        None,
    );
    self::push_item(
        items,
        seen,
        "@destructor",
        CompletionKind::Keyword,
        "attribute",
        None,
    );

    if unstable {
        self::push_item(
            items,
            seen,
            "@simd",
            CompletionKind::Keyword,
            "attribute",
            None,
        );
    }
}

pub fn push_types(items: &mut Vec<Value>, seen: &mut HashSet<String>, unstable: bool) {
    self::push_item(
        items,
        seen,
        "const",
        CompletionKind::Keyword,
        "type qualifier",
        None,
    );
    self::push_item(
        items,
        seen,
        "s8",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "s16",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "s32",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "s64",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "ssize",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "u8",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "u16",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "u32",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "u64",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "u128",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "usize",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "f32",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "f64",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "f128",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "f80",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "fppc_128",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "bool",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "char",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "CString",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "CNString",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "ptr",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "void",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "addr",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    self::push_item(
        items,
        seen,
        "array",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
    if unstable {
        self::push_item(
            items,
            seen,
            "NativeVector",
            CompletionKind::TypeParameter,
            "type",
            Some("NativeVector[${1:f32}; ${2:4}]"),
        );
    }
    self::push_item(
        items,
        seen,
        "Fn",
        CompletionKind::TypeParameter,
        "type",
        None,
    );
}

pub fn push_statement_keywords(items: &mut Vec<Value>, seen: &mut HashSet<String>) {
    self::push_item(items, seen, "var", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "const",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "static",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "struct",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "enum",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "type",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "return",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(items, seen, "if", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "else",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(items, seen, "for", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "while",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "loop",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "break",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "breakall",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "continue",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "continueall",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "defer",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "@if",
        CompletionKind::Keyword,
        "compile-time conditional",
        Some("@if(${1:condition}) $0"),
    );
}

pub fn push_top_level_templates(items: &mut Vec<Value>, seen: &mut HashSet<String>) {
    self::push_item(
        items,
        seen,
        "main-fn",
        CompletionKind::Snippet,
        "template",
        Some("fn main() s32 @public {\n    $0\n\n    return 0;\n}"),
    );
    self::push_item(
        items,
        seen,
        "fn-template",
        CompletionKind::Snippet,
        "template",
        Some("fn ${1:name}(${2:args}) ${3:void} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "public-fn",
        CompletionKind::Snippet,
        "template",
        Some("fn ${1:name}(${2:args}) ${3:void} @public {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "struct-template",
        CompletionKind::Snippet,
        "template",
        Some("struct ${1:Name} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "generic-struct",
        CompletionKind::Snippet,
        "template",
        Some("struct ${1:Name} [${2:T}] {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "enum-template",
        CompletionKind::Snippet,
        "template",
        Some("enum ${1:Name} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "type-alias",
        CompletionKind::Snippet,
        "template",
        Some("type ${1:Name} = ${2:u32};"),
    );
    self::push_item(
        items,
        seen,
        "const-template",
        CompletionKind::Snippet,
        "template",
        Some("const ${1:NAME}: ${2:type} = ${3:value};"),
    );
    self::push_item(
        items,
        seen,
        "static-template",
        CompletionKind::Snippet,
        "template",
        Some("static ${1:name}: ${2:type} = ${3:value};"),
    );
    self::push_item(
        items,
        seen,
        "directive-template",
        CompletionKind::Snippet,
        "template",
        Some("directive \"${1:--disable-warnings=W0000}\";"),
    );
    self::push_item(
        items,
        seen,
        "compiletime-if",
        CompletionKind::Snippet,
        "template",
        Some("@if(${1:condition}) {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "compiletime-if-else",
        CompletionKind::Snippet,
        "template",
        Some("@if(${1:condition}) {\n    $2\n} @else {\n    $0\n}"),
    );
}

pub fn push_top_level_keywords(items: &mut Vec<Value>, seen: &mut HashSet<String>) {
    self::push_item(
        items,
        seen,
        "fn",
        CompletionKind::Keyword,
        "function declaration",
        None,
    );
    self::push_item(
        items,
        seen,
        "struct",
        CompletionKind::Keyword,
        "structure declaration",
        None,
    );
    self::push_item(
        items,
        seen,
        "enum",
        CompletionKind::Keyword,
        "enum declaration",
        None,
    );
    self::push_item(
        items,
        seen,
        "type",
        CompletionKind::Keyword,
        "type alias",
        None,
    );
    self::push_item(
        items,
        seen,
        "const",
        CompletionKind::Keyword,
        "constant declaration",
        None,
    );
    self::push_item(
        items,
        seen,
        "static",
        CompletionKind::Keyword,
        "static declaration",
        None,
    );
    self::push_item(
        items,
        seen,
        "import",
        CompletionKind::Keyword,
        "module import",
        None,
    );
    self::push_item(
        items,
        seen,
        "intrinsic",
        CompletionKind::Keyword,
        "compiler intrinsic",
        None,
    );
    self::push_item(
        items,
        seen,
        "directive",
        CompletionKind::Keyword,
        "compiler directive",
        None,
    );
    self::push_item(
        items,
        seen,
        "@if",
        CompletionKind::Keyword,
        "compile-time conditional",
        Some("@if(${1:condition}) $0"),
    );
}

pub fn push_statement_templates(items: &mut Vec<Value>, seen: &mut HashSet<String>) {
    self::push_item(
        items,
        seen,
        "for-loop",
        CompletionKind::Snippet,
        "template",
        Some("for var ${1:i}: usize = 0; ${1:i} < ${2:limit}; ${1:i} = ${1:i} + 1; {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "while-loop",
        CompletionKind::Snippet,
        "template",
        Some("while ${1:condition} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "loop-block",
        CompletionKind::Snippet,
        "template",
        Some("loop {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "if-block",
        CompletionKind::Snippet,
        "template",
        Some("if ${1:condition} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "if-else",
        CompletionKind::Snippet,
        "template",
        Some("if ${1:condition} {\n    $2\n} else {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "else-if-block",
        CompletionKind::Snippet,
        "template",
        Some("else if ${1:condition} {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "defer-block",
        CompletionKind::Snippet,
        "template",
        Some("defer {\n    $0\n}"),
    );
    self::push_item(
        items,
        seen,
        "var-template",
        CompletionKind::Snippet,
        "template",
        Some("var ${1:name}: ${2:type} = ${3:value};"),
    );
    self::push_item(
        items,
        seen,
        "infer-var",
        CompletionKind::Snippet,
        "template",
        Some("var ${1:name} := ${2:value};"),
    );
    self::push_item(
        items,
        seen,
        "compiletime-if",
        CompletionKind::Snippet,
        "template",
        Some("@if(${1:condition}) {\n    $0\n}"),
    );
}

pub fn push_expression_keywords(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    unstable: bool,
) {
    self::push_item(
        items,
        seen,
        "true",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "false",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "nullptr",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "deref",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "load",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(items, seen, "ref", CompletionKind::Keyword, "keyword", None);
    self::push_item(items, seen, "new", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "fixed",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    if unstable {
        self::push_item(
            items,
            seen,
            "native",
            CompletionKind::Keyword,
            "keyword",
            Some("native[$0]"),
        );
    }
    self::push_item(
        items,
        seen,
        "unreachable",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
}

pub fn push_item(
    items: &mut Vec<Value>,
    seen: &mut HashSet<String>,
    label: &str,
    kind: CompletionKind,
    detail: &str,
    insert_text: Option<&str>,
) {
    if !seen.insert(label.to_string()) {
        return;
    }

    let group: &str = match kind {
        CompletionKind::Snippet => "13",
        _ if detail == "attribute" => "12",
        _ if detail.contains("builtin") => "10",
        CompletionKind::Field => "01",
        CompletionKind::Function => "02",
        CompletionKind::Variable => "03",
        CompletionKind::Constant => "04",
        CompletionKind::Struct => "05",
        CompletionKind::Enum | CompletionKind::EnumMember => "06",
        CompletionKind::TypeParameter if detail == "type" => "08",
        CompletionKind::TypeParameter => "07",
        CompletionKind::Module => "09",
        CompletionKind::Keyword => "11",
    };

    let normalized_label: String = label.to_ascii_lowercase();
    let sort_text: String = format!("{}_{}", group, normalized_label);

    let mut item: Value = serde_json::json!({
        "label": label,
        "kind": kind.as_lsp_value(),
        "detail": detail,
        "sortText": sort_text
    });

    if let Some(insert_text) = insert_text {
        item["insertText"] = Value::String(insert_text.to_string());
        item["insertTextFormat"] = Value::Number(2.into());
    }

    items.push(item);
}

pub fn push_keywords(items: &mut Vec<Value>, seen: &mut HashSet<String>, unstable: bool) {
    self::push_statement_keywords(items, seen);
    self::push_expression_keywords(items, seen, unstable);
    self::push_item(items, seen, "fn", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "import",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "only",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(items, seen, "as", CompletionKind::Keyword, "keyword", None);
    self::push_item(items, seen, "mut", CompletionKind::Keyword, "keyword", None);
    self::push_item(
        items,
        seen,
        "intrinsic",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
    self::push_item(
        items,
        seen,
        "directive",
        CompletionKind::Keyword,
        "keyword",
        None,
    );
}

pub fn push_symbol(items: &mut Vec<Value>, seen: &mut HashSet<String>, symbol: &Symbol) {
    self::push_item(
        items,
        seen,
        symbol.get_name(),
        symbol.get_kind(),
        symbol.get_detail(),
        symbol.get_insert_text(),
    );
}
