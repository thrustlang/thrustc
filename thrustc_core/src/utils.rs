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

use thrustc_backends::llvm::Sanitizer;

pub fn get_os_sanitizer_runtime_libraries(sanitizers: &[Sanitizer]) -> Vec<std::path::PathBuf> {
    let mut libraries: Vec<std::path::PathBuf> = Vec::new();

    for sanitizer in sanitizers.iter() {
        let candidates: &[&str] = match sanitizer {
            Sanitizer::Address(..) => &["libasan.so", "libclang_rt.asan_osx_dynamic.dylib"],
            Sanitizer::Thread(..) => &["libtsan.so", "libclang_rt.tsan_osx_dynamic.dylib"],
            Sanitizer::Memory(..) => &[
                "libclang_rt.msan-x86_64.so",
                "libclang_rt.msan_osx_dynamic.dylib",
            ],
            Sanitizer::Hwaddress(..) => &[
                "libclang_rt.hwasan-x86_64.so",
                "libclang_rt.hwasan_osx_dynamic.dylib",
            ],
            Sanitizer::Memtag(..) => &["libclang_rt.memtag-x86_64.so"],
            Sanitizer::None => &[],
        };

        for candidate in candidates.iter() {
            let compilers: [&str; 4] = ["clang", "clang-17", "clang-16", "gcc"];
            let mut resolved: Option<std::path::PathBuf> = None;

            for compiler in compilers.iter() {
                let output: std::process::Output = match std::process::Command::new(compiler)
                    .args(["-print-file-name", candidate])
                    .output()
                {
                    Ok(output) => output,
                    Err(_) => continue,
                };

                if !output.status.success() {
                    continue;
                }

                let path: String = String::from_utf8_lossy(&output.stdout).trim().to_string();

                if !path.is_empty() && path != *candidate && std::path::Path::new(&path).exists() {
                    resolved = Some(std::path::PathBuf::from(path));

                    break;
                }
            }

            if resolved.is_none() {
                let path: std::path::PathBuf = std::path::PathBuf::from(candidate);

                if path.exists() {
                    resolved = Some(path);
                }
            }

            if let Some(path) = resolved {
                libraries.push(path);

                break;
            }
        }
    }

    libraries
}

pub fn generate_random_string(max: usize) -> String {
    let length: usize = fastrand::usize(5..=max);

    let mut random_string: String = String::with_capacity(length);

    for _ in 0..length {
        match fastrand::u8(0..62) {
            n @ 0..=9 => random_string.push((b'0' + n) as char),
            n @ 10..=35 => random_string.push((b'A' + n - 10) as char),
            n @ 36..=61 => random_string.push((b'a' + n - 36) as char),

            _ => random_string.push(b'_' as char),
        }
    }

    random_string
}
