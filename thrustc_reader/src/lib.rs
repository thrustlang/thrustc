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

use std::io::BufReader;
use std::io::Read;
use std::path::Path;

use encoding_rs::CoderResult;
use encoding_rs::Encoding;

use thrustc_logging::LoggingType;

pub fn get_file_source_code(file_path: &std::path::Path) -> String {
    let buffer: Vec<u8> = self::read_file_bytes(file_path).unwrap_or_else(|error| {
        thrustc_logging::print_critical_error(
            LoggingType::Error,
            &format!(
                "File '{}' can't be read correctly, because: '{}'.",
                file_path.display(),
                error
            ),
        )
    });

    let total_lines: u64 = bytecount::count(&buffer, b'\n') as u64;

    if total_lines > 100_000 {
        thrustc_logging::print_warning(
            LoggingType::Warning,
            &format!(
                "'{}' exceeds 100_000 lines. You should split it into as a minimal two diferent files.",
                file_path.display()
            ),
        );

        return Default::default();
    }

    self::decode_file_bytes(buffer).unwrap_or_else(|error| {
        thrustc_logging::print_critical_error(
            LoggingType::Error,
            &format!(
                "File '{}' can't be read correctly, because: '{}'.",
                file_path.display(),
                error
            ),
        )
    })
}

fn read_file_bytes(path: &Path) -> Result<Vec<u8>, &'static str> {
    let file: std::fs::File = std::fs::File::open(path).map_err(|_| "unable to open the file")?;

    let mut reader: BufReader<std::fs::File> = BufReader::new(file);
    let mut buffer: Vec<u8> = Vec::new();

    reader
        .read_to_end(&mut buffer)
        .map_err(|_| "unable to fill the buffer")?;

    Ok(buffer)
}

fn decode_file_bytes(buffer: Vec<u8>) -> Result<String, &'static str> {
    let (encoding, offset) = Encoding::for_bom(&buffer).unwrap_or((encoding_rs::UTF_8, 0));

    if encoding == encoding_rs::UTF_8 {
        String::from_utf8(buffer).map_err(|_| "invalid utf-8 content")
    } else {
        let bytes: &[u8] = &buffer[offset..];
        let mut decoder: encoding_rs::Decoder = encoding.new_decoder();
        let mut string: String = String::with_capacity(bytes.len() * 2);

        let (result, _, _) = decoder.decode_to_string(bytes, &mut string, true);

        if let CoderResult::InputEmpty = result {
            Ok(string)
        } else {
            Err("Unable to decode correctly to utf-8")
        }
    }
}
