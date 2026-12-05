use std::ops::Range;

use dprint_core::plugins::DecodeFileError;
use dprint_core::plugins::FileEncoding;
use dprint_core::plugins::decode_file_bytes;

/// Formats a file's bytes with `format`, which gets the decoded text and the range of it to format.
///
/// The result is written back in the file's encoding, except that formatting the whole file removes
/// a UTF-8 byte order mark, even when the text is already formatted. Formatting a range only changes
/// the range, so the mark is kept. UTF-16 always keeps its byte order mark, since the file couldn't
/// be read as UTF-16 without it.
pub fn format_file_bytes<E: From<DecodeFileError>>(
  bytes: Vec<u8>,
  range: Option<Range<usize>>,
  format: impl FnOnce(String, Option<Range<usize>>) -> Result<Option<String>, E>,
) -> Result<Option<Vec<u8>>, E> {
  // decoding UTF-8 reuses the buffer
  let (text, encoding) = decode_file_bytes(bytes)?;
  let range = range.map(|range| encoding.text_range(&text, range));
  if range.is_none() && encoding == FileEncoding::Utf8Bom {
    // the text is kept for removing the mark from a file that's already formatted
    let formatted = format(text.clone(), None)?;
    return Ok(Some(FileEncoding::Utf8.encode(formatted.unwrap_or(text))));
  }
  let formatted = format(text, range)?;
  Ok(formatted.map(|text| encoding.encode(text)))
}

#[cfg(test)]
mod test {
  use std::ops::Range;

  use pretty_assertions::assert_eq;

  use super::*;

  const BOM: &str = "\u{FEFF}";

  #[test]
  fn keeps_utf8() {
    assert_eq!(format("a  =  'é'".into(), None), Ok(Some("a = 'é'".into())));
    assert_eq!(format(b"a = 1".to_vec(), None), Ok(None));
  }

  #[test]
  fn removes_utf8_bom_when_formatting_file() {
    let bytes = format!("{BOM}a  =  'é'").into_bytes();
    assert_eq!(format(bytes, None), Ok(Some("a = 'é'".into())));
  }

  #[test]
  fn removes_utf8_bom_when_file_is_formatted() {
    let bytes = format!("{BOM}a = 1").into_bytes();
    assert_eq!(format(bytes, None), Ok(Some(b"a = 1".to_vec())));
  }

  #[test]
  fn keeps_utf8_bom_when_formatting_range() {
    // the range is in the file's bytes, so it's after the mark's three bytes
    let bytes = format!("{BOM}a  =  1\nb  =  2").into_bytes();
    let b_start = bytes.iter().position(|b| *b == b'b').unwrap();
    let result = format(bytes.clone(), Some(b_start..bytes.len()));
    assert_eq!(result, Ok(Some(format!("{BOM}a  =  1\nb = 2").into_bytes())));
    // an already formatted range isn't a change
    let bytes = format!("{BOM}a  =  1\nb = 2").into_bytes();
    assert_eq!(format(bytes.clone(), Some(b_start..bytes.len())), Ok(None));
  }

  #[test]
  fn keeps_utf16_le() {
    let bytes = utf16_le("a  =  'é'");
    assert_eq!(format(bytes, None), Ok(Some(utf16_le("a = 'é'"))));
    assert_eq!(format(utf16_le("a = 1"), None), Ok(None));
  }

  #[test]
  fn keeps_utf16_be() {
    let bytes = utf16_be("a  =  'é'");
    assert_eq!(format(bytes, None), Ok(Some(utf16_be("a = 'é'"))));
    assert_eq!(format(utf16_be("a = 1"), None), Ok(None));
  }

  #[test]
  fn formats_utf16_range() {
    let bytes = utf16_le("a  =  1\nb  =  2");
    // "b" is the ninth character, after the two bytes of the byte order mark
    let b_start = 2 + 8 * 2;
    let result = format(bytes.clone(), Some(b_start..bytes.len()));
    assert_eq!(result, Ok(Some(utf16_le("a  =  1\nb = 2"))));
  }

  #[test]
  fn errors_for_other_encodings() {
    // "é" in Latin-1
    let err = format(b"a = '\xE9'".to_vec(), None).unwrap_err();
    assert!(err.0.starts_with("The file isn't UTF-8"), "{err:?}");
  }

  #[test]
  fn returns_format_errors() {
    let result = format_file_bytes(b"a".to_vec(), None, |_, _| Err(TestError("failed".to_string())));
    assert_eq!(result, Err(TestError("failed".to_string())));
  }

  /// Formats with a formatter that collapses runs of spaces in the range, or all the text.
  fn format(bytes: Vec<u8>, range: Option<Range<usize>>) -> Result<Option<Vec<u8>>, TestError> {
    format_file_bytes(bytes, range, |text, range| {
      assert!(!text.starts_with(BOM), "the formatter shouldn't get the byte order mark");
      let range = range.unwrap_or(0..text.len());
      let mut formatted = text[range.clone()].to_string();
      while formatted.contains("  ") {
        formatted = formatted.replace("  ", " ");
      }
      let formatted = format!("{}{}{}", &text[..range.start], formatted, &text[range.end..]);
      Ok(if formatted == text { None } else { Some(formatted) })
    })
  }

  #[derive(Debug, PartialEq)]
  struct TestError(String);

  impl From<DecodeFileError> for TestError {
    fn from(err: DecodeFileError) -> Self {
      TestError(err.to_string())
    }
  }

  fn utf16_le(text: &str) -> Vec<u8> {
    [0xFF, 0xFE].into_iter().chain(text.encode_utf16().flat_map(u16::to_le_bytes)).collect()
  }

  fn utf16_be(text: &str) -> Vec<u8> {
    [0xFE, 0xFF].into_iter().chain(text.encode_utf16().flat_map(u16::to_be_bytes)).collect()
  }
}
