//! Shared string semantics and UTF-8 access to length-prefixed bytes.

#[cfg(target_pointer_width = "64")]
use alloc::boxed::Box;
use zydeco_machine::native::Word;
use zydeco_machine::word::RuntimeWord;

use crate::bytes::borrow_heap_bytes;
#[cfg(target_pointer_width = "64")]
use crate::bytes::{heap_bytes_words, write_heap_bytes};

/// UTF-8 byte length of `string`.
pub const fn byte_len(string: &str) -> usize {
    string.len()
}

/// Parse a signed base-10 integer within [`RuntimeWord::SIGNED_MIN`..=`RuntimeWord::SIGNED_MAX`].
pub fn parse_signed_int(string: &str) -> Option<i64> {
    let integer = string.parse::<i64>().ok()?;
    RuntimeWord::signed(integer).map(|_| integer)
}

/// Validate an integer scalar codepoint as a Unicode scalar `char`.
pub fn char_from_codepoint(codepoint: i64) -> Option<char> {
    u32::try_from(codepoint).ok().and_then(char::from_u32)
}

/// Borrow a UTF-8 slice from a managed or static `.rodata` `HeapString` pointer.
///
/// # Safety
/// `raw` must satisfy [`borrow_heap_bytes`] and contain valid UTF-8.
pub unsafe fn borrow_heap_str<'a>(raw: Word) -> &'a str {
    unsafe { core::str::from_utf8_unchecked(borrow_heap_bytes(raw)) }
}

/// Non-GC heap-allocated string sharing the exact binary layout of a managed `HeapString`.
#[cfg(target_pointer_width = "64")]
pub struct StaticHeapString(Box<[Word]>);

#[cfg(target_pointer_width = "64")]
impl StaticHeapString {
    pub fn new(string: &str) -> Self {
        let bytes = string.as_bytes();
        let mut storage = alloc::vec![0_usize; heap_bytes_words(bytes.len())].into_boxed_slice();
        unsafe { write_heap_bytes(storage.as_mut_ptr().cast::<u8>(), bytes) };
        Self(storage)
    }

    pub fn as_word(&self) -> Word {
        self.0.as_ptr() as Word
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::string::ToString;

    #[test]
    fn pure_string_helpers_handle_boundaries_and_utf8() {
        assert_eq!(byte_len("héllo"), 6);

        assert_eq!(parse_signed_int("42"), Some(42));
        assert_eq!(parse_signed_int("-42"), Some(-42));
        assert_eq!(
            parse_signed_int(&RuntimeWord::SIGNED_MAX.to_string()),
            Some(RuntimeWord::SIGNED_MAX)
        );
        assert_eq!(parse_signed_int(&(RuntimeWord::SIGNED_MAX + 1).to_string()), None);
        assert_eq!(parse_signed_int("not-an-int"), None);

        assert_eq!(char_from_codepoint(0x1F980), Some('🦀'));
        assert_eq!(char_from_codepoint(-1), None);
        assert_eq!(char_from_codepoint(0xD800), None);
    }

    #[cfg(target_pointer_width = "64")]
    #[test]
    fn heap_string_layout_and_static_storage_round_trip() {
        for text in ["", "a", "hello", "héllo 🦀 world!"] {
            let static_str = StaticHeapString::new(text);
            let borrowed = unsafe { borrow_heap_str(static_str.as_word()) };
            assert_eq!(borrowed, text);
        }

        let text = "alpha_omega_🦀";
        let mut words = alloc::vec![0_usize; heap_bytes_words(text.len())];
        unsafe {
            write_heap_bytes(words.as_mut_ptr().cast(), text.as_bytes());
            assert_eq!(borrow_heap_str(words.as_ptr() as Word), text);
        }
    }
}
