use std::{fmt, sync::Arc};

/// Immutable, shared UTF-8 text used by string literals throughout the language pipeline.
#[derive(Clone, Default, Hash, PartialEq, Eq, PartialOrd, Ord)]
pub struct Utf8String(Arc<str>);

impl Utf8String {
    /// Borrow the UTF-8 contents.
    pub fn as_str(&self) -> &str {
        &self.0
    }

    /// Borrow the encoded UTF-8 bytes.
    pub fn as_bytes(&self) -> &[u8] {
        self.0.as_bytes()
    }

    /// Share the encoded bytes without copying the text.
    pub fn shared_bytes(&self) -> Arc<[u8]> {
        self.0.clone().into()
    }

    /// Count bytes in the UTF-8 encoding.
    pub fn byte_len(&self) -> usize {
        self.as_bytes().len()
    }
}

impl TryFrom<Arc<[u8]>> for Utf8String {
    type Error = std::str::Utf8Error;

    /// Validate once and reuse the byte allocation for the text.
    fn try_from(bytes: Arc<[u8]>) -> Result<Self, Self::Error> {
        std::str::from_utf8(&bytes)?;
        // SAFETY: `str` and `[u8]` have identical layout and byte-length metadata.
        // The shared bytes stay immutable after validation. The pointer transfers
        // exactly one strong reference from `into_raw` to `from_raw`.
        Ok(Self(unsafe { Arc::from_raw(Arc::into_raw(bytes) as *const str) }))
    }
}

impl From<String> for Utf8String {
    fn from(value: String) -> Self {
        Self(value.into())
    }
}

impl From<&str> for Utf8String {
    fn from(value: &str) -> Self {
        Self(value.into())
    }
}

impl fmt::Debug for Utf8String {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(formatter)
    }
}

impl fmt::Display for Utf8String {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.0.fmt(formatter)
    }
}

#[cfg(test)]
mod tests {
    use super::Utf8String;
    use std::sync::Arc;

    #[test]
    fn validated_bytes_remain_immutable_when_an_alias_is_written() {
        let mut bytes = Arc::<[u8]>::from("éλ🙂".as_bytes());
        let text = Utf8String::try_from(bytes.clone()).unwrap();
        assert!(Arc::ptr_eq(&bytes, &text.shared_bytes()));
        Arc::make_mut(&mut bytes)[0] = 0xff;
        assert_eq!(text.as_str(), "éλ🙂");
        assert_eq!(Utf8String::try_from(bytes).unwrap_err().valid_up_to(), 0);
    }

    #[test]
    fn counts_encoded_utf8_bytes() {
        assert_eq!(Utf8String::from("éλ🙂").byte_len(), 8);
    }
}
