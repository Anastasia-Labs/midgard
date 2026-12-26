//! Strict canonical CBOR primitives, §5.1 field preimage envelope decoders,
//! and iterative canonical PlutusData CBOR validation.

use std::fmt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CborError {
    pub message: String,
}

impl CborError {
    pub fn new(msg: impl Into<String>) -> Self {
        Self {
            message: msg.into(),
        }
    }
}

impl fmt::Display for CborError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message)
    }
}

/// Byte length of the shortest canonical CBOR head for `value`.
#[inline]
pub fn cbor_head_len(value: u64) -> usize {
    if value < 24 {
        1
    } else if value <= 0xff {
        2
    } else if value <= 0xffff {
        3
    } else if value <= 0xffff_ffff {
        5
    } else {
        9
    }
}

/// Writes a canonical CBOR head (major type 0..=7, unsigned 64-bit argument).
#[inline]
pub fn write_cbor_head(out: &mut Vec<u8>, major: u8, value: u64) {
    let prefix = major << 5;
    if value < 24 {
        out.push(prefix | (value as u8));
    } else if value <= 0xff {
        out.push(prefix | 24);
        out.push(value as u8);
    } else if value <= 0xffff {
        out.push(prefix | 25);
        out.extend_from_slice(&(value as u16).to_be_bytes());
    } else if value <= 0xffff_ffff {
        out.push(prefix | 26);
        out.extend_from_slice(&(value as u32).to_be_bytes());
    } else {
        out.push(prefix | 27);
        out.extend_from_slice(&value.to_be_bytes());
    }
}

#[inline]
pub fn write_cbor_uint(out: &mut Vec<u8>, value: u64) {
    write_cbor_head(out, 0, value);
}

#[inline]
pub fn write_cbor_int(out: &mut Vec<u8>, value: i128) {
    if value >= 0 {
        debug_assert!(value <= u64::MAX as i128);
        write_cbor_head(out, 0, value as u64);
    } else {
        let neg = (-1 - value) as u64;
        write_cbor_head(out, 1, neg);
    }
}

#[inline]
pub fn write_cbor_bytes(out: &mut Vec<u8>, bytes: &[u8]) {
    write_cbor_head(out, 2, bytes.len() as u64);
    out.extend_from_slice(bytes);
}

#[inline]
pub fn write_cbor_array_header(out: &mut Vec<u8>, len: usize) {
    write_cbor_head(out, 4, len as u64);
}

#[inline]
pub fn write_cbor_map_header(out: &mut Vec<u8>, len: usize) {
    write_cbor_head(out, 5, len as u64);
}

/// Reads a strictly minimal definite CBOR argument header.
#[inline]
pub fn read_arg(bytes: &[u8], offset: usize) -> Result<(u8, u64, usize), CborError> {
    let initial = *bytes
        .get(offset)
        .ok_or_else(|| CborError::new(format!("Unexpected end of CBOR at offset {offset}")))?;
    let major = initial >> 5;
    let additional = initial & 0x1f;
    if additional < 24 {
        return Ok((major, additional as u64, offset + 1));
    }
    if additional == 31 {
        return Err(CborError::new(format!(
            "Indefinite-length CBOR is not valid at offset {offset}"
        )));
    }
    if additional > 27 {
        return Err(CborError::new(format!(
            "Reserved CBOR additional-info value at offset {offset}"
        )));
    }
    let width = match additional {
        24 => 1,
        25 => 2,
        26 => 4,
        27 => 8,
        _ => unreachable!(),
    };
    let end = offset + 1 + width;
    if end > bytes.len() {
        return Err(CborError::new(format!(
            "Unexpected end of CBOR while reading argument at offset {offset}"
        )));
    }
    let value = match width {
        1 => bytes[offset + 1] as u64,
        2 => u16::from_be_bytes([bytes[offset + 1], bytes[offset + 2]]) as u64,
        4 => u32::from_be_bytes([
            bytes[offset + 1],
            bytes[offset + 2],
            bytes[offset + 3],
            bytes[offset + 4],
        ]) as u64,
        8 => u64::from_be_bytes([
            bytes[offset + 1],
            bytes[offset + 2],
            bytes[offset + 3],
            bytes[offset + 4],
            bytes[offset + 5],
            bytes[offset + 6],
            bytes[offset + 7],
            bytes[offset + 8],
        ]),
        _ => unreachable!(),
    };
    let minimal = match additional {
        24 => value >= 24,
        25 => value > 0xff,
        26 => value > 0xffff,
        27 => value > 0xffff_ffff,
        _ => true,
    };
    if !minimal {
        return Err(CborError::new(format!(
            "Non-minimal CBOR integer or length encoding at offset {offset}"
        )));
    }
    Ok((major, value, end))
}

#[inline]
pub fn read_uint(bytes: &[u8], offset: usize, label: &str) -> Result<(u64, usize), CborError> {
    let (major, value, next) = read_arg(bytes, offset)?;
    if major != 0 {
        return Err(CborError::new(format!(
            "{label} must be an unsigned integer at offset {offset}"
        )));
    }
    Ok((value, next))
}

#[inline]
pub fn read_int(bytes: &[u8], offset: usize, label: &str) -> Result<(i128, usize), CborError> {
    let (major, value, next) = read_arg(bytes, offset)?;
    match major {
        0 => Ok((value as i128, next)),
        1 => Ok((-1i128 - (value as i128), next)),
        _ => Err(CborError::new(format!(
            "{label} must be an integer at offset {offset}"
        ))),
    }
}

#[inline]
pub fn read_bytes<'a>(
    bytes: &'a [u8],
    offset: usize,
    label: &str,
) -> Result<(&'a [u8], usize), CborError> {
    let (major, len_u64, next) = read_arg(bytes, offset)?;
    if major != 2 {
        return Err(CborError::new(format!(
            "{label} must be a byte string at offset {offset}"
        )));
    }
    let len = usize::try_from(len_u64)
        .map_err(|_| CborError::new(format!("{label} length overflow at offset {offset}")))?;
    let end = next
        .checked_add(len)
        .ok_or_else(|| CborError::new(format!("{label} end overflow at offset {offset}")))?;
    if end > bytes.len() {
        return Err(CborError::new(format!(
            "CBOR byte string exceeds input length at offset {offset}"
        )));
    }
    Ok((&bytes[next..end], end))
}

#[inline]
pub fn read_array_header(
    bytes: &[u8],
    offset: usize,
    label: &str,
) -> Result<(usize, usize), CborError> {
    let (major, len_u64, next) = read_arg(bytes, offset)?;
    if major != 4 {
        return Err(CborError::new(format!(
            "{label} must be an array at offset {offset}"
        )));
    }
    let len = usize::try_from(len_u64)
        .map_err(|_| CborError::new(format!("{label} length overflow at offset {offset}")))?;
    Ok((len, next))
}

#[inline]
pub fn read_map_header(
    bytes: &[u8],
    offset: usize,
    label: &str,
) -> Result<(usize, usize), CborError> {
    let (major, len_u64, next) = read_arg(bytes, offset)?;
    if major != 5 {
        return Err(CborError::new(format!(
            "{label} must be a map at offset {offset}"
        )));
    }
    let len = usize::try_from(len_u64)
        .map_err(|_| CborError::new(format!("{label} length overflow at offset {offset}")))?;
    Ok((len, next))
}

/// Iteratively skips one definite canonical CBOR item and returns `(start, end)`.
pub fn skip_cbor_item(bytes: &[u8], offset: usize) -> Result<(usize, usize), CborError> {
    let mut cursor = offset;
    let mut remaining: usize = 1;
    while remaining > 0 {
        remaining -= 1;
        let (major, value, next) = read_arg(bytes, cursor)?;
        match major {
            0 | 1 => {
                cursor = next;
            }
            2 | 3 => {
                let len = usize::try_from(value)
                    .map_err(|_| CborError::new("CBOR string length overflow"))?;
                let end = next
                    .checked_add(len)
                    .ok_or_else(|| CborError::new("CBOR string end overflow"))?;
                if end > bytes.len() {
                    return Err(CborError::new("CBOR string exceeds input length"));
                }
                if major == 3 && std::str::from_utf8(&bytes[next..end]).is_err() {
                    return Err(CborError::new("Invalid UTF-8 in CBOR text string"));
                }
                cursor = end;
            }
            4 => {
                let count = usize::try_from(value)
                    .map_err(|_| CborError::new("CBOR array length overflow"))?;
                if count > bytes.len().saturating_sub(next) {
                    return Err(CborError::new("CBOR array exceeds remaining bytes"));
                }
                remaining = remaining
                    .checked_add(count)
                    .ok_or_else(|| CborError::new("CBOR item count overflow"))?;
                cursor = next;
            }
            5 => {
                let pairs = usize::try_from(value)
                    .map_err(|_| CborError::new("CBOR map length overflow"))?;
                let items = pairs
                    .checked_mul(2)
                    .ok_or_else(|| CborError::new("CBOR map item count overflow"))?;
                if items > bytes.len().saturating_sub(next) {
                    return Err(CborError::new("CBOR map exceeds remaining bytes"));
                }
                remaining = remaining
                    .checked_add(items)
                    .ok_or_else(|| CborError::new("CBOR item count overflow"))?;
                cursor = next;
            }
            6 => {
                remaining = remaining
                    .checked_add(1)
                    .ok_or_else(|| CborError::new("CBOR tag nesting overflow"))?;
                cursor = next;
            }
            7 => {
                if value != 20 && value != 21 && value != 22 {
                    return Err(CborError::new("Unsupported CBOR simple value"));
                }
                cursor = next;
            }
            _ => unreachable!(),
        }
    }
    Ok((offset, cursor))
}

/// §5.1 definite array header: minimal width, capped at `99 NNNN` (0..=65535).
#[inline]
pub fn decode_field_array_header(bytes: &[u8], offset: usize) -> Result<(usize, usize), CborError> {
    let tag = *bytes
        .get(offset)
        .ok_or_else(|| CborError::new("Truncated §5.1 field array header"))?;
    if (0x80..=0x97).contains(&tag) {
        return Ok(((tag - 0x80) as usize, offset + 1));
    }
    if tag == 0x98 {
        let count = *bytes
            .get(offset + 1)
            .ok_or_else(|| CborError::new("Truncated §5.1 array header (98)"))?;
        if count < 24 {
            return Err(CborError::new("Non-minimal §5.1 array header (98)"));
        }
        return Ok((count as usize, offset + 2));
    }
    if tag == 0x99 {
        let hi = *bytes
            .get(offset + 1)
            .ok_or_else(|| CborError::new("Truncated §5.1 array header (99)"))?;
        let lo = *bytes
            .get(offset + 2)
            .ok_or_else(|| CborError::new("Truncated §5.1 array header (99)"))?;
        let count = ((hi as usize) << 8) | (lo as usize);
        if count <= 0xff {
            return Err(CborError::new("Non-minimal §5.1 array header (99)"));
        }
        return Ok((count, offset + 3));
    }
    Err(CborError::new(format!(
        "Not a §5.1 definite array header: 0x{tag:02x}"
    )))
}

/// §5.1 definite byte-string item header: minimal width, capped at `59 LLLL`.
#[inline]
pub fn decode_field_item_header(bytes: &[u8], offset: usize) -> Result<(usize, usize), CborError> {
    let tag = *bytes
        .get(offset)
        .ok_or_else(|| CborError::new("Truncated §5.1 item wrapper"))?;
    if (0x40..=0x57).contains(&tag) {
        return Ok(((tag - 0x40) as usize, offset + 1));
    }
    if tag == 0x58 {
        let len = *bytes
            .get(offset + 1)
            .ok_or_else(|| CborError::new("Truncated §5.1 item wrapper (58)"))?;
        if len < 24 {
            return Err(CborError::new("Non-minimal §5.1 item wrapper (58)"));
        }
        return Ok((len as usize, offset + 2));
    }
    if tag == 0x59 {
        let hi = *bytes
            .get(offset + 1)
            .ok_or_else(|| CborError::new("Truncated §5.1 item wrapper (59)"))?;
        let lo = *bytes
            .get(offset + 2)
            .ok_or_else(|| CborError::new("Truncated §5.1 item wrapper (59)"))?;
        let len = ((hi as usize) << 8) | (lo as usize);
        if len <= 0xff {
            return Err(CborError::new("Non-minimal §5.1 item wrapper (59)"));
        }
        return Ok((len, offset + 3));
    }
    Err(CborError::new(format!(
        "Not a §5.1 definite byte-string header: 0x{tag:02x}"
    )))
}

/// Decodes a §5.1 field preimage into zero-copy item slices.
pub fn decode_field_preimage(preimage: &[u8]) -> Result<Vec<&[u8]>, CborError> {
    let (count, mut cursor) = decode_field_array_header(preimage, 0)?;
    if count > preimage.len().saturating_sub(cursor) {
        return Err(CborError::new(
            "§5.1 field item count exceeds preimage length",
        ));
    }
    let mut items = Vec::with_capacity(count);
    for _ in 0..count {
        let (len, payload_start) = decode_field_item_header(preimage, cursor)?;
        let end = payload_start
            .checked_add(len)
            .ok_or_else(|| CborError::new("§5.1 item end overflow"))?;
        if end > preimage.len() {
            return Err(CborError::new("§5.1 item payload truncated"));
        }
        items.push(&preimage[payload_start..end]);
        cursor = end;
    }
    if cursor != preimage.len() {
        return Err(CborError::new("§5.1 field preimage has trailing bytes"));
    }
    Ok(items)
}

/// Validates a canonical PlutusData byte string (`<= 64` definite minimal, or
/// `> 64` indefinite `0x5f` of 64-byte chunks + final `1..=64`-byte chunk + `0xff`).
/// Returns `(next_offset, total_payload_len, first_byte_if_nonempty)`.
fn read_canonical_plutus_bytes(
    bytes: &[u8],
    offset: usize,
) -> Result<(usize, usize, Option<u8>), CborError> {
    let initial = *bytes
        .get(offset)
        .ok_or_else(|| CborError::new("Truncated PlutusData bytes"))?;
    if initial == 0x5f {
        let mut cursor = offset + 1;
        let mut total_len: usize = 0;
        let mut chunk_count: usize = 0;
        let mut saw_short_chunk = false;
        let mut first_byte = None;
        loop {
            let marker = *bytes
                .get(cursor)
                .ok_or_else(|| CborError::new("Unterminated indefinite PlutusData bytes"))?;
            if marker == 0xff {
                if chunk_count < 2 || total_len <= 64 {
                    return Err(CborError::new(
                        "Canonical indefinite PlutusData bytes must exceed 64 bytes",
                    ));
                }
                return Ok((cursor + 1, total_len, first_byte));
            }
            if saw_short_chunk {
                return Err(CborError::new(
                    "Non-final chunk in canonical PlutusData bytes is < 64 bytes",
                ));
            }
            let (major, len_u64, next) = read_arg(bytes, cursor)?;
            if major != 2 || len_u64 == 0 || len_u64 > 64 {
                return Err(CborError::new(
                    "Canonical PlutusData byte chunk must be 1..=64 bytes",
                ));
            }
            let len = len_u64 as usize;
            let end = next + len;
            if end > bytes.len() {
                return Err(CborError::new("Truncated PlutusData byte chunk"));
            }
            if first_byte.is_none() {
                first_byte = Some(bytes[next]);
            }
            if len < 64 {
                saw_short_chunk = true;
            }
            total_len += len;
            chunk_count += 1;
            cursor = end;
        }
    }
    let (major, len_u64, next) = read_arg(bytes, offset)?;
    if major != 2 || len_u64 > 64 {
        return Err(CborError::new(
            "Canonical definite PlutusData bytes must be <= 64 bytes",
        ));
    }
    let len = len_u64 as usize;
    let end = next + len;
    if end > bytes.len() {
        return Err(CborError::new("Truncated PlutusData bytes"));
    }
    let first_byte = if len > 0 { Some(bytes[next]) } else { None };
    Ok((end, len, first_byte))
}

#[derive(Debug)]
enum CanonicalDataFrame {
    IndefList {
        count: usize,
    },
    DefMap {
        remaining: u64,
        awaiting_value: bool,
    },
}

/// Validates in a single iterative pass (zero recursion, zero DOM allocation)
/// that `bytes` is exactly one canonical Aiken `serialiseData` PlutusData item
/// preserving explicit map pair order, matching
/// `assertMidgardPlutusDataWellFormed` + `aikenSerialisedPlutusDataCborPreservingMapOrder`.
pub fn validate_canonical_plutus_data(bytes: &[u8]) -> Result<(), CborError> {
    if bytes.is_empty() {
        return Err(CborError::new("PlutusData must not be empty"));
    }
    let mut stack: Vec<CanonicalDataFrame> = Vec::new();
    let mut cursor: usize = 0;
    let mut complete = false;

    let complete_value = |stack: &mut Vec<CanonicalDataFrame>, complete: &mut bool| loop {
        match stack.last_mut() {
            None => {
                *complete = true;
                return;
            }
            Some(CanonicalDataFrame::IndefList { count }) => {
                *count += 1;
                return;
            }
            Some(CanonicalDataFrame::DefMap {
                remaining,
                awaiting_value,
            }) => {
                if !*awaiting_value {
                    *awaiting_value = true;
                    return;
                }
                *awaiting_value = false;
                *remaining -= 1;
                if *remaining > 0 {
                    return;
                }
                stack.pop();
            }
        }
    };

    while !complete {
        let initial = *bytes
            .get(cursor)
            .ok_or_else(|| CborError::new("Unexpected end of PlutusData CBOR"))?;
        if initial == 0xff {
            match stack.last() {
                Some(CanonicalDataFrame::IndefList { count }) if *count > 0 => {
                    stack.pop();
                    cursor += 1;
                    complete_value(&mut stack, &mut complete);
                    continue;
                }
                _ => {
                    return Err(CborError::new(
                        "Unexpected break byte in canonical PlutusData",
                    ));
                }
            }
        }

        let major = initial >> 5;
        let additional = initial & 0x1f;
        match major {
            0 | 1 => {
                let (_, _, next) = read_arg(bytes, cursor)?;
                cursor = next;
                complete_value(&mut stack, &mut complete);
            }
            2 => {
                let (next, _, _) = read_canonical_plutus_bytes(bytes, cursor)?;
                cursor = next;
                complete_value(&mut stack, &mut complete);
            }
            4 => {
                if initial == 0x80 {
                    cursor += 1;
                    complete_value(&mut stack, &mut complete);
                } else if initial == 0x9f {
                    cursor += 1;
                    stack.push(CanonicalDataFrame::IndefList { count: 0 });
                } else {
                    return Err(CborError::new(
                        "Canonical PlutusData list must be 0x80 or 0x9f..0xff",
                    ));
                }
            }
            5 => {
                if additional == 31 {
                    return Err(CborError::new("Canonical PlutusData map must be definite"));
                }
                let (_, pairs, next) = read_arg(bytes, cursor)?;
                cursor = next;
                if pairs == 0 {
                    complete_value(&mut stack, &mut complete);
                } else {
                    if pairs > (bytes.len() - cursor) as u64 {
                        return Err(CborError::new("PlutusData map exceeds remaining bytes"));
                    }
                    stack.push(CanonicalDataFrame::DefMap {
                        remaining: pairs,
                        awaiting_value: false,
                    });
                }
            }
            6 => {
                let (_, tag, next) = read_arg(bytes, cursor)?;
                cursor = next;
                if tag == 2 || tag == 3 {
                    let (after_bytes, mag_len, first_byte) =
                        read_canonical_plutus_bytes(bytes, cursor)?;
                    if mag_len <= 8 || first_byte == Some(0) {
                        return Err(CborError::new("Non-canonical PlutusData bignum magnitude"));
                    }
                    cursor = after_bytes;
                    complete_value(&mut stack, &mut complete);
                } else if (121..=127).contains(&tag) || (1280..=1400).contains(&tag) {
                    let fields_byte = *bytes
                        .get(cursor)
                        .ok_or_else(|| CborError::new("Truncated PlutusData constr fields"))?;
                    if fields_byte == 0x80 {
                        cursor += 1;
                        complete_value(&mut stack, &mut complete);
                    } else if fields_byte == 0x9f {
                        cursor += 1;
                        stack.push(CanonicalDataFrame::IndefList { count: 0 });
                    } else {
                        return Err(CborError::new(
                            "Canonical PlutusData constr fields must be 0x80 or 0x9f..0xff",
                        ));
                    }
                } else if tag == 102 {
                    let outer_byte = *bytes
                        .get(cursor)
                        .ok_or_else(|| CborError::new("Truncated tag-102 PlutusData constr"))?;
                    if outer_byte != 0x82 {
                        return Err(CborError::new(
                            "Canonical tag-102 PlutusData constr must use 0x82",
                        ));
                    }
                    let (alt, after_alt) = read_uint(bytes, cursor + 1, "constr102.alt")?;
                    if alt < 128 {
                        return Err(CborError::new(
                            "Tag-102 PlutusData constr alternative < 128 is non-canonical",
                        ));
                    }
                    let fields_byte = *bytes
                        .get(after_alt)
                        .ok_or_else(|| CborError::new("Truncated tag-102 constr fields"))?;
                    if fields_byte == 0x80 {
                        cursor = after_alt + 1;
                        complete_value(&mut stack, &mut complete);
                    } else if fields_byte == 0x9f {
                        cursor = after_alt + 1;
                        stack.push(CanonicalDataFrame::IndefList { count: 0 });
                    } else {
                        return Err(CborError::new(
                            "Canonical tag-102 constr fields must be 0x80 or 0x9f..0xff",
                        ));
                    }
                } else {
                    return Err(CborError::new(format!("Unsupported PlutusData tag {tag}")));
                }
            }
            _ => {
                return Err(CborError::new(format!(
                    "Unsupported PlutusData CBOR major type {major}"
                )));
            }
        }
    }

    if cursor != bytes.len() {
        return Err(CborError::new("Trailing bytes after PlutusData"));
    }
    Ok(())
}

/// Encodes a Cardano integer into canonical PlutusData CBOR (handles i128).
pub fn write_plutus_data_int(out: &mut Vec<u8>, value: i128) {
    if value >= 0 {
        if value <= u64::MAX as i128 {
            write_cbor_head(out, 0, value as u64);
        } else {
            out.push(0xc2); // tag 2
            let raw = (value as u128).to_be_bytes();
            let first = raw.iter().position(|&b| b != 0).unwrap_or(raw.len());
            write_plutus_data_bytes(out, &raw[first..]);
        }
    } else {
        let mag = (-1i128 - value) as u128;
        if mag <= u64::MAX as u128 {
            write_cbor_head(out, 1, mag as u64);
        } else {
            out.push(0xc3); // tag 3
            let raw = mag.to_be_bytes();
            let first = raw.iter().position(|&b| b != 0).unwrap_or(raw.len());
            write_plutus_data_bytes(out, &raw[first..]);
        }
    }
}

/// Encodes a byte slice into canonical PlutusData CBOR (<=64 definite, >64 64B chunked).
pub fn write_plutus_data_bytes(out: &mut Vec<u8>, bytes: &[u8]) {
    if bytes.len() <= 64 {
        write_cbor_bytes(out, bytes);
        return;
    }
    out.push(0x5f);
    for chunk in bytes.chunks(64) {
        write_cbor_bytes(out, chunk);
    }
    out.push(0xff);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn canonical_plutus_data_accepts_and_rejects_edge_cases() {
        // Empty constr 0: d8 79 80
        assert!(validate_canonical_plutus_data(&[0xd8, 0x79, 0x80]).is_ok());
        // Indefinite empty constr 0: d8 79 9f ff -> non-canonical
        assert!(validate_canonical_plutus_data(&[0xd8, 0x79, 0x9f, 0xff]).is_err());
        // Definite non-empty list: 81 00 -> non-canonical
        assert!(validate_canonical_plutus_data(&[0x81, 0x00]).is_err());
        // Indefinite non-empty list: 9f 00 ff -> canonical
        assert!(validate_canonical_plutus_data(&[0x9f, 0x00, 0xff]).is_ok());
        // 64-byte definite bytes -> canonical
        let mut b64 = vec![0x58, 0x40];
        b64.extend_from_slice(&[0xaa; 64]);
        assert!(validate_canonical_plutus_data(&b64).is_ok());
        // 65-byte definite bytes -> non-canonical
        let mut b65_def = vec![0x58, 0x41];
        b65_def.extend_from_slice(&[0xaa; 65]);
        assert!(validate_canonical_plutus_data(&b65_def).is_err());
        // 65-byte chunked bytes -> canonical
        let mut b65_chunked = vec![0x5f, 0x58, 0x40];
        b65_chunked.extend_from_slice(&[0xaa; 64]);
        b65_chunked.extend_from_slice(&[0x41, 0xbb, 0xff]);
        assert!(validate_canonical_plutus_data(&b65_chunked).is_ok());
        // Tag 2 with <= 8 byte magnitude -> non-canonical
        assert!(validate_canonical_plutus_data(&[0xc2, 0x48, 1, 2, 3, 4, 5, 6, 7, 8]).is_err());
        // Tag 2 with 9 byte magnitude, non-zero MSB -> canonical
        assert!(validate_canonical_plutus_data(&[0xc2, 0x49, 1, 0, 0, 0, 0, 0, 0, 0, 0]).is_ok());
        // Tag 2 with 9 byte magnitude, leading 0 -> non-canonical
        assert!(validate_canonical_plutus_data(&[0xc2, 0x49, 0, 1, 0, 0, 0, 0, 0, 0, 0]).is_err());
        // Tag 102 with alt 127 -> non-canonical
        assert!(validate_canonical_plutus_data(&[0xd8, 0x66, 0x82, 0x18, 0x7f, 0x80]).is_err());
        // Tag 102 with alt 128 -> canonical
        assert!(validate_canonical_plutus_data(&[0xd8, 0x66, 0x82, 0x18, 0x80, 0x80]).is_ok());
        // Deeply nested list (5,000 levels) succeeds without stack overflow
        let mut deep = vec![0x9f; 5_000];
        deep.push(0x00);
        deep.extend(std::iter::repeat_n(0xff, 5_000));
        assert!(validate_canonical_plutus_data(&deep).is_ok());
    }
}
