//! Pure-Rust iterative PV11 stored Plutus script decode classifier matching
//! `demo/midgard-validation/src/script-decode.step-*.ts` bit-for-bit on all 17
//! phase-1 refusal classes and both phase-2 refusal classes (5, 11).
//!
//! Includes a thread-local LRU cache keyed by the script's ledger hash
//! so repeated validator scripts across 100k+ txs validate in O(1).

use std::cell::RefCell;
use std::collections::HashMap;

pub const CLASS_CBOR_NOT_BYTES: u8 = 1;
pub const CLASS_CBOR_TRAILING_BYTES: u8 = 2;
pub const CLASS_FLAT_TRUNCATED: u8 = 3;
pub const CLASS_FLAT_BAD_PADDING: u8 = 4;
pub const CLASS_VERSION_UNAVAILABLE: u8 = 5;
pub const CLASS_UNKNOWN_TERM_TAG: u8 = 6;
pub const CLASS_CONSTR_CASE_BEFORE_V110: u8 = 7;
pub const CLASS_UNAVAILABLE_BUILTIN: u8 = 8;
pub const CLASS_CONSTR_FIELDS_OVER_LIMIT: u8 = 9;
pub const CLASS_WORD_OVERFLOW: u8 = 10;
pub const CLASS_OPEN_TERM: u8 = 11;
pub const CLASS_UNKNOWN_CONSTANT_TYPE: u8 = 12;
pub const CLASS_CONSTANT_TYPE_TOO_LARGE: u8 = 13;
pub const CLASS_BLS_CONSTANT: u8 = 14;
pub const CLASS_INVALID_UTF8: u8 = 15;
pub const CLASS_INVALID_DATA: u8 = 16;
pub const CLASS_NON_CANONICAL_VALUE: u8 = 17;

const MAX_BUILTIN_TAG: u8 = 100;
const MAX_CONSTR_FIELDS: usize = 1024;
const MAX_TYPE_TAGS: usize = 32;
const MAX_VALUE_KEY_BYTES: usize = 32;
const MAX_DATA_BYTES_CHUNK: u64 = 64;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PlutusDecodeOutcome {
    Decoded {
        flat_start: usize,
        flat_len: usize,
        /// `0` when valid for evaluation, or `5` (`versionUnavailable`) / `11` (`openTerm`).
        phase2_class: u8,
    },
    Refused {
        class: u8,
        bit_offset: usize,
    },
}

/// Cardano reads a stored Plutus script as one definite CBOR byte string
/// (non-minimal CBOR length heads ARE accepted).
pub fn parse_script_decode_wrapper(bytes: &[u8]) -> Option<(usize, usize)> {
    let len = bytes.len();
    if len == 0 {
        return None;
    }
    let initial = bytes[0];
    let major = initial >> 5;
    let additional = initial & 0x1f;
    if major != 2 || additional > 27 {
        return None;
    }
    let width = match additional {
        0..=23 => 0,
        24 => 1,
        25 => 2,
        26 => 4,
        27 => 8,
        _ => return None,
    };
    if 1 + width > len {
        return None;
    }
    let flat_len_u64 = match width {
        0 => additional as u64,
        1 => bytes[1] as u64,
        2 => u16::from_be_bytes([bytes[1], bytes[2]]) as u64,
        4 => u32::from_be_bytes([bytes[1], bytes[2], bytes[3], bytes[4]]) as u64,
        8 => u64::from_be_bytes([
            bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7], bytes[8],
        ]),
        _ => unreachable!(),
    };
    let flat_start = 1 + width;
    let flat_len = usize::try_from(flat_len_u64).ok()?;
    if flat_start.checked_add(flat_len)? > len {
        return None;
    }
    Some((flat_start, flat_len))
}

struct BitReader<'a> {
    data: &'a [u8],
    flat_bits: usize,
    base_bits: usize,
    cursor: usize,
}

impl<'a> BitReader<'a> {
    #[inline]
    fn have(&self, width: usize) -> bool {
        self.cursor + width <= self.flat_bits
    }

    #[inline]
    fn read_bits(&mut self, width: usize) -> Result<u8, (u8, usize)> {
        if !self.have(width) {
            return Err((CLASS_FLAT_TRUNCATED, self.base_bits + self.cursor));
        }
        let mut acc: u8 = 0;
        for _ in 0..width {
            let byte = self.data[self.cursor >> 3];
            let bit = (byte >> (7 - (self.cursor & 7))) & 1;
            acc = (acc << 1) | bit;
            self.cursor += 1;
        }
        Ok(acc)
    }

    #[inline]
    fn next_set_bit(&self) -> Option<usize> {
        let mut pos = self.cursor;
        while pos < self.flat_bits {
            let byte = self.data[pos >> 3];
            let bit_in_byte = pos & 7;
            if bit_in_byte == 0 && byte == 0 {
                pos += 8;
                continue;
            }
            if ((byte >> (7 - bit_in_byte)) & 1) != 0 {
                return Some(pos);
            }
            pos += 1;
        }
        None
    }

    /// Reads Flat byte-alignment filler (`0*1` landing on a byte boundary).
    fn read_filler(&mut self) -> Result<usize, (u8, usize)> {
        let Some(q) = self.next_set_bit() else {
            return Err((CLASS_FLAT_TRUNCATED, self.base_bits + self.flat_bits));
        };
        if (q + 1) % 8 != 0 {
            return Err((CLASS_FLAT_BAD_PADDING, self.base_bits + q + 1));
        }
        self.cursor = q + 1;
        Ok(self.cursor >> 3)
    }

    /// Reads a Flat unsigned 64-bit word (variable-length 7-bit groups, max 10 groups).
    fn read_word64(&mut self) -> Result<u64, (u8, usize)> {
        let mut acc: u64 = 0;
        let mut shift: u32 = 0;
        for group in 0u32.. {
            let v = self.read_bits(8)?;
            let payload = (v & 0x7f) as u64;
            if group == 9 && (v >= 128 || payload > 1) {
                return Err((CLASS_WORD_OVERFLOW, self.base_bits + self.cursor));
            }
            acc |= payload << shift;
            if v < 128 {
                return Ok(acc);
            }
            shift += 7;
        }
        unreachable!()
    }

    /// Reads an arbitrary-precision Flat natural, returning `(acc_u128, is_big)` where
    /// `is_big` is true iff a non-zero 7-bit payload occurs at group >= 20 (140+ bits),
    /// matching `tickNat` in `script-decode.step-nat.ts`.
    fn read_nat(&mut self) -> Result<(u128, bool), (u8, usize)> {
        let mut acc: u128 = 0;
        let mut groups: u32 = 0;
        let mut big = false;
        loop {
            let v = self.read_bits(8)?;
            let payload = (v & 0x7f) as u128;
            if groups < 20 {
                let shift = groups * 7;
                if shift < 128 {
                    let shifted = payload.checked_shl(shift);
                    if let Some(s) = shifted {
                        if (s >> shift) == payload {
                            if let Some(next) = acc.checked_add(s) {
                                acc = next;
                            } else {
                                big = true;
                            }
                        } else {
                            big = true;
                        }
                    } else if payload != 0 {
                        big = true;
                    }
                } else if payload != 0 {
                    big = true;
                }
            } else if payload != 0 {
                big = true;
            }
            groups += 1;
            if v < 128 {
                return Ok((acc, big));
            }
        }
    }

    /// Reads a Flat byte string (`read_filler` + chunked bytes terminated by `0x00`).
    fn read_flat_bytes(&mut self) -> Result<Vec<u8>, (u8, usize)> {
        let mut pos = self.read_filler()?;
        let mut out = Vec::new();
        loop {
            if pos >= self.data.len() {
                return Err((CLASS_FLAT_TRUNCATED, self.base_bits + pos * 8));
            }
            let n = self.data[pos] as usize;
            if n == 0 {
                self.cursor = (pos + 1) * 8;
                return Ok(out);
            }
            if pos + 1 + n > self.data.len() {
                return Err((CLASS_FLAT_TRUNCATED, self.base_bits + pos * 8));
            }
            out.extend_from_slice(&self.data[pos + 1..pos + 1 + n]);
            pos += 1 + n;
        }
    }

    /// Reads a Flat `Data` constant: aligns to byte boundary, reads one CBOR PlutusData
    /// item across Flat chunks (matching `tickData` in `script-decode.step-cbor.ts`),
    /// and verifies remaining Flat chunks terminate cleanly with `0x00`.
    fn read_flat_data(&mut self) -> Result<(), (u8, usize)> {
        let start_pos = self.read_filler()?;
        let mut src = ChunkSource {
            data: self.data,
            pos: start_pos,
            left: 0,
            base_bits: self.base_bits,
        };

        let parse_res = parse_flat_cbor_data(&mut src);
        match parse_res {
            Ok(()) => {
                // Skip remaining bytes in current chunk and walk remaining chunks to 0x00.
                let mut p = src.pos + src.left;
                loop {
                    if p >= self.data.len() {
                        return Err((CLASS_FLAT_TRUNCATED, self.base_bits + p * 8));
                    }
                    let n = self.data[p] as usize;
                    if n == 0 {
                        self.cursor = (p + 1) * 8;
                        return Ok(());
                    }
                    if p + 1 + n > self.data.len() {
                        return Err((CLASS_FLAT_TRUNCATED, self.base_bits + p * 8));
                    }
                    p += 1 + n;
                }
            }
            Err(DataStop::Truncated(byte_pos)) => {
                Err((CLASS_FLAT_TRUNCATED, self.base_bits + byte_pos * 8))
            }
            Err(DataStop::End(byte_pos)) => {
                Err((CLASS_INVALID_DATA, self.base_bits + (byte_pos + 1) * 8))
            }
            Err(DataStop::Skim) => {
                // Skim to end of Flat byte string: if truncated, flatTruncated wins;
                // once 0x00 is reached, invalidData at 8 * (p + 1).
                let mut p = src.pos + src.left;
                loop {
                    if p >= self.data.len() {
                        return Err((CLASS_FLAT_TRUNCATED, self.base_bits + p * 8));
                    }
                    let n = self.data[p] as usize;
                    if n == 0 {
                        return Err((CLASS_INVALID_DATA, self.base_bits + (p + 1) * 8));
                    }
                    if p + 1 + n > self.data.len() {
                        return Err((CLASS_FLAT_TRUNCATED, self.base_bits + p * 8));
                    }
                    p += 1 + n;
                }
            }
        }
    }
}

struct ChunkSource<'a> {
    data: &'a [u8],
    pos: usize,
    left: usize,
    #[allow(dead_code)]
    base_bits: usize,
}

enum DataStop {
    Truncated(usize),
    End(usize),
    Skim,
}

impl<'a> ChunkSource<'a> {
    fn open_chunk(&mut self) -> Result<(), DataStop> {
        if self.left > 0 {
            return Ok(());
        }
        let p = self.pos;
        if p >= self.data.len() {
            return Err(DataStop::Truncated(p));
        }
        let n = self.data[p] as usize;
        if n == 0 {
            return Err(DataStop::End(p));
        }
        if p + 1 + n > self.data.len() {
            return Err(DataStop::Truncated(p));
        }
        self.pos = p + 1;
        self.left = n;
        Ok(())
    }

    fn take_byte(&mut self) -> Result<u8, DataStop> {
        self.open_chunk()?;
        let b = self.data[self.pos];
        self.pos += 1;
        self.left -= 1;
        Ok(b)
    }

    fn skip_bytes(&mut self, mut count: usize) -> Result<(), DataStop> {
        while count > 0 {
            self.open_chunk()?;
            let k = count.min(self.left);
            self.pos += k;
            self.left -= k;
            count -= k;
        }
        Ok(())
    }

    fn read_head_from(&mut self, initial: u8) -> Result<(u8, u8, Option<u64>), DataStop> {
        let major = initial >> 5;
        let additional = initial & 0x1f;
        if additional < 24 {
            return Ok((major, additional, Some(additional as u64)));
        }
        if additional == 31 {
            return Ok((major, additional, None));
        }
        if additional > 27 {
            return Err(DataStop::Skim);
        }
        let width = match additional {
            24 => 1,
            25 => 2,
            26 => 4,
            27 => 8,
            _ => unreachable!(),
        };
        let mut val: u64 = 0;
        for _ in 0..width {
            val = (val << 8) | (self.take_byte()? as u64);
        }
        Ok((major, additional, Some(val)))
    }

    fn read_head(&mut self) -> Result<(u8, u8, Option<u64>), DataStop> {
        let initial = self.take_byte()?;
        self.read_head_from(initial)
    }

    fn consume_data_bytes(&mut self, len: Option<u64>) -> Result<(), DataStop> {
        match len {
            Some(n) => {
                if n > MAX_DATA_BYTES_CHUNK {
                    return Err(DataStop::Skim);
                }
                self.skip_bytes(n as usize)
            }
            None => loop {
                let b = self.take_byte()?;
                if b == 0xff {
                    return Ok(());
                }
                let (major, _, chunk_len) = self.read_head_from(b)?;
                let Some(n) = chunk_len else {
                    return Err(DataStop::Skim);
                };
                if major != 2 || n > MAX_DATA_BYTES_CHUNK {
                    return Err(DataStop::Skim);
                }
                self.skip_bytes(n as usize)?;
            },
        }
    }
}

enum FlatDataFrame {
    List {
        remaining: Option<u64>,
        break_after: bool,
    },
    Map {
        remaining: Option<u64>,
        awaiting_value: bool,
    },
}

fn parse_flat_cbor_data(src: &mut ChunkSource<'_>) -> Result<(), DataStop> {
    let mut stack: Vec<FlatDataFrame> = Vec::new();
    let mut done = false;

    let close_list = |src: &mut ChunkSource<'_>,
                      stack: &mut Vec<FlatDataFrame>,
                      done: &mut bool,
                      break_after: bool|
     -> Result<(), DataStop> {
        if break_after {
            let b = src.take_byte()?;
            if b != 0xff {
                return Err(DataStop::Skim);
            }
        }
        loop {
            match stack.last_mut() {
                None => {
                    *done = true;
                    return Ok(());
                }
                Some(FlatDataFrame::List {
                    remaining,
                    break_after,
                }) => {
                    if let Some(rem) = remaining {
                        *rem -= 1;
                        if *rem == 0 {
                            let ba = *break_after;
                            stack.pop();
                            if ba {
                                let b = src.take_byte()?;
                                if b != 0xff {
                                    return Err(DataStop::Skim);
                                }
                            }
                            continue;
                        }
                    }
                    return Ok(());
                }
                Some(FlatDataFrame::Map {
                    remaining,
                    awaiting_value,
                }) => {
                    if !*awaiting_value {
                        *awaiting_value = true;
                        return Ok(());
                    }
                    *awaiting_value = false;
                    if let Some(rem) = remaining {
                        *rem -= 1;
                        if *rem == 0 {
                            stack.pop();
                            continue;
                        }
                    }
                    return Ok(());
                }
            }
        }
    };

    while !done {
        let b = src.take_byte()?;
        if b == 0xff {
            match stack.pop() {
                Some(FlatDataFrame::List {
                    remaining: None,
                    break_after,
                }) => {
                    close_list(src, &mut stack, &mut done, break_after)?;
                    continue;
                }
                Some(FlatDataFrame::Map {
                    remaining: None,
                    awaiting_value: false,
                }) => {
                    close_list(src, &mut stack, &mut done, false)?;
                    continue;
                }
                _ => return Err(DataStop::Skim),
            }
        }
        let (major, additional, arg) = src.read_head_from(b)?;
        match major {
            0 | 1 => {
                if arg.is_none() {
                    return Err(DataStop::Skim);
                }
                close_list(src, &mut stack, &mut done, false)?;
            }
            2 => {
                src.consume_data_bytes(arg)?;
                close_list(src, &mut stack, &mut done, false)?;
            }
            4 => {
                if arg == Some(0) {
                    close_list(src, &mut stack, &mut done, false)?;
                } else {
                    stack.push(FlatDataFrame::List {
                        remaining: arg,
                        break_after: false,
                    });
                }
            }
            5 => {
                if arg == Some(0) {
                    close_list(src, &mut stack, &mut done, false)?;
                } else {
                    stack.push(FlatDataFrame::Map {
                        remaining: arg,
                        awaiting_value: false,
                    });
                }
            }
            6 => {
                let Some(tag) = arg else {
                    return Err(DataStop::Skim);
                };
                if additional == 2 || additional == 3 {
                    let (bmaj, _, blen) = src.read_head()?;
                    if bmaj != 2 {
                        return Err(DataStop::Skim);
                    }
                    src.consume_data_bytes(blen)?;
                    close_list(src, &mut stack, &mut done, false)?;
                } else if tag == 102 {
                    let (omaj, _, olen) = src.read_head()?;
                    if omaj != 4 || (olen != Some(2) && olen.is_some()) {
                        return Err(DataStop::Skim);
                    }
                    let break_after = olen.is_none();
                    let (imaj, _, ival) = src.read_head()?;
                    if imaj != 0 || ival.is_none() {
                        return Err(DataStop::Skim);
                    }
                    let (fmaj, _, flen) = src.read_head()?;
                    if fmaj != 4 {
                        return Err(DataStop::Skim);
                    }
                    if flen == Some(0) {
                        close_list(src, &mut stack, &mut done, break_after)?;
                    } else {
                        stack.push(FlatDataFrame::List {
                            remaining: flen,
                            break_after,
                        });
                    }
                } else if (121..=127).contains(&tag) || (1280..=1400).contains(&tag) {
                    let (fmaj, _, flen) = src.read_head()?;
                    if fmaj != 4 {
                        return Err(DataStop::Skim);
                    }
                    if flen == Some(0) {
                        close_list(src, &mut stack, &mut done, false)?;
                    } else {
                        stack.push(FlatDataFrame::List {
                            remaining: flen,
                            break_after: false,
                        });
                    }
                } else {
                    return Err(DataStop::Skim);
                }
            }
            _ => return Err(DataStop::Skim),
        }
    }
    Ok(())
}

#[derive(Debug, Clone)]
enum ConstType {
    Integer,
    ByteString,
    String,
    Unit,
    Boolean,
    Data,
    Bls,
    Value,
    List(Box<ConstType>),
    Pair(Box<ConstType>, Box<ConstType>),
}

fn kind_step(pending: u32, top: u8, bad: bool, tag: u8) -> (u32, u8, bool) {
    if bad || pending == 0 {
        return (pending, top, true);
    }
    if tag == 7 {
        return if top == 2 {
            (pending, top, true)
        } else {
            (pending, top + 1, false)
        };
    }
    if tag == 5 || tag == 12 {
        return if top == 1 {
            (pending, 0, false)
        } else {
            (pending, top, true)
        };
    }
    if tag == 6 {
        return if top == 2 {
            (pending + 1, 0, false)
        } else {
            (pending, top, true)
        };
    }
    if tag == 14 || tag == 15 {
        return (pending, top, true);
    }
    if top == 0 {
        (pending - 1, 0, false)
    } else {
        (pending, top, true)
    }
}

fn parse_const_type(tags: &[u8], from: usize) -> (ConstType, usize) {
    let tag = tags[from];
    match tag {
        0 => (ConstType::Integer, from + 1),
        1 => (ConstType::ByteString, from + 1),
        2 => (ConstType::String, from + 1),
        3 => (ConstType::Unit, from + 1),
        4 => (ConstType::Boolean, from + 1),
        5 | 12 => {
            let (elem, next) = parse_const_type(tags, from + 1);
            (ConstType::List(Box::new(elem)), next)
        }
        6 => {
            let (first, mid) = parse_const_type(tags, from + 1);
            let (second, next) = parse_const_type(tags, mid);
            (ConstType::Pair(Box::new(first), Box::new(second)), next)
        }
        8 => (ConstType::Data, from + 1),
        9 | 10 | 11 => (ConstType::Bls, from + 1),
        13 => (ConstType::Value, from + 1),
        _ => unreachable!(),
    }
}

fn read_const_value(reader: &mut BitReader<'_>, root_ty: &ConstType) -> Result<(), (u8, usize)> {
    enum ValTask<'a> {
        Read(&'a ConstType),
        ListLoop(&'a ConstType),
    }

    let mut stack = vec![ValTask::Read(root_ty)];
    while let Some(task) = stack.pop() {
        match task {
            ValTask::ListLoop(elem_ty) => {
                let bit = reader.read_bits(1)?;
                if bit == 1 {
                    stack.push(ValTask::ListLoop(elem_ty));
                    stack.push(ValTask::Read(elem_ty));
                }
            }
            ValTask::Read(ty) => match ty {
                ConstType::Integer => {
                    let _ = reader.read_nat()?;
                }
                ConstType::ByteString => {
                    let _ = reader.read_flat_bytes()?;
                }
                ConstType::String => {
                    let bytes = reader.read_flat_bytes()?;
                    if std::str::from_utf8(&bytes).is_err() {
                        return Err((CLASS_INVALID_UTF8, reader.base_bits + reader.cursor));
                    }
                }
                ConstType::Unit => {}
                ConstType::Boolean => {
                    let _ = reader.read_bits(1)?;
                }
                ConstType::Data => {
                    reader.read_flat_data()?;
                }
                ConstType::Bls => {
                    return Err((CLASS_BLS_CONSTANT, reader.base_bits + reader.cursor));
                }
                ConstType::List(elem_ty) => {
                    stack.push(ValTask::ListLoop(elem_ty));
                }
                ConstType::Pair(first, second) => {
                    stack.push(ValTask::Read(second));
                    stack.push(ValTask::Read(first));
                }
                ConstType::Value => {
                    read_flat_value_const(reader)?;
                }
            },
        }
    }
    Ok(())
}

fn read_flat_value_const(reader: &mut BitReader<'_>) -> Result<(), (u8, usize)> {
    let mut prev_currency: Option<Vec<u8>> = None;
    let mut outer_invalid = false;

    while reader.read_bits(1)? == 1 {
        let currency = reader.read_flat_bytes()?;
        if currency.len() > MAX_VALUE_KEY_BYTES {
            return Err((CLASS_NON_CANONICAL_VALUE, reader.base_bits + reader.cursor));
        }
        if let Some(prev) = &prev_currency {
            if prev.as_slice() >= currency.as_slice() {
                outer_invalid = true;
            }
        }
        prev_currency = Some(currency);

        let mut prev_token: Option<Vec<u8>> = None;
        let mut inner_count: usize = 0;
        let mut inner_invalid = false;
        while reader.read_bits(1)? == 1 {
            let token = reader.read_flat_bytes()?;
            if token.len() > MAX_VALUE_KEY_BYTES {
                return Err((CLASS_NON_CANONICAL_VALUE, reader.base_bits + reader.cursor));
            }
            if let Some(prev) = &prev_token {
                if prev.as_slice() >= token.as_slice() {
                    inner_invalid = true;
                }
            }
            prev_token = Some(token);

            // Read zigzag quantity: must fit in i128 (i.e. raw unsigned zigzag fits in u128).
            let (raw_z, big) = reader.read_nat()?;
            if big {
                return Err((CLASS_NON_CANONICAL_VALUE, reader.base_bits + reader.cursor));
            }
            if raw_z == 0 {
                inner_invalid = true;
            }
            inner_count += 1;
        }
        if inner_invalid || inner_count == 0 {
            outer_invalid = true;
        }
    }

    if outer_invalid {
        return Err((CLASS_NON_CANONICAL_VALUE, reader.base_bits + reader.cursor));
    }
    Ok(())
}

fn classify_stored_plutus_script_uncached(script_bytes: &[u8]) -> PlutusDecodeOutcome {
    let Some((flat_start, flat_len)) = parse_script_decode_wrapper(script_bytes) else {
        return PlutusDecodeOutcome::Refused {
            class: CLASS_CBOR_NOT_BYTES,
            bit_offset: 0,
        };
    };
    let trailing = flat_start + flat_len < script_bytes.len();
    let flat_data = &script_bytes[flat_start..flat_start + flat_len];
    let mut reader = BitReader {
        data: flat_data,
        flat_bits: flat_len * 8,
        base_bits: flat_start * 8,
        cursor: 0,
    };

    // 1. Read 3 version components (clamped at 2 each, mirroring tickNat).
    let mut version_comps = [0u8; 3];
    for comp in &mut version_comps {
        match reader.read_nat() {
            Ok((acc, big)) => {
                *comp = if big || acc > 2 { 2 } else { acc as u8 };
            }
            Err((class, bit_offset)) => {
                return PlutusDecodeOutcome::Refused { class, bit_offset };
            }
        }
    }
    let major = version_comps[0];
    let minor = version_comps[1];
    let patch = version_comps[2];
    let at_least_v110 = major == 2 || (major == 1 && minor >= 1);

    // 2. Iteratively decode the single root term.
    enum TermTask {
        Term,
        LeaveLambda,
        ConstrFields { count: usize },
        CaseBranches,
    }

    let mut stack = vec![TermTask::Term];
    let mut binders: u64 = 0;
    let mut constr_case_depth: usize = 0;
    let mut open_term = false;

    while let Some(task) = stack.pop() {
        match task {
            TermTask::LeaveLambda => {
                binders -= 1;
            }
            TermTask::ConstrFields { count } => match reader.read_bits(1) {
                Ok(1) => {
                    stack.push(TermTask::ConstrFields { count: count + 1 });
                    stack.push(TermTask::Term);
                }
                Ok(0) => {
                    if count > MAX_CONSTR_FIELDS {
                        return PlutusDecodeOutcome::Refused {
                            class: CLASS_CONSTR_FIELDS_OVER_LIMIT,
                            bit_offset: reader.base_bits + reader.cursor,
                        };
                    }
                    constr_case_depth -= 1;
                }
                Ok(_) => unreachable!(),
                Err((class, bit_offset)) => {
                    return PlutusDecodeOutcome::Refused { class, bit_offset };
                }
            },
            TermTask::CaseBranches => match reader.read_bits(1) {
                Ok(1) => {
                    stack.push(TermTask::CaseBranches);
                    stack.push(TermTask::Term);
                }
                Ok(0) => {
                    constr_case_depth -= 1;
                }
                Ok(_) => unreachable!(),
                Err((class, bit_offset)) => {
                    return PlutusDecodeOutcome::Refused { class, bit_offset };
                }
            },
            TermTask::Term => {
                let tag = match reader.read_bits(4) {
                    Ok(t) => t,
                    Err((class, bit_offset)) => {
                        return PlutusDecodeOutcome::Refused { class, bit_offset };
                    }
                };
                match tag {
                    0 => {
                        // Var
                        match reader.read_word64() {
                            Ok(index) => {
                                let free = index == 0 || index > binders;
                                if constr_case_depth == 0 && free {
                                    open_term = true;
                                }
                            }
                            Err((class, bit_offset)) => {
                                return PlutusDecodeOutcome::Refused { class, bit_offset };
                            }
                        }
                    }
                    1 | 5 => {
                        // Delay | Force
                        stack.push(TermTask::Term);
                    }
                    2 => {
                        // Lambda
                        binders += 1;
                        stack.push(TermTask::LeaveLambda);
                        stack.push(TermTask::Term);
                    }
                    3 => {
                        // Apply
                        stack.push(TermTask::Term);
                        stack.push(TermTask::Term);
                    }
                    4 => {
                        // Constant: read type tag list, then value
                        let mut count: usize = 0;
                        let mut pending: u32 = 1;
                        let mut top: u8 = 0;
                        let mut bad = false;
                        let mut tags: Vec<u8> = Vec::with_capacity(8);
                        loop {
                            let more = match reader.read_bits(1) {
                                Ok(b) => b,
                                Err((class, bit_offset)) => {
                                    return PlutusDecodeOutcome::Refused { class, bit_offset };
                                }
                            };
                            if more == 0 {
                                if bad || pending != 0 {
                                    return PlutusDecodeOutcome::Refused {
                                        class: CLASS_UNKNOWN_CONSTANT_TYPE,
                                        bit_offset: reader.base_bits + reader.cursor,
                                    };
                                }
                                if count > MAX_TYPE_TAGS {
                                    return PlutusDecodeOutcome::Refused {
                                        class: CLASS_CONSTANT_TYPE_TOO_LARGE,
                                        bit_offset: reader.base_bits + reader.cursor,
                                    };
                                }
                                break;
                            }
                            let type_tag = match reader.read_bits(4) {
                                Ok(t) => t,
                                Err((class, bit_offset)) => {
                                    return PlutusDecodeOutcome::Refused { class, bit_offset };
                                }
                            };
                            let (np, nt, nb) = kind_step(pending, top, bad, type_tag);
                            pending = np;
                            top = nt;
                            bad = nb;
                            if type_tag != 7 && count + 1 <= MAX_TYPE_TAGS {
                                tags.push(type_tag);
                            }
                            count += 1;
                        }
                        let (ty, _) = parse_const_type(&tags, 0);
                        if let Err((class, bit_offset)) = read_const_value(&mut reader, &ty) {
                            return PlutusDecodeOutcome::Refused { class, bit_offset };
                        }
                    }
                    6 => {
                        // Error
                    }
                    7 => {
                        // Builtin
                        let builtin_tag = match reader.read_bits(7) {
                            Ok(t) => t,
                            Err((class, bit_offset)) => {
                                return PlutusDecodeOutcome::Refused { class, bit_offset };
                            }
                        };
                        if builtin_tag > MAX_BUILTIN_TAG {
                            return PlutusDecodeOutcome::Refused {
                                class: CLASS_UNAVAILABLE_BUILTIN,
                                bit_offset: reader.base_bits + reader.cursor,
                            };
                        }
                    }
                    8 => {
                        // Constr
                        if !at_least_v110 {
                            return PlutusDecodeOutcome::Refused {
                                class: CLASS_CONSTR_CASE_BEFORE_V110,
                                bit_offset: reader.base_bits + reader.cursor,
                            };
                        }
                        if let Err((class, bit_offset)) = reader.read_word64() {
                            return PlutusDecodeOutcome::Refused { class, bit_offset };
                        }
                        constr_case_depth += 1;
                        stack.push(TermTask::ConstrFields { count: 0 });
                    }
                    9 => {
                        // Case
                        if !at_least_v110 {
                            return PlutusDecodeOutcome::Refused {
                                class: CLASS_CONSTR_CASE_BEFORE_V110,
                                bit_offset: reader.base_bits + reader.cursor,
                            };
                        }
                        constr_case_depth += 1;
                        stack.push(TermTask::CaseBranches);
                        stack.push(TermTask::Term);
                    }
                    _ => {
                        return PlutusDecodeOutcome::Refused {
                            class: CLASS_UNKNOWN_TERM_TAG,
                            bit_offset: reader.base_bits + reader.cursor,
                        };
                    }
                }
            }
        }
    }

    // 3. Final padding and trailing bytes checks.
    let Some(q) = reader.next_set_bit() else {
        return PlutusDecodeOutcome::Refused {
            class: CLASS_FLAT_TRUNCATED,
            bit_offset: reader.base_bits + reader.flat_bits,
        };
    };
    if q + 1 != reader.flat_bits {
        return PlutusDecodeOutcome::Refused {
            class: CLASS_FLAT_BAD_PADDING,
            bit_offset: reader.base_bits + q + 1,
        };
    }
    if trailing {
        return PlutusDecodeOutcome::Refused {
            class: CLASS_CBOR_TRAILING_BYTES,
            bit_offset: reader.base_bits + reader.flat_bits,
        };
    }

    let available = major == 1 && minor <= 1 && patch == 0;
    let phase2_class = if !available {
        CLASS_VERSION_UNAVAILABLE
    } else if open_term {
        CLASS_OPEN_TERM
    } else {
        0
    };

    PlutusDecodeOutcome::Decoded {
        flat_start,
        flat_len,
        phase2_class,
    }
}

const DECODE_CACHE_MAX: usize = 256;

struct DecodeCache {
    entries: HashMap<[u8; 28], (PlutusDecodeOutcome, u64)>,
    clock: u64,
}

impl DecodeCache {
    fn new() -> Self {
        Self {
            entries: HashMap::with_capacity(64),
            clock: 0,
        }
    }

    fn classify(&mut self, script_hash: &[u8; 28], script_bytes: &[u8]) -> PlutusDecodeOutcome {
        self.clock += 1;
        if let Some((outcome, last_used)) = self.entries.get_mut(script_hash) {
            *last_used = self.clock;
            return *outcome;
        }
        let outcome = classify_stored_plutus_script_uncached(script_bytes);
        if self.entries.len() >= DECODE_CACHE_MAX {
            if let Some(oldest_key) = self
                .entries
                .iter()
                .min_by_key(|(_, (_, ts))| *ts)
                .map(|(k, _)| *k)
            {
                self.entries.remove(&oldest_key);
            }
        }
        self.entries.insert(*script_hash, (outcome, self.clock));
        outcome
    }
}

thread_local! {
    static PLUTUS_DECODE_CACHE: RefCell<DecodeCache> = RefCell::new(DecodeCache::new());
}

/// Classifies a stored Plutus script with thread-local caching. `script_hash`
/// must be the ledger hash of `script_bytes`.
pub fn classify_stored_plutus_script(
    script_hash: &[u8; 28],
    script_bytes: &[u8],
) -> PlutusDecodeOutcome {
    PLUTUS_DECODE_CACHE
        .try_with(|cell| {
            cell.try_borrow_mut()
                .ok()
                .map(|mut cache| cache.classify(script_hash, script_bytes))
        })
        .ok()
        .flatten()
        .unwrap_or_else(|| classify_stored_plutus_script_uncached(script_bytes))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cbor::write_cbor_bytes;
    use crate::hash::blake2b_224_prefixed;
    use uplc::ast::{DeBruijn, Name, Program};

    fn wrap_flat(src: &str) -> Vec<u8> {
        let program: Program<Name> = uplc::parser::program(src).unwrap();
        let flat = Program::<DeBruijn>::try_from(program)
            .unwrap()
            .to_flat()
            .unwrap();
        let mut out = Vec::new();
        write_cbor_bytes(&mut out, &flat);
        out
    }

    fn classify_v3(script_bytes: &[u8]) -> PlutusDecodeOutcome {
        classify_stored_plutus_script(&blake2b_224_prefixed(3, script_bytes), script_bytes)
    }

    #[test]
    fn accepts_valid_v110_and_detects_refusals() {
        let ok_script = wrap_flat("(program 1.1.0 (lam ctx (con unit ())))");
        assert!(matches!(
            classify_v3(&ok_script),
            PlutusDecodeOutcome::Decoded {
                phase2_class: 0,
                ..
            }
        ));

        // Not bytes
        assert!(matches!(
            classify_v3(&[0x00]),
            PlutusDecodeOutcome::Refused {
                class: CLASS_CBOR_NOT_BYTES,
                ..
            }
        ));

        // Trailing bytes after CBOR byte string
        let mut trailing = ok_script.clone();
        trailing.push(0x00);
        assert!(matches!(
            classify_v3(&trailing),
            PlutusDecodeOutcome::Refused {
                class: CLASS_CBOR_TRAILING_BYTES,
                ..
            }
        ));

        // Open term (free var index 1 at depth 0) -> phase2_class 11
        let open_flat = vec![0x01, 0x01, 0x00, 0x00, 0x11]; // v1.1.0, var(1), pad
        let mut open_wrapped = Vec::new();
        write_cbor_bytes(&mut open_wrapped, &open_flat);
        assert!(matches!(
            classify_v3(&open_wrapped),
            PlutusDecodeOutcome::Decoded {
                phase2_class: CLASS_OPEN_TERM,
                ..
            }
        ));

        // Version 1.2.0 -> phase2_class 5
        let bad_ver = wrap_flat("(program 1.2.0 (con unit ()))");
        assert!(matches!(
            classify_v3(&bad_ver),
            PlutusDecodeOutcome::Decoded {
                phase2_class: CLASS_VERSION_UNAVAILABLE,
                ..
            }
        ));
    }
}
