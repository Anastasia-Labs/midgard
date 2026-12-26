//! Iterative Cardano/Midgard native script decoder, validator, and evaluator,
//! plus versioned script header decoding and hashing.

use ahash::AHashSet;

use crate::cbor::{read_array_header, read_bytes, read_uint};
use crate::hash::blake2b_224_prefixed;

pub const MIDGARD_NATIVE_SCRIPT_MAX_DEPTH: usize = 16_384;
pub const MIDGARD_NATIVE_SCRIPT_MAX_NODE_COUNT: usize = 16_384;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u8)]
pub enum ScriptLanguage {
    NativeCardano = 0,
    PlutusV3 = 3,
    MidgardV1 = 128,
}

impl ScriptLanguage {
    pub fn from_tag(tag: u64) -> Option<Self> {
        match tag {
            0 => Some(Self::NativeCardano),
            3 => Some(Self::PlutusV3),
            128 => Some(Self::MidgardV1),
            _ => None,
        }
    }

    pub fn hash_prefix(self) -> u8 {
        self as u8
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum NativeScript {
    Sig([u8; 28]),
    All(Vec<NativeScript>),
    Any(Vec<NativeScript>),
    AtLeast {
        required: u64,
        scripts: Vec<NativeScript>,
    },
    After(u64),
    Before(u64),
}

/// Exact refusal classification matching `MidgardNativeScriptDecodingRefusalClasses`
/// and `decodeMidgardNativeScript`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeScriptDecodeError {
    Malformed,
    NodeLimit,
    DepthLimit,
}

enum DecodeFrame {
    All {
        scripts: Vec<NativeScript>,
        remaining: usize,
    },
    Any {
        scripts: Vec<NativeScript>,
        remaining: usize,
    },
    AtLeast {
        required: u64,
        scripts: Vec<NativeScript>,
        remaining: usize,
    },
}

/// Iteratively decodes a canonical Midgard native script, enforcing exact V1
/// depth (16,384) and node count (16,384) bounds without recursion.
pub fn decode_native_script(bytes: &[u8]) -> Result<NativeScript, NativeScriptDecodeError> {
    if bytes.is_empty() {
        return Err(NativeScriptDecodeError::Malformed);
    }
    let mut parents: Vec<DecodeFrame> = Vec::new();
    let mut cursor: usize = 0;
    let mut node_count: usize = 0;
    let mut completed: Option<NativeScript> = None;

    loop {
        if let Some(done) = completed.take() {
            match parents.last_mut() {
                None => {
                    if cursor != bytes.len() {
                        return Err(NativeScriptDecodeError::Malformed);
                    }
                    return Ok(done);
                }
                Some(DecodeFrame::All { scripts, remaining }) => {
                    scripts.push(done);
                    *remaining -= 1;
                    if *remaining == 0 {
                        if let Some(DecodeFrame::All { scripts, .. }) = parents.pop() {
                            completed = Some(NativeScript::All(scripts));
                        }
                    }
                    continue;
                }
                Some(DecodeFrame::Any { scripts, remaining }) => {
                    scripts.push(done);
                    *remaining -= 1;
                    if *remaining == 0 {
                        if let Some(DecodeFrame::Any { scripts, .. }) = parents.pop() {
                            completed = Some(NativeScript::Any(scripts));
                        }
                    }
                    continue;
                }
                Some(DecodeFrame::AtLeast {
                    scripts, remaining, ..
                }) => {
                    scripts.push(done);
                    *remaining -= 1;
                    if *remaining == 0 {
                        if let Some(DecodeFrame::AtLeast {
                            required, scripts, ..
                        }) = parents.pop()
                        {
                            completed = Some(NativeScript::AtLeast { required, scripts });
                        }
                    }
                    continue;
                }
            }
        }

        let depth = parents.len() + 1;
        if depth > MIDGARD_NATIVE_SCRIPT_MAX_DEPTH {
            return Err(NativeScriptDecodeError::DepthLimit);
        }
        node_count += 1;
        if node_count > MIDGARD_NATIVE_SCRIPT_MAX_NODE_COUNT {
            return Err(NativeScriptDecodeError::NodeLimit);
        }

        let (arr_len, next) = read_array_header(bytes, cursor, "native_script")
            .map_err(|_| NativeScriptDecodeError::Malformed)?;
        cursor = next;
        let (tag, next) = read_uint(bytes, cursor, "native_script.tag")
            .map_err(|_| NativeScriptDecodeError::Malformed)?;
        cursor = next;

        match tag {
            0 => {
                if arr_len != 2 {
                    return Err(NativeScriptDecodeError::Malformed);
                }
                let (key_slice, next) = read_bytes(bytes, cursor, "native_script.sig")
                    .map_err(|_| NativeScriptDecodeError::Malformed)?;
                cursor = next;
                let key_hash: [u8; 28] = key_slice
                    .try_into()
                    .map_err(|_| NativeScriptDecodeError::Malformed)?;
                completed = Some(NativeScript::Sig(key_hash));
            }
            1 | 2 => {
                if arr_len != 2 {
                    return Err(NativeScriptDecodeError::Malformed);
                }
                let (child_count, next) =
                    read_array_header(bytes, cursor, "native_script.children")
                        .map_err(|_| NativeScriptDecodeError::Malformed)?;
                cursor = next;
                if child_count == 0 {
                    completed = Some(if tag == 1 {
                        NativeScript::All(Vec::new())
                    } else {
                        NativeScript::Any(Vec::new())
                    });
                } else {
                    // Guard against huge declared child_count before allocation.
                    if child_count > bytes.len().saturating_sub(cursor) {
                        return Err(NativeScriptDecodeError::Malformed);
                    }
                    let scripts = Vec::with_capacity(child_count.min(256));
                    if tag == 1 {
                        parents.push(DecodeFrame::All {
                            scripts,
                            remaining: child_count,
                        });
                    } else {
                        parents.push(DecodeFrame::Any {
                            scripts,
                            remaining: child_count,
                        });
                    }
                }
            }
            3 => {
                if arr_len != 3 {
                    return Err(NativeScriptDecodeError::Malformed);
                }
                let (required, next) = read_uint(bytes, cursor, "native_script.atLeast.required")
                    .map_err(|_| NativeScriptDecodeError::Malformed)?;
                cursor = next;
                let (child_count, next) =
                    read_array_header(bytes, cursor, "native_script.atLeast.children")
                        .map_err(|_| NativeScriptDecodeError::Malformed)?;
                cursor = next;
                if child_count == 0 {
                    completed = Some(NativeScript::AtLeast {
                        required,
                        scripts: Vec::new(),
                    });
                } else {
                    if child_count > bytes.len().saturating_sub(cursor) {
                        return Err(NativeScriptDecodeError::Malformed);
                    }
                    let scripts = Vec::with_capacity(child_count.min(256));
                    parents.push(DecodeFrame::AtLeast {
                        required,
                        scripts,
                        remaining: child_count,
                    });
                }
            }
            4 | 5 => {
                if arr_len != 2 {
                    return Err(NativeScriptDecodeError::Malformed);
                }
                let (slot, next) = read_uint(bytes, cursor, "native_script.slot")
                    .map_err(|_| NativeScriptDecodeError::Malformed)?;
                cursor = next;
                completed = Some(if tag == 4 {
                    NativeScript::After(slot)
                } else {
                    NativeScript::Before(slot)
                });
            }
            _ => return Err(NativeScriptDecodeError::Malformed),
        }
    }
}

/// Iteratively evaluates a Midgard native script (zero recursion).
pub fn verify_native_script(
    script: &NativeScript,
    validity_start: Option<u64>,
    validity_end: Option<u64>,
    witness_signers: &AHashSet<[u8; 28]>,
) -> bool {
    enum Task<'a> {
        Visit(&'a NativeScript, usize),
        ReduceAll(usize),
        ReduceAny(usize),
        ReduceAtLeast { required: u64, count: usize },
    }

    let mut stack = vec![Task::Visit(script, 1)];
    let mut results: Vec<bool> = Vec::new();
    let mut node_count: usize = 0;

    while let Some(task) = stack.pop() {
        match task {
            Task::ReduceAll(count) => {
                let start = results.len() - count;
                let ok = results[start..].iter().all(|&b| b);
                results.truncate(start);
                results.push(ok);
            }
            Task::ReduceAny(count) => {
                let start = results.len() - count;
                let ok = results[start..].iter().any(|&b| b);
                results.truncate(start);
                results.push(ok);
            }
            Task::ReduceAtLeast { required, count } => {
                let start = results.len() - count;
                let trues = results[start..].iter().filter(|&&b| b).count() as u64;
                results.truncate(start);
                results.push(trues >= required);
            }
            Task::Visit(node, depth) => {
                if depth > MIDGARD_NATIVE_SCRIPT_MAX_DEPTH {
                    return false;
                }
                node_count += 1;
                if node_count > MIDGARD_NATIVE_SCRIPT_MAX_NODE_COUNT {
                    return false;
                }
                match node {
                    NativeScript::Sig(kh) => {
                        results.push(witness_signers.contains(kh));
                    }
                    NativeScript::After(slot) => {
                        results.push(validity_start.is_some_and(|s| s >= *slot));
                    }
                    NativeScript::Before(slot) => {
                        results.push(validity_end.is_some_and(|e| e <= *slot));
                    }
                    NativeScript::All(children) => {
                        stack.push(Task::ReduceAll(children.len()));
                        for child in children.iter().rev() {
                            stack.push(Task::Visit(child, depth + 1));
                        }
                    }
                    NativeScript::Any(children) => {
                        stack.push(Task::ReduceAny(children.len()));
                        for child in children.iter().rev() {
                            stack.push(Task::Visit(child, depth + 1));
                        }
                    }
                    NativeScript::AtLeast { required, scripts } => {
                        stack.push(Task::ReduceAtLeast {
                            required: *required,
                            count: scripts.len(),
                        });
                        for child in scripts.iter().rev() {
                            stack.push(Task::Visit(child, depth + 1));
                        }
                    }
                }
            }
        }
    }

    results.len() == 1 && results[0]
}

/// Decoded versioned script `[language_tag, payload_bytes]`.
#[derive(Debug, Clone)]
pub struct VersionedScript {
    pub language: ScriptLanguage,
    pub script_bytes: Vec<u8>,
    pub hash: [u8; 28],
    pub native_script: Option<NativeScript>,
}

/// Parses the outer versioned script header `[language_tag, payload_bytes]`
/// without decoding a NativeCardano payload.
pub fn parse_versioned_script_envelope(bytes: &[u8]) -> Option<(ScriptLanguage, &[u8])> {
    let (arr_len, next) = read_array_header(bytes, 0, "versioned_script").ok()?;
    if arr_len != 2 {
        return None;
    }
    let (tag, next) = read_uint(bytes, next, "versioned_script.tag").ok()?;
    let language = ScriptLanguage::from_tag(tag)?;
    let (payload, end) = read_bytes(bytes, next, "versioned_script.bytes").ok()?;
    if end != bytes.len() {
        return None;
    }
    Some((language, payload))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VersionedScriptError {
    HeaderMalformed,
    NativeMalformed,
    NativeNodeLimit,
    NativeDepthLimit,
}

/// Decodes a versioned script item (used in both script witnesses and output script_ref).
pub fn decode_versioned_script(bytes: &[u8]) -> Result<VersionedScript, VersionedScriptError> {
    let (language, payload) =
        parse_versioned_script_envelope(bytes).ok_or(VersionedScriptError::HeaderMalformed)?;
    let hash = blake2b_224_prefixed(language.hash_prefix(), payload);
    let native_script = if language == ScriptLanguage::NativeCardano {
        let parsed = decode_native_script(payload).map_err(|e| match e {
            NativeScriptDecodeError::Malformed => VersionedScriptError::NativeMalformed,
            NativeScriptDecodeError::NodeLimit => VersionedScriptError::NativeNodeLimit,
            NativeScriptDecodeError::DepthLimit => VersionedScriptError::NativeDepthLimit,
        })?;
        Some(parsed)
    } else {
        None
    };
    Ok(VersionedScript {
        language,
        script_bytes: payload.to_vec(),
        hash,
        native_script,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn decodes_and_evaluates_native_scripts() {
        // [0, h'<28 bytes>']
        let mut sig_cbor = vec![0x82, 0x00, 0x58, 0x1c];
        sig_cbor.extend_from_slice(&[0x11; 28]);
        let parsed = decode_native_script(&sig_cbor).unwrap();
        let mut signers = AHashSet::new();
        assert!(!verify_native_script(&parsed, None, None, &signers));
        signers.insert([0x11; 28]);
        assert!(verify_native_script(&parsed, None, None, &signers));

        // [4, 100] (after 100)
        let after_cbor = vec![0x82, 0x04, 0x18, 100];
        let after = decode_native_script(&after_cbor).unwrap();
        assert!(!verify_native_script(&after, None, None, &signers));
        assert!(!verify_native_script(&after, Some(99), None, &signers));
        assert!(verify_native_script(&after, Some(100), None, &signers));

        // [5, 200] (before 200)
        let before_cbor = vec![0x82, 0x05, 0x18, 200];
        let before = decode_native_script(&before_cbor).unwrap();
        assert!(!verify_native_script(&before, None, None, &signers));
        assert!(verify_native_script(&before, None, Some(200), &signers));
        assert!(!verify_native_script(&before, None, Some(201), &signers));
    }
}
