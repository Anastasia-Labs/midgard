use super::*;

pub(super) fn encoded_node_record_len(node: &Node) -> usize {
    match node {
        Node::Leaf {
            prefix, key, value, ..
        } => 40 + prefix.len() + key.len() + value.len(),
        Node::Branch { prefix, branch, .. } => 44 + prefix.len() + branch.children.len() * 32,
    }
}

pub(super) fn encode_node_record(node: &Node) -> Result<Vec<u8>, String> {
    let prefix = node.prefix();
    let prefix_length = u8::try_from(prefix.len())
        .map_err(|_| "Architecture G record prefix exceeds u8".to_owned())?;
    let mut output = Vec::with_capacity(encoded_node_record_len(node));
    match node {
        Node::Leaf {
            hash, key, value, ..
        } => {
            output.push(1);
            output.extend_from_slice(hash);
            output.push(prefix_length);
            output.extend_from_slice(prefix);
            output.extend_from_slice(
                &u16::try_from(key.len())
                    .map_err(|_| "Architecture G record key exceeds u16".to_owned())?
                    .to_le_bytes(),
            );
            output.extend_from_slice(
                &u32::try_from(value.len())
                    .map_err(|_| "Architecture G record value exceeds u32".to_owned())?
                    .to_le_bytes(),
            );
            output.extend_from_slice(key);
            output.extend_from_slice(value);
        }
        Node::Branch { hash, branch, .. } => {
            output.push(2);
            output.extend_from_slice(hash);
            output.push(prefix_length);
            output.extend_from_slice(prefix);
            output.extend_from_slice(&branch.size.to_le_bytes());
            output.extend_from_slice(&branch.bitmap.to_le_bytes());
            output.extend_from_slice(branch.children.as_flattened());
        }
    }
    Ok(output)
}

pub(super) fn generated_reachable_ids(
    arena: &Arena,
    candidate: Hash,
) -> Result<Vec<usize>, String> {
    if candidate == EMPTY_ROOT {
        return Ok(Vec::new());
    }
    let root = arena.resolve(&candidate)?;
    let mut pending = vec![root];
    let mut visited = HashSet::new();
    let mut generated = Vec::new();
    while let Some(id) = pending.pop() {
        if !visited.insert(id) {
            continue;
        }
        let node = &arena.nodes[id];
        if let Node::Branch { branch, .. } = node {
            for hash in &branch.children {
                if let Some(child) = arena.ids.get(hash) {
                    pending.push(*child);
                }
            }
        }
        if id >= arena.base_count {
            generated.push(id);
        }
    }
    generated.sort_unstable_by_key(|id| arena.nodes[*id].hash());
    Ok(generated)
}

pub(super) fn encode_node_records_by_id(
    arena: &Arena,
    ids: &[usize],
) -> Result<Vec<Vec<u8>>, String> {
    ids.iter()
        .map(|id| encode_node_record(&arena.nodes[*id]))
        .collect()
}

// All or nothing: one bad record refuses the whole frame.
pub(super) fn parse_node_records(payload: &[u8]) -> Result<Vec<Node>, String> {
    let mut reader = Reader::new(payload);
    let mut nodes = Vec::new();
    while reader.remaining() != 0 {
        nodes.push(
            parse_node(&mut reader)
                .map_err(|error| format!("Architecture G node record is invalid: {error}"))?,
        );
    }
    Ok(nodes)
}

pub(super) fn read_hash(bytes: &[u8], field: &str) -> Result<Hash, String> {
    bytes
        .try_into()
        .map_err(|_| format!("Architecture G {field} must contain exactly 32 bytes"))
}

pub(super) fn read_id(bytes: &[u8], field: &str) -> Result<[u8; 16], String> {
    bytes
        .try_into()
        .map_err(|_| format!("Architecture G {field} must contain exactly 16 bytes"))
}
