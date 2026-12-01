use super::*;

#[derive(Clone)]
pub(super) struct Arena {
    pub(super) nodes: Vec<Node>,
    pub(super) ids: HashMap<Hash, usize>,
    pub(super) root: Option<usize>,
    pub(super) base_count: usize,
}

impl Arena {
    pub(super) fn new() -> Self {
        Self {
            nodes: Vec::new(),
            ids: HashMap::new(),
            root: None,
            base_count: 0,
        }
    }

    pub(super) fn append(&mut self, node: Node) -> Result<usize, String> {
        let hash = node.hash();
        if let Some(id) = self.ids.get(&hash) {
            if self.nodes[*id] != node {
                return Err("Architecture F content hash collision".to_owned());
            }
            return Ok(*id);
        }
        if self.nodes.len() >= ABSOLUTE_MAX_ARENA_NODES {
            return Err("Architecture F arena node cap exceeded".to_owned());
        }
        let id = self.nodes.len();
        self.nodes.push(node);
        self.ids.insert(hash, id);
        Ok(id)
    }

    pub(super) fn append_leaf(
        &mut self,
        prefix: Vec<u8>,
        key: Vec<u8>,
        value: Vec<u8>,
    ) -> Result<usize, String> {
        let hash = leaf_hash(&prefix, &value)?;
        self.append(Node::Leaf {
            hash,
            prefix,
            key,
            value,
        })
    }

    pub(super) fn append_branch(
        &mut self,
        prefix: Vec<u8>,
        children: [Option<Hash>; 16],
        size: u64,
    ) -> Result<usize, String> {
        let merkle = branch_merkle(&children);
        let hash = branch_hash(&prefix, &merkle);
        self.append(Node::Branch {
            hash,
            prefix,
            children,
            size,
            merkle,
        })
    }

    pub(super) fn append_updated_branch(
        &mut self,
        source_id: usize,
        branch: usize,
        child: Option<Hash>,
        size: u64,
    ) -> Result<usize, String> {
        let (prefix, mut children, mut merkle) = match &self.nodes[source_id] {
            Node::Branch {
                prefix,
                children,
                merkle,
                ..
            } => (prefix.clone(), *children, *merkle),
            _ => return Err("Architecture F update source is not a branch".to_owned()),
        };
        children[branch] = child;
        let mut index = 16 + branch;
        let mut current = child.unwrap_or(ZERO_HASH);
        while index > 1 {
            let sibling_index = index ^ 1;
            let sibling = if sibling_index >= 16 {
                children[sibling_index - 16].unwrap_or(ZERO_HASH)
            } else {
                merkle[sibling_index - 1]
            };
            current = if index % 2 == 0 {
                digest(&[&current, &sibling])
            } else {
                digest(&[&sibling, &current])
            };
            index >>= 1;
            merkle[index - 1] = current;
        }
        let hash = branch_hash(&prefix, &merkle);
        self.append(Node::Branch {
            hash,
            prefix,
            children,
            size,
            merkle,
        })
    }

    pub(super) fn resolve(&self, hash: &Hash) -> Result<usize, String> {
        self.ids.get(hash).copied().ok_or_else(|| {
            format!(
                "Architecture F mutation crossed unavailable frontier {}",
                hex(hash)
            )
        })
    }

    pub(super) fn insert_at(
        &mut self,
        id: Option<usize>,
        cursor: usize,
        path: &[u8],
        key: &[u8],
        value: &[u8],
    ) -> Result<usize, String> {
        let Some(id) = id else {
            return self.append_leaf(path[cursor..].to_vec(), key.to_vec(), value.to_vec());
        };
        enum InsertPlan {
            LeafSplit {
                shared: usize,
                old_nibble: usize,
                new_nibble: usize,
            },
            BranchSplit {
                shared: usize,
                old_nibble: usize,
                new_nibble: usize,
                inserted_size: u64,
            },
            BranchDescend {
                path_index: usize,
                branch: usize,
                child_hash: Option<Hash>,
                inserted_size: u64,
            },
        }
        let plan = match &self.nodes[id] {
            Node::Leaf {
                prefix,
                key: node_key,
                ..
            } => {
                if node_key.as_slice() == key {
                    return Err(format!("Architecture F key already exists: {}", hex(key)));
                }
                let remaining = &path[cursor..];
                let shared = common_prefix_length(prefix, remaining);
                if shared >= prefix.len()
                    || shared >= remaining.len()
                    || prefix[shared] == remaining[shared]
                {
                    return Err("Architecture F leaf split did not diverge".to_owned());
                }
                InsertPlan::LeafSplit {
                    shared,
                    old_nibble: prefix[shared] as usize,
                    new_nibble: remaining[shared] as usize,
                }
            }
            Node::Branch {
                prefix,
                children,
                size,
                ..
            } => {
                let inserted_size = size
                    .checked_add(1)
                    .filter(|value| *value <= MAX_SAFE_TRIE_SIZE)
                    .ok_or_else(|| "Architecture F trie size overflow".to_owned())?;
                let remaining = &path[cursor..];
                let shared = common_prefix_length(prefix, remaining);
                if shared < prefix.len() {
                    if shared >= remaining.len() || prefix[shared] == remaining[shared] {
                        return Err("Architecture F branch split did not diverge".to_owned());
                    }
                    InsertPlan::BranchSplit {
                        shared,
                        old_nibble: prefix[shared] as usize,
                        new_nibble: remaining[shared] as usize,
                        inserted_size,
                    }
                } else {
                    let path_index = cursor + prefix.len();
                    if path_index >= path.len() {
                        return Err("Architecture F path ended at a branch".to_owned());
                    }
                    let branch = path[path_index] as usize;
                    InsertPlan::BranchDescend {
                        path_index,
                        branch,
                        child_hash: children[branch],
                        inserted_size,
                    }
                }
            }
        };
        match plan {
            InsertPlan::LeafSplit {
                shared,
                old_nibble,
                new_nibble,
            } => {
                let (shared_prefix, old_tail, node_key, node_value) = match &self.nodes[id] {
                    Node::Leaf {
                        prefix,
                        key: node_key,
                        value: node_value,
                        ..
                    } => (
                        prefix[..shared].to_vec(),
                        prefix[shared + 1..].to_vec(),
                        node_key.clone(),
                        node_value.clone(),
                    ),
                    _ => unreachable!(),
                };
                let remaining = &path[cursor..];
                let old_leaf = self.append_leaf(old_tail, node_key, node_value)?;
                let new_leaf = self.append_leaf(
                    remaining[shared + 1..].to_vec(),
                    key.to_vec(),
                    value.to_vec(),
                )?;
                let mut children = [None; 16];
                children[old_nibble] = Some(self.nodes[old_leaf].hash());
                children[new_nibble] = Some(self.nodes[new_leaf].hash());
                self.append_branch(shared_prefix, children, 2)
            }
            InsertPlan::BranchSplit {
                shared,
                old_nibble,
                new_nibble,
                inserted_size,
            } => {
                let (shared_prefix, old_tail, children, size) = match &self.nodes[id] {
                    Node::Branch {
                        prefix,
                        children,
                        size,
                        ..
                    } => (
                        prefix[..shared].to_vec(),
                        prefix[shared + 1..].to_vec(),
                        *children,
                        *size,
                    ),
                    _ => unreachable!(),
                };
                let remaining = &path[cursor..];
                let old_branch = self.append_branch(old_tail, children, size)?;
                let new_leaf = self.append_leaf(
                    remaining[shared + 1..].to_vec(),
                    key.to_vec(),
                    value.to_vec(),
                )?;
                let mut split_children = [None; 16];
                split_children[old_nibble] = Some(self.nodes[old_branch].hash());
                split_children[new_nibble] = Some(self.nodes[new_leaf].hash());
                self.append_branch(shared_prefix, split_children, inserted_size)
            }
            InsertPlan::BranchDescend {
                path_index,
                branch,
                child_hash,
                inserted_size,
            } => {
                let child_id = child_hash
                    .as_ref()
                    .map(|child| self.resolve(child))
                    .transpose()?;
                let inserted = self.insert_at(child_id, path_index + 1, path, key, value)?;
                self.append_updated_branch(
                    id,
                    branch,
                    Some(self.nodes[inserted].hash()),
                    inserted_size,
                )
            }
        }
    }

    pub(super) fn delete_at(
        &mut self,
        id: usize,
        cursor: usize,
        path: &[u8],
        key: &[u8],
    ) -> Result<Option<usize>, String> {
        let (path_index, branch, child_hash, size) = match &self.nodes[id] {
            Node::Leaf {
                prefix,
                key: node_key,
                ..
            } => {
                if node_key.as_slice() != key || prefix.as_slice() != &path[cursor..] {
                    return Err(format!("Architecture F key is absent: {}", hex(key)));
                }
                return Ok(None);
            }
            Node::Branch {
                prefix,
                children,
                size,
                ..
            } => {
                if !path[cursor..].starts_with(prefix) {
                    return Err(format!("Architecture F key is absent: {}", hex(key)));
                }
                let path_index = cursor + prefix.len();
                if path_index >= path.len() {
                    return Err(format!("Architecture F key is absent: {}", hex(key)));
                }
                let branch = path[path_index] as usize;
                let child_hash = children[branch]
                    .ok_or_else(|| format!("Architecture F key is absent: {}", hex(key)))?;
                (path_index, branch, child_hash, *size)
            }
        };
        let child_id = self.resolve(&child_hash)?;
        let deleted = self.delete_at(child_id, path_index + 1, path, key)?;
        let updated_child = deleted.map(|child| self.nodes[child].hash());
        let mut remaining_count = 0usize;
        let mut only: Option<(usize, Hash)> = None;
        if let Node::Branch { children, .. } = &self.nodes[id] {
            for (index, slot) in children.iter().enumerate() {
                let child = if index == branch {
                    updated_child
                } else {
                    *slot
                };
                if let Some(hash) = child {
                    remaining_count += 1;
                    if remaining_count == 1 {
                        only = Some((index, hash));
                    } else {
                        break;
                    }
                }
            }
        }
        match remaining_count {
            0 => Ok(None),
            1 => {
                let (only_index, only_hash) = only.unwrap();
                let child_id = self.resolve(&only_hash)?;
                let mut collapsed_prefix = Vec::with_capacity(
                    self.nodes[id].prefix().len() + 1 + self.nodes[child_id].prefix().len(),
                );
                collapsed_prefix.extend_from_slice(self.nodes[id].prefix());
                collapsed_prefix.push(only_index as u8);
                collapsed_prefix.extend_from_slice(self.nodes[child_id].prefix());
                match &self.nodes[child_id] {
                    Node::Leaf { key, value, .. } => {
                        let (k, v) = (key.clone(), value.clone());
                        self.append_leaf(collapsed_prefix, k, v).map(Some)
                    }
                    Node::Branch { children, size, .. } => {
                        let (c, s) = (*children, *size);
                        self.append_branch(collapsed_prefix, c, s).map(Some)
                    }
                }
            }
            _ => self
                .append_updated_branch(id, branch, updated_child, size - 1)
                .map(Some),
        }
    }

    #[cfg(test)]
    pub(super) fn apply_event(&mut self, ops: &[Op]) -> Result<Hash, String> {
        let paths: Vec<[u8; 64]> = ops
            .iter()
            .map(|op| match op {
                Op::Insert { key, .. } | Op::Delete { key } => path_nibbles(key),
            })
            .collect();
        self.apply_event_with_paths(ops, &paths)
    }

    pub(super) fn apply_event_with_paths(
        &mut self,
        ops: &[Op],
        paths: &[[u8; 64]],
    ) -> Result<Hash, String> {
        let mut root = self.root;
        for (op, path) in ops.iter().zip(paths.iter()) {
            match op {
                Op::Insert { key, value } => {
                    root = Some(self.insert_at(root, 0, path, key, value)?);
                }
                Op::Delete { key } => {
                    let root_id =
                        root.ok_or_else(|| format!("Architecture F key is absent: {}", hex(key)))?;
                    root = self.delete_at(root_id, 0, path, key)?;
                }
            }
        }
        self.root = root;
        Ok(root.map(|id| self.nodes[id].hash()).unwrap_or(EMPTY_ROOT))
    }
}
