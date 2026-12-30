mod common;

use std::time::Duration;

use common::{encode_stream, fresh_temp_dir, OwnerClient};
use midgard_mpf_event_flat_wasm::{inspect_db_root, storage::KvStore, EMPTY_ROOT};

fn encode_insert_stream(base_root: [u8; 32], start: u64, count: u64) -> Vec<u8> {
    let ops: Vec<(u8, [u8; 32], Option<[u8; 64]>)> = (start..start + count)
        .map(|i| {
            let mut key = [0u8; 32];
            key[24..].copy_from_slice(&i.to_be_bytes());
            let mut val = [0xab; 64];
            val[0..8].copy_from_slice(&i.to_le_bytes());
            (1u8, key, Some(val))
        })
        .collect();
    encode_stream(base_root, &[ops])
}

#[test]
fn sigkill_mid_promote_recovers_cleanly_to_last_durable_or_committed_root() {
    let dir = fresh_temp_dir("sigkill");
    let mut expected_root = EMPTY_ROOT;
    let mut next_key = 0u64;

    // Step 1: Seed 3 clean blocks via RPC and confirm ZERO NeedNodes!
    {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, p) = client.request(3, &EMPTY_ROOT);
        assert_eq!(k, 6);
        assert_eq!(p, EMPTY_ROOT.to_vec());

        for _ in 0..3 {
            let (k, p) = client.request(7, &expected_root);
            assert_eq!(k, 8);
            let gen_id: [u8; 16] = p[..16].try_into().unwrap();

            let mut apply_payload = gen_id.to_vec();
            apply_payload.extend_from_slice(&encode_insert_stream(expected_root, next_key, 2_000));
            let (k, p) = client.request(9, &apply_payload);
            assert_eq!(
                k, 10,
                "KV-backed ApplyEvents must answer Applied directly (zero NeedNodes)"
            );
            let candidate: [u8; 32] = p[16..48].try_into().unwrap();

            let mut promo_payload = gen_id.to_vec();
            promo_payload.extend_from_slice(&0u64.to_le_bytes());
            let (k, p) = client.request(29, &promo_payload);
            assert_eq!(k, 30, "expected EpochPromoted");
            assert_eq!(&p[..32], &candidate);

            expected_root = candidate;
            next_key += 2_000;
        }
        client.shutdown();
    }

    assert_eq!(inspect_db_root(&dir).unwrap(), Some(expected_root));

    // Step 2: Repeatedly fork + apply 15,000 ops and send SIGKILL at varying
    // millisecond offsets while PromoteEpoch is flushing to disk!
    for round in 0..8u64 {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, diag) = client.request(17, &[]);
        assert_eq!(k, 18);
        let current_root: [u8; 32] = diag[..32].try_into().unwrap();
        assert_eq!(current_root, expected_root);

        let (k, p) = client.request(7, &current_root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();

        // Alternate single-header and four-header batches at the same
        // total operation count. No prefix can become a durable tip.
        let children = if round % 2 == 0 { 1 } else { 4 };
        let count = 15_000 / children;
        let mut candidate = current_root;
        let mut roots = Vec::new();
        for child in 0..children {
            let mut payload = gen_id.to_vec();
            payload.extend_from_slice(&encode_insert_stream(
                candidate,
                next_key + child * count,
                count,
            ));
            let (k, p) = client.request(if child == 0 { 9 } else { 54 }, &payload);
            assert_eq!(k, 10);
            candidate = p[16..48].try_into().unwrap();
            roots.push(candidate);
        }

        let mut promo_payload = gen_id.to_vec();
        promo_payload.extend_from_slice(&0u64.to_le_bytes());
        client.send_only(29, &promo_payload);

        // Sleep 0..14 ms so SIGKILL lands before, during, or right after WAL fsync!
        std::thread::sleep(Duration::from_millis(round * 2));
        client.kill_sigkill();

        // Recover: verify durable root is strictly either `current_root` or `candidate`,
        // and EVERY node in its closure is intact and hash-verified!
        let kv = KvStore::open(&dir, 32 * 1024 * 1024).unwrap();
        let recovered = kv.durable_root().unwrap();
        assert!(
            recovered == current_root || recovered == candidate,
            "round {round}: recovered unexpected root"
        );
        // Every new root, including each intermediate, commits together.
        for root in &roots {
            assert_eq!(kv.has_root(root).unwrap(), recovered == candidate);
        }
        let mut stack = if recovered == candidate {
            roots
        } else {
            vec![recovered]
        };
        let mut seen = std::collections::HashSet::new();
        while let Some(h) = stack.pop() {
            if !seen.insert(h) {
                continue;
            }
            let node = kv
                .get_node(&h)
                .unwrap()
                .expect("closure node missing after SIGKILL");
            if let midgard_mpf_event_flat_wasm::Node::Branch { children, .. } = node {
                for c in children.iter().flatten() {
                    stack.push(*c);
                }
            }
        }
        assert!(
            seen.len() > 6_000,
            "closure must hold all live leaves/branches"
        );
        drop(kv);

        if recovered == candidate {
            expected_root = candidate;
            next_key += 15_000;
        }
    }

    // Step 3: Verify normal operation + witness generation + epoch prune works cleanly after SIGKILLs!
    {
        let mut client = OwnerClient::spawn(&dir, 64 * 1024 * 1024);
        let (k, diag) = client.request(17, &[]);
        assert_eq!(k, 18);
        assert_eq!(&diag[..32], &expected_root);

        // Generate a membership proof for key 0 directly from the recovered KV store!
        let mut w_req = Vec::new();
        w_req.extend_from_slice(&expected_root);
        w_req.push(1); // Membership
        let key0 = [0u8; 32];
        w_req.extend_from_slice(&(key0.len() as u32).to_le_bytes());
        w_req.extend_from_slice(&key0);
        let (k, wp) = client.request(39, &w_req);
        assert_eq!(k, 40, "expected WitnessProof");
        assert_eq!(wp[0], 1, "key 0 must be found");

        // Promote one final block cleanly.
        let (k, p) = client.request(7, &expected_root);
        assert_eq!(k, 8);
        let gen_id: [u8; 16] = p[..16].try_into().unwrap();
        let mut apply_payload = gen_id.to_vec();
        apply_payload.extend_from_slice(&encode_insert_stream(expected_root, next_key, 500));
        let (k, _) = client.request(9, &apply_payload);
        assert_eq!(k, 10);
        let mut promo_payload = gen_id.to_vec();
        promo_payload.extend_from_slice(&0u64.to_le_bytes());
        let (k, p) = client.request(29, &promo_payload);
        assert_eq!(k, 30);
        let tip_epoch = u64::from_le_bytes(p[32..40].try_into().unwrap());

        // Prune before tip_epoch cleanly.
        let (k, _) = client.request(33, &tip_epoch.to_le_bytes());
        assert_eq!(k, 34, "expected EpochPruned");

        client.shutdown();
    }

    let _ = std::fs::remove_dir_all(&dir);
}
