//! Pure-Rust CRC32C (Castagnoli, polynomial 0x82F63B78) with runtime SSE4.2
//! hardware acceleration on x86_64 and compile-time slice-by-8 fallback.

const CASTAGNOLI_POLY: u32 = 0x82F6_3B78;

const fn build_tables() -> [[u32; 256]; 8] {
    let mut tables = [[0u32; 256]; 8];
    let mut i = 0usize;
    while i < 256 {
        let mut crc = i as u32;
        let mut bit = 0;
        while bit < 8 {
            if crc & 1 != 0 {
                crc = (crc >> 1) ^ CASTAGNOLI_POLY;
            } else {
                crc >>= 1;
            }
            bit += 1;
        }
        tables[0][i] = crc;
        i += 1;
    }

    let mut t = 1usize;
    while t < 8 {
        let mut j = 0usize;
        while j < 256 {
            let prev = tables[t - 1][j];
            tables[t][j] = (prev >> 8) ^ tables[0][(prev & 0xFF) as usize];
            j += 1;
        }
        t += 1;
    }
    tables
}

static TABLES: [[u32; 256]; 8] = build_tables();

#[inline]
pub fn crc32c(data: &[u8]) -> u32 {
    crc32c_append(0, data)
}

#[inline]
pub fn crc32c_append(prev_crc: u32, data: &[u8]) -> u32 {
    let init = !prev_crc;
    #[cfg(target_arch = "x86_64")]
    {
        if std::arch::is_x86_feature_detected!("sse4.2") {
            // SAFETY: SSE4.2 support was checked immediately above.
            return !unsafe { crc32c_sse42_raw(init, data) };
        }
    }
    !crc32c_software_raw(init, data)
}

pub fn crc32c_software(prev_crc: u32, data: &[u8]) -> u32 {
    !crc32c_software_raw(!prev_crc, data)
}

#[inline]
fn crc32c_software_raw(mut crc: u32, mut data: &[u8]) -> u32 {
    while data.len() >= 8 {
        let lo = u32::from_le_bytes([data[0], data[1], data[2], data[3]]) ^ crc;
        let hi = u32::from_le_bytes([data[4], data[5], data[6], data[7]]);
        crc = TABLES[7][(lo & 0xFF) as usize]
            ^ TABLES[6][((lo >> 8) & 0xFF) as usize]
            ^ TABLES[5][((lo >> 16) & 0xFF) as usize]
            ^ TABLES[4][((lo >> 24) & 0xFF) as usize]
            ^ TABLES[3][(hi & 0xFF) as usize]
            ^ TABLES[2][((hi >> 8) & 0xFF) as usize]
            ^ TABLES[1][((hi >> 16) & 0xFF) as usize]
            ^ TABLES[0][((hi >> 24) & 0xFF) as usize];
        data = &data[8..];
    }
    for &b in data {
        crc = (crc >> 8) ^ TABLES[0][((crc ^ u32::from(b)) & 0xFF) as usize];
    }
    crc
}

#[cfg(target_arch = "x86_64")]
#[target_feature(enable = "sse4.2")]
unsafe fn crc32c_sse42_raw(init: u32, mut data: &[u8]) -> u32 {
    use std::arch::x86_64::{_mm_crc32_u64, _mm_crc32_u8};

    let mut crc = u64::from(init);
    while data.len() >= 8 {
        let word = u64::from_le_bytes([
            data[0], data[1], data[2], data[3], data[4], data[5], data[6], data[7],
        ]);
        crc = _mm_crc32_u64(crc, word);
        data = &data[8..];
    }
    let mut crc32 = crc as u32;
    for &b in data {
        crc32 = _mm_crc32_u8(crc32, b);
    }
    crc32
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn rfc3720_check_vector() {
        assert_eq!(crc32c(b""), 0x0000_0000);
        assert_eq!(crc32c(b"123456789"), 0xE306_9283);
        assert_eq!(crc32c_software(0, b"123456789"), 0xE306_9283);
    }

    #[test]
    fn hardware_matches_software_all_lengths_and_splits() {
        let mut buf = vec![0u8; 1024];
        for (i, b) in buf.iter_mut().enumerate() {
            *b = ((i * 31 + 17) & 0xFF) as u8;
        }
        for len in 0..=513 {
            let slice = &buf[..len];
            let hw = crc32c(slice);
            let sw = crc32c_software(0, slice);
            assert_eq!(hw, sw, "mismatch at len={len}");
            if len > 1 {
                let split = len / 3;
                let inc = crc32c_append(crc32c(&slice[..split]), &slice[split..]);
                assert_eq!(inc, hw, "incremental mismatch at len={len}");
            }
        }
    }
}
