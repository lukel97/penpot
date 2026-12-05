//! A fast hasher for the renderer's own keys: shape indices, shape ids
//! and tiles. None comes from untrusted input, so the maps do not need
//! the flood resistance of the default SipHash, which costs a lot when
//! every shape lookup and every modifier goes through a map.

use std::collections::{HashMap, HashSet};
use std::hash::{BuildHasherDefault, Hasher};

/// Multiply-rotate hasher in the style of `rustc-hash`.
#[derive(Default, Clone, Copy)]
pub struct IdHasher {
    hash: u64,
}

const SEED: u64 = 0xf135_7aea_2e62_a9c5;

impl IdHasher {
    #[inline]
    fn add(&mut self, word: u64) {
        self.hash = self.hash.wrapping_add(word).wrapping_mul(SEED);
    }
}

impl Hasher for IdHasher {
    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        let (words, rest) = bytes.as_chunks::<8>();
        for word in words {
            self.add(u64::from_le_bytes(*word));
        }
        if !rest.is_empty() {
            let mut word = [0u8; 8];
            word[..rest.len()].copy_from_slice(rest);
            self.add(u64::from_le_bytes(word));
        }
    }

    #[inline]
    fn write_u8(&mut self, i: u8) {
        self.add(i as u64);
    }

    #[inline]
    fn write_u32(&mut self, i: u32) {
        self.add(i as u64);
    }

    #[inline]
    fn write_u64(&mut self, i: u64) {
        self.add(i);
    }

    #[inline]
    fn write_u128(&mut self, i: u128) {
        self.add(i as u64);
        self.add((i >> 64) as u64);
    }

    #[inline]
    fn write_usize(&mut self, i: usize) {
        self.add(i as u64);
    }

    #[inline]
    fn finish(&self) -> u64 {
        // A product carries a difference in its inputs only to higher bits,
        // and ids made one after another differ only in their last bytes,
        // the high bits of the last word read. The map takes its bucket
        // from the low bits and its tag from the top 7 bits of a `usize`,
        // bits 25 to 31 on wasm32, so mix every bit into all of them: the
        // murmur3 finalizer.
        let mut hash = self.hash;
        hash ^= hash >> 33;
        hash = hash.wrapping_mul(0xff51_afd7_ed55_8ccd);
        hash ^= hash >> 33;
        hash = hash.wrapping_mul(0xc4ce_b9fe_1a85_ec53);
        hash ^ (hash >> 33)
    }
}

pub type IdBuildHasher = BuildHasherDefault<IdHasher>;
pub type IdMap<K, V> = HashMap<K, V, IdBuildHasher>;
pub type IdSet<K> = HashSet<K, IdBuildHasher>;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tiles::Tile;
    use crate::uuid::Uuid;
    use std::collections::HashSet;
    use std::hash::{BuildHasher, Hash};

    fn hash_of(value: impl Hash) -> u64 {
        IdBuildHasher::default().hash_one(value)
    }

    #[test]
    fn equal_keys_hash_the_same() {
        let id = Uuid::new_v4();
        let (high, low) = id.as_u64_pair();
        assert_eq!(hash_of(id), hash_of(Uuid::from_u64_pair(high, low)));
        assert_eq!(hash_of(42usize), hash_of(42usize));
    }

    /// Low bits pick the bucket, the top 7 bits of a `usize` the tag: 1024
    /// random hashes fill about 640 of 1024 buckets and nearly all 128 tags.
    fn assert_spread(hashes: Vec<u64>) {
        let buckets: HashSet<u64> = hashes.iter().map(|h| h & 1023).collect();
        let wasm_tags: HashSet<u64> = hashes.iter().map(|h| (h & 0xffff_ffff) >> 25).collect();
        let native_tags: HashSet<u64> = hashes.iter().map(|h| h >> 57).collect();
        assert!(buckets.len() > 600, "{} buckets", buckets.len());
        assert!(wasm_tags.len() > 120, "{} wasm32 tags", wasm_tags.len());
        assert!(native_tags.len() > 120, "{} 64-bit tags", native_tags.len());
    }

    #[test]
    fn consecutive_indices_spread_over_buckets_and_tags() {
        assert_spread((0..1024usize).map(hash_of).collect());
    }

    #[test]
    fn ids_made_one_after_another_spread_over_buckets_and_tags() {
        // Ids made in the same millisecond differ in their last bytes.
        let (high, low) = (0x8a73_b170_7276_8012, 0x8008_d17f_862b_ca5c);
        assert_spread(
            (0..1024u64)
                .map(|i| hash_of(Uuid::from_u64_pair(high, low + i)))
                .collect(),
        );
    }

    #[test]
    fn neighbouring_tiles_spread_over_buckets_and_tags() {
        assert_spread(
            (0..32)
                .flat_map(|x| (0..32).map(move |y| hash_of(Tile(x - 16, y - 16))))
                .collect(),
        );
    }

    #[test]
    fn maps_find_what_they_hold() {
        let ids: Vec<Uuid> = (0..2000).map(|_| Uuid::new_v4()).collect();
        let map: IdMap<Uuid, usize> = ids.iter().enumerate().map(|(i, id)| (*id, i)).collect();
        for (i, id) in ids.iter().enumerate() {
            assert_eq!(map.get(id), Some(&i));
        }
    }
}
