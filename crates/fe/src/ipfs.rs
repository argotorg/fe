//! The IPFS CIDv0 of a file, as `ipfs add --only-hash` computes it with its
//! defaults: the file is split into 256 KiB chunks, each chunk becomes a
//! UnixFS file node, and the nodes are linked in a balanced DAG of at most
//! 174 links per node. The CID is the sha2-256 multihash of the root node.
//! solc embeds the same hash of its metadata in its bytecode.

use sha2::{Digest, Sha256};

const CHUNK_SIZE: usize = 256 * 1024;
const MAX_LINKS: usize = 174;

/// A node of the DAG, as its parent links to it.
struct Node {
    /// The node's multihash.
    hash: [u8; 34],
    /// The bytes of the file under the node.
    file_size: u64,
    /// The encoded size of the node and all nodes under it.
    dag_size: u64,
}

/// The sha2-256 multihash (`0x12 0x20` and the digest) that the CIDv0 of
/// `data` encodes in base58.
pub fn cid_v0_multihash(data: &[u8]) -> [u8; 34] {
    let mut level: Vec<Node> = if data.is_empty() {
        vec![leaf(&[])]
    } else {
        data.chunks(CHUNK_SIZE).map(leaf).collect()
    };
    while level.len() > 1 {
        level = level.chunks(MAX_LINKS).map(parent).collect();
    }
    level.pop().expect("one root").hash
}

fn leaf(chunk: &[u8]) -> Node {
    // UnixFS Data: Type = File, Data = chunk, filesize.
    let mut unixfs = vec![0x08, 0x02];
    if !chunk.is_empty() {
        unixfs.push(0x12);
        varint(&mut unixfs, chunk.len() as u64);
        unixfs.extend_from_slice(chunk);
    }
    unixfs.push(0x18);
    varint(&mut unixfs, chunk.len() as u64);
    // PBNode: Data.
    let mut block = vec![0x0a];
    varint(&mut block, unixfs.len() as u64);
    block.extend_from_slice(&unixfs);
    Node {
        hash: multihash(&block),
        file_size: chunk.len() as u64,
        dag_size: block.len() as u64,
    }
}

fn parent(children: &[Node]) -> Node {
    let file_size: u64 = children.iter().map(|child| child.file_size).sum();
    // PBNode: the links come before the data.
    let mut block = Vec::new();
    for child in children {
        // PBLink: Hash, an empty Name, Tsize.
        let mut link = vec![0x0a, child.hash.len() as u8];
        link.extend_from_slice(&child.hash);
        link.extend_from_slice(&[0x12, 0x00, 0x18]);
        varint(&mut link, child.dag_size);
        block.push(0x12);
        varint(&mut block, link.len() as u64);
        block.extend_from_slice(&link);
    }
    // UnixFS Data: Type = File, filesize, and the size of each child.
    let mut unixfs = vec![0x08, 0x02, 0x18];
    varint(&mut unixfs, file_size);
    for child in children {
        unixfs.push(0x20);
        varint(&mut unixfs, child.file_size);
    }
    block.push(0x0a);
    varint(&mut block, unixfs.len() as u64);
    block.extend_from_slice(&unixfs);
    Node {
        hash: multihash(&block),
        file_size,
        dag_size: block.len() as u64 + children.iter().map(|child| child.dag_size).sum::<u64>(),
    }
}

fn multihash(block: &[u8]) -> [u8; 34] {
    let mut hash = [0; 34];
    hash[0] = 0x12;
    hash[1] = 0x20;
    hash[2..].copy_from_slice(&Sha256::digest(block));
    hash
}

fn varint(out: &mut Vec<u8>, mut value: u64) {
    while value >= 0x80 {
        out.push((value as u8) | 0x80);
        value >>= 7;
    }
    out.push(value as u8);
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `len` bytes of `i % 251`.
    fn pattern(len: usize) -> Vec<u8> {
        (0..len).map(|i| (i % 251) as u8).collect()
    }

    /// The expected hashes come from `ipfs-only-hash` 4.0.0, which hashes as
    /// `ipfs add --only-hash` does.
    #[test]
    fn matches_ipfs() {
        let cases: [(&str, Vec<u8>, &str); 8] = [
            (
                "empty",
                Vec::new(),
                "1220bfccda787baba32b59c78450ac3d20b633360b43992c77289f9ed46d843561e6",
            ),
            (
                "x",
                b"x".to_vec(),
                "12205910a635e5b44201ae883796c2c1c90d81049741c26f36aadc58e53a533a9415",
            ),
            (
                "hello world",
                b"hello world".to_vec(),
                "1220f852c7fa62f971817f54d8a80dcd63fcf7098b3cbde9ae8ec1ee449013ec5db0",
            ),
            (
                "one full chunk",
                pattern(CHUNK_SIZE),
                "1220f529a685dcff99c05fbbb96250894863e4ac303b702ae783b3dabeabba070092",
            ),
            (
                "one byte past a chunk",
                pattern(CHUNK_SIZE + 1),
                "12205ab4c32d3729bfd010902ac2e8aa93145ef57d49aa19ad5f1fee56af505cd978",
            ),
            (
                "three chunks",
                pattern(2 * CHUNK_SIZE + 1000),
                "1220a7847a293c76d029083117d5ecd97261dc48a77cb110f3121a8cb0192c88109e",
            ),
            (
                "a full parent",
                pattern(MAX_LINKS * CHUNK_SIZE),
                "122083c2135fd7f9d04c3ca9168a96aac7a5094544bec5ab4e8c7c6fe5f4a15bde02",
            ),
            (
                "two levels of parents",
                pattern(MAX_LINKS * CHUNK_SIZE + 5),
                "1220f04f7524f6a15407b7b88d500111de106b2bcd996b1b5ff03f1b1057d0125581",
            ),
        ];
        for (case, data, expected) in cases {
            assert_eq!(hex::encode(cid_v0_multihash(&data)), expected, "{case}");
        }
    }
}
