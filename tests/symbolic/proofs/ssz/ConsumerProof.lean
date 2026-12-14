import SszExport
import FeProofs.Lib.Ssz

namespace SszConsumer

open Ethereum Ethereum.EVM Fe Fe.EVM

/-- The instantiated std function in the consumer has the library theorem's implementation. -/
theorem importedChunk (x : UInt256) :
    Corpus.Lib.u64_chunk x = FeProofs.Lib.u64_chunk x := rfl

/-- On every Fe `u64` input the receive arm returns its little-endian SSZ chunk
    and preserves the world. -/
theorem amountChunk (I : ExecutionEnv) (w : World) (x : UInt256) (hx : x.toNat < 2 ^ 64) :
    (Corpus.consumer_0.recv_AmountChunk x).exec I w =
      some (.ok (uInt256OfByteArray (FeProofs.Lib.u64Chunk x.toNat), w)) := by
  simp only [Corpus.consumer_0.recv_AmountChunk, importedChunk]
  exact FeProofs.Lib.u64Chunk_exec I w x hx

#print axioms amountChunk

end SszConsumer
