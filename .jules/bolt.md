## 2024-05-24 – [Perft Leaf Node Move Counting Optimization]
**Learning:** `perftWhite` and `perftBlack` functions in `Chess.Core.Rules.Class` were evaluating `length (generateMoves game)` for leaf nodes at `depth == 1`. In Standard chess variant, `generateMoves` constructs the full list of moves before computing its length, causing an $O(N)$ allocation of list nodes and boxed moves.
**Action:** Introduced a `countMoves` method to the `ChessVariant` typeclass to bypass generating the full list where possible. Implemented `countMoves` for `Standard` variant to directly return the number of legal moves using `countLegalGenMovesSafe` (or `countLegalGenMoves` when in check), bypassing list allocation entirely for depth 1 leaf node counting.
**Impact:** Minor allocation reduction. On `bench-core` KiwiPete Depth 4: NPS increased slightly.

## 2024-07-12 - Eliminate Maybe Allocation in TT Probing
**Learning:** `probeTT` returning a `Maybe (Move, Int, Depth, TTFlag)` forces a heap allocation for the `Just` constructor and the tuple on every TT probe, which happens millions of times during search. Returning a standard tuple `(Word64, Word64)` of the raw entry key and data, and only unpacking it on a hit, significantly reduces allocations and GC pressure.
**Action:** Use standard tuples (which compile to unboxed returns with `{-# INLINE #-}`) for hot path lookups rather than `Maybe` to avoid boxing overhead.
