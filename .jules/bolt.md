## 2024-05-24 – [Perft Leaf Node Move Counting Optimization]
**Learning:** `perftWhite` and `perftBlack` functions in `Chess.Core.Rules.Class` were evaluating `length (generateMoves game)` for leaf nodes at `depth == 1`. In Standard chess variant, `generateMoves` constructs the full list of moves before computing its length, causing an $O(N)$ allocation of list nodes and boxed moves.
**Action:** Introduced a `countMoves` method to the `ChessVariant` typeclass to bypass generating the full list where possible. Implemented `countMoves` for `Standard` variant to directly return the number of legal moves using `countLegalGenMovesSafe` (or `countLegalGenMoves` when in check), bypassing list allocation entirely for depth 1 leaf node counting.
**Impact:** Minor allocation reduction. On `bench-core` KiwiPete Depth 4: NPS increased slightly.

## 2024-06-05 – [Avoid TT Lookup Maybe allocations]
**Learning:** Returning `Maybe (Move, Int, Depth, TTFlag)` from `probeTT` forces heap allocation in search hot paths like `alphaBetaRoot` and `alphaBetaBody`, increasing garbage collection pressure.
**Action:** Add a `probeTTFast` function that returns `(Word64, Word64)` directly (avoiding type classes where possible), unpacking only upon hit. Change the return type on cache misses from `(0, 0)` to `(complement key, 0)` to guarantee mismatch.
**Impact:** Allocations reduced from ~12.67GB to ~12.43GB in `bench-search` at depth 6. GC pauses slightly shorter.
