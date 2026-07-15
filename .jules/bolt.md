## 2024-05-24 – [Perft Leaf Node Move Counting Optimization]
**Learning:** `perftWhite` and `perftBlack` functions in `Chess.Core.Rules.Class` were evaluating `length (generateMoves game)` for leaf nodes at `depth == 1`. In Standard chess variant, `generateMoves` constructs the full list of moves before computing its length, causing an $O(N)$ allocation of list nodes and boxed moves.
**Action:** Introduced a `countMoves` method to the `ChessVariant` typeclass to bypass generating the full list where possible. Implemented `countMoves` for `Standard` variant to directly return the number of legal moves using `countLegalGenMovesSafe` (or `countLegalGenMoves` when in check), bypassing list allocation entirely for depth 1 leaf node counting.
**Impact:** Minor allocation reduction. On `bench-core` KiwiPete Depth 4: NPS increased slightly.

## 2024-07-15 - [Transposition Table Probe Fast Path]
**Learning:** `probeTT` returning `Maybe (Move, Int, Depth, TTFlag)` in `src/Chess/Engine/TT.hs` incurs significant overhead due to boxing the tuple and `Maybe` constructor, which increases allocations and GC pressure in hot paths like alpha-beta and quiescence search.
**Action:** Implemented `probeTTFast` that returns an unboxed tuple `(Word64, Word64)` containing raw TT key and data. Unpacking is deferred and performed explicitly at the call site only on a cache hit. This eliminates the `Maybe` and multi-element tuple allocations.
