## 2024-05-24 – [Perft Leaf Node Move Counting Optimization]
**Learning:** `perftWhite` and `perftBlack` functions in `Chess.Core.Rules.Class` were evaluating `length (generateMoves game)` for leaf nodes at `depth == 1`. In Standard chess variant, `generateMoves` constructs the full list of moves before computing its length, causing an $O(N)$ allocation of list nodes and boxed moves.
**Action:** Introduced a `countMoves` method to the `ChessVariant` typeclass to bypass generating the full list where possible. Implemented `countMoves` for `Standard` variant to directly return the number of legal moves using `countLegalGenMovesSafe` (or `countLegalGenMoves` when in check), bypassing list allocation entirely for depth 1 leaf node counting.
**Impact:** Minor allocation reduction. On `bench-core` KiwiPete Depth 4: NPS increased slightly.
## 2024-05-24 - [Unboxed TT Probing in Search]
**Learning:** `probeTT` was returning a `Maybe (Move, Int, Depth, TTFlag)`. This causes tuple and Maybe allocations during hot search paths.
**Action:** Implemented `probeTTFast` returning an unboxed/inlined tuple `(Word64, Word64)` of the TT entry's key and data. On cache miss, we return `(complement key, 0)` so it's guaranteed to not match. The caller manually unboxes and unpacks this fast tuple, removing the `Maybe` heap allocation.
