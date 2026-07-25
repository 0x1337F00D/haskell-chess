## 2024-05-24 – [Perft Leaf Node Move Counting Optimization]
**Learning:** `perftWhite` and `perftBlack` functions in `Chess.Core.Rules.Class` were evaluating `length (generateMoves game)` for leaf nodes at `depth == 1`. In Standard chess variant, `generateMoves` constructs the full list of moves before computing its length, causing an $O(N)$ allocation of list nodes and boxed moves.
**Action:** Introduced a `countMoves` method to the `ChessVariant` typeclass to bypass generating the full list where possible. Implemented `countMoves` for `Standard` variant to directly return the number of legal moves using `countLegalGenMovesSafe` (or `countLegalGenMoves` when in check), bypassing list allocation entirely for depth 1 leaf node counting.
**Impact:** Minor allocation reduction. On `bench-core` KiwiPete Depth 4: NPS increased slightly.

## 2024-06-25 - [Search TT Probe Optimization]
**Learning:** In the Transposition Table (`src/Chess/Engine/TT.hs`), `probeTT` was returning `Maybe (Move, Int, Depth, TTFlag)`. This forced heap allocation (boxing) for the `Maybe` constructor and the tuple in extremely hot search paths (`AlphaBeta` and `Quiescence`). GHC could not unbox this across module boundaries.
**Action:** Introduced `probeTTFast :: TT -> Word64 -> IO (Word64, Word64)` which returns just the raw keys and data as standard Word64s. Checked for a cache hit via `key == hash` and unpacked the data explicitly with `unpackData` only when necessary at the call site.
**Impact:** Search allocations reduced by ~1.3% (from 12.56GB to 12.39GB in KiwiPete Depth 6) and execution time decreased by ~2.5% (4.20s to 4.10s).
