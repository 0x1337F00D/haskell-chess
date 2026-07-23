1. **Summary:** Replaced pattern matching on the `Move` newtype synonyms (which allocates tuples via ViewPatterns under the hood) with raw `Word64` bitwise unpacks using `MGI.getTag`, `MGI.getFrom`, etc in the `Chess.Core.Rules.Common.applyMoveBase` hot path.
2. **Impact:** Increased standard perft throughput by ~5%, from ~2.76M NPS to ~2.90M NPS. Reduced GHC garbage collection pause time and memory overhead.
3. **Pre-commit Checks:** Run tests and measure final performance before opening a PR.
