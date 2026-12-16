# ThreadSafeCollections-FP v0.8.11

16 December 2026 · [Change summary](PR_v0.8.11.md) · [Changelog](../../CHANGELOG.md)

## What changes for your code

- **Dictionary lookups.** The default hash for keys such as `Int64` and
  `UnicodeString` now comes from the RTL equality comparer. Keys that
  differ only in their high bits can reach different buckets.
- **Real numbers.** Real sets and floating-point dictionary keys accept
  `1.0e20` and both infinities without converting them to integers. Signed zeros compare
  equal. All NaNs belong to one entry, so you can find and remove a NaN.
- **Set equality.** Both comparers must agree on each match. A set that
  ignores case and contains `a` and `b` now compares unequal in either
  direction to a case-sensitive set containing `a` and `A`.

## Upgrading from v0.8.10

Rebuild the units or the Lazarus package. Existing collection constructors
and calls to `SetEquals` keep their signatures.

If you call `DefaultHash` directly, check the key type. The one-argument
overloads accept `Int64`, `QWord` and `Real`. For fixed byte arrays use
`DefaultHash(Key, SizeOf(Key))`. For keys with padding or managed fields,
[hash the logical contents](../guides/hashing.md#choosing-a-hash-for-a-custom-key).
Recompute any cached hashes from the original keys. Iteration order may change.

## Verification

Eleven new tests bring the suite to 193. They cover hash distribution, byte
ranges, separately allocated Unicode strings, floating-point edge cases,
mixed comparers and concurrent comparisons in opposite directions.
