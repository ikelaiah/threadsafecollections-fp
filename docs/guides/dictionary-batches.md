# Dictionary key batches

Two workers need jobs from a shared dictionary. Ana requests jobs 1 and
2. Ben requests 2 and 3. If each removes one job at a time, Ana might get
job 1 and then lose job 2 to Ben. Returning job 1 safely would require a
second decision if another worker had already inserted a replacement.

With `TryRemoveBatch`, exactly one request succeeds when all three jobs
are present and no other worker changes the dictionary. If Ana wins, Ben
gets an empty result and job 3 stays available. If Ben wins, job 1 stays
available. The lock gives no priority guarantee.

## Choose the operation

Use either concrete dictionary. Import `ThreadSafeCollections.Interfaces`
for the result type and `ThreadSafeCollections.Dictionary` for the class.

| Call | Missing key | Repeated or equivalent key | Success |
|---|---|---|---|
| `TryGetValues(Keys, Values)` | False | Read it again | True with one value per input position |
| `TryRemoveBatch(Keys, Values)` | False | False | True with all requested entries removed and values in request order |
| `RemoveRange(Keys)` | Skip it | Count each entry once | Number of entries actually removed |

Both Boolean calls replace `Values` with an empty array on false and leave
the dictionary unchanged. Empty input succeeds with an empty result.
`RemoveRange([])` returns zero. Equivalence follows the dictionary's key
policy. For example, with matching case-insensitive hash and equality
functions, a claim for `['Build','build']` fails even when the dictionary
contains many other jobs.

A read gives a consistent view during the call. It reserves nothing.
If a worker needs the jobs, check the result of the claim itself. For one
key, use `TryGetValue` or `TryRemove`. To read every value without specifying
keys, use `GetValues`. To take any fixed number of distinct items from a
set, see [atomic batch consumption](atomic-batches.md).

## Try it

Build [ClaimKeys.pas](../../examples/documentation/ClaimKeys.pas) from
the repository root on Linux.

```sh
mkdir -p build-temp/keys
fpc -B -Cr -Co -Fusrc -FUbuild-temp/keys -FEbuild-temp/keys examples/documentation/ClaimKeys.pas
./build-temp/keys/ClaimKeys
```

The example uses a striped dictionary, integer keys and
`Values: specialize TValueArray<string>`. Its first claim asks for a
missing job. All three jobs remain available for the next operation.

```text
preview: test compile test
still available: 3
claimed: compile test
cleaned up: 1
```

## Why one call can be faster

In v1.8.0 a caller could hold a `Lock` token, look up each job and then
remove each job. Every public operation still entered and left a lock.
The removal pass hashed the same keys again. The caller also needed a
duplicate check that agreed with the dictionary's equality function.

Follow a successful claim for keys 1 and 2 in the
[implementation](../../src/ThreadSafeCollections.Dictionary.pas).

1. **Lock the dictionary.** A nonempty request takes the original table
   lock, all adaptive slots or every stripe in the same order as `Lock`.
   A claim larger than the current count fails immediately under the locks.
2. **Find both entries.** Hash each requested key once. Store a pointer
   to its entry in request order. For a claim, a temporary table records
   the entries already selected. Equal keys lead to the same entry, so
   the duplicate check compares pointers. Unequal keys can share a hash.
   In that case the check probes subsequent slots.
3. **Copy both values.** Only after validation does the method allocate
   the result and copy into it using Pascal assignments. If copying job 2
   raises an exception, job 1 still belongs to the dictionary.
4. **Detach the selected entries.** Use the saved hash and entry identity
   to find the link to each entry again. Suppose job 1 points to job 2 in
   a bucket chain. Removing job 1 recycles its storage, so the old link
   through job 1 is no longer usable. Finding the link again keeps removal
   safe without another user hash or equality call.
5. **Release the locks and publish the result.** The caller can even reuse
   a dynamic array as input and output when the types match. Other threads
   must leave the caller's arrays alone during the call.

A read omits duplicate tracking and removal. Cleanup uses a simpler loop
that removes each matching key as it goes. This matters when callbacks
raise exceptions.

## Failure and ownership rules

- A hash, comparison, allocation or copy exception during preparation
  propagates. The two Boolean calls leave the dictionary and the caller's
  previous result unchanged in this case. A normal false return clears the
  result. Claim duplicate tracking uses the [capacity helper](capacity.md)
  with its limit of 805,306,368 entries.
- Cleanup retains earlier removals if a later callback raises. It produces
  no count on exception. Use an exact claim if partial removal is unsafe.
- Keep hash and equality consistent and stable. Callbacks and managed
  record hooks must avoid re-entering the dictionary. Finalization and
  reference release must never raise. Striped callbacks must be thread-safe.
- Copies follow normal Pascal ownership rules. Taking a value that holds
  an object reference does not clone or free the object. Mutating a
  shared object after the call needs its own synchronization.

## Pick a batch size

Each call holds all stripes, even when the keys route to one partition.
A worker updating an unrelated key may wait for the entire copy. For
*m* requests, expect O(m) work with well-distributed hashes, plus locking
and value costs. The ordered calls need O(m) temporary space. Cleanup
uses constant additional storage. With long collision chains, a request
can scan much of the dictionary and the duplicate check can take
quadratic time across the batch.

In the [Linux study](../../benchmarks/dictionary-batches/README.md), four
workers claiming groups of 32 integer keys from the striped dictionary
finished 32,768 keys in 3.04 ms versus 6.07 ms with the v1.8.0 loop.
Small string cleanups sometimes broke even. Start with the smallest group
that must succeed together. For independent work, measure both throughput
and how long an unrelated reader waits before increasing the group size.
Splitting one claim into several calls changes the atomicity guarantee.
