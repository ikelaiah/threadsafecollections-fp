# v0.8.11 change summary

[Release notes](RELEASE-NOTES-v0.8.11.md) · [Changelog](../../CHANGELOG.md)

## Why distinct keys collided

Free Pascal 3.2.2 reported zero bytes for the old untyped parameter.
The FNV-1a loop never ran, so every call returned its initial value.
The typed overloads now pass a known size. The dictionary uses the RTL
comparer for fallback keys such as `Int64` and `UnicodeString`.

Floating-point keys take a separate path. Free Pascal 3.2.2 uses `Frexp`
to normalize numbers in its default hash. Repeatedly halving infinity
never brings it below one. The dictionary groups signed zeros and NaNs
before hashing all other values at their original precision.

The [dictionary tests](../../tests/ThreadSafeDictionaryTests.pas) vary each
byte of an `Int64` and count equality calls while inserting and reading
1,000 keys. This detects a single collision chain without timing the machine.

## Why set equality needs both comparers

A membership check can match two different values to the same entry.
`SetEquals` now snapshots the receiver and uses `TryGetValue` under the
other set’s lock to retrieve each stored representative. It releases
that lock before checking each pair with the receiver’s comparer. Two
distinct members cannot share a match if both comparers agree.

The [hash-set tests](../../tests/ThreadSafeHashSetTests.pas) exercise both
directions and check real values from signed zero to infinity. The
[deadlock suite](../../tests/ThreadSafeCollections.DeadlockTests.pas) runs
opposite comparisons while both sets change.
