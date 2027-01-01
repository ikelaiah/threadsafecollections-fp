# ThreadSafeCollections.Dictionary Documentation

See [atomic workflows](thread-safety-and-iteration.md#atomic-workflows) for the v1.1.0 concrete methods.

[Documentation home](../index.md) · [Project README](../../README.md) ·
[API cheat sheet](../start/cheat-sheet.md)

**Audience:** application developers and contributors who need the dictionary
API, behavior, complexity notes, hashing rules, and implementation boundaries.

`TThreadSafeDictionary<TKey, TValue>` is a generic hash table. By default
each instance uses one `TRecursiveCriticalSection`. Source builds can opt
into [adaptive locking](#adaptive-locking).

The current implementation lives in `src/ThreadSafeCollections.Dictionary.pas`.

## Start with a working example

Build [all examples](../project/building.md#building-all-examples), then run
`DictionaryIterator` from `example-bin/`. Its
[source](../../examples/DictionaryIterator/DictionaryIterator.lpr) shows basic
insertion and snapshot iteration. Continue with
[DictionaryWithCustomType](../../examples/DictionaryWithCustomType/DictionaryWithCustomType.lpr)
when you need custom hash and equality functions.

## Read or claim several keys

Both concrete dictionaries accept an open array of keys. Use
`TryGetValues` to read them together, `TryRemoveBatch` to claim them all
or `RemoveRange` to discard the ones still present. The first two return
values in request order. See [dictionary key batches](dictionary-batches.md)
for an example and the rules for duplicates and exceptions.

## Striped Dictionary

Starting in v1.4.0, use `TStripedDictionary<TKey, TValue>` when several
workers frequently access unrelated keys. This class lives in the same
unit and implements the existing `IThreadSafeDictionary<TKey, TValue>`.
The original class remains the default in existing programs. No compiler
flag is needed. See [StripedCounts.pas](../../examples/documentation/StripedCounts.pas)
and the [measurements](../../benchmarks/striped-dictionary/README.md).

```pascal
type
  TCounters = specialize TStripedDictionary<string, Integer>;
var
  Counters: TCounters;
  Shared: specialize IThreadSafeDictionary<string, Integer>;
begin
  Counters := TCounters.Create(256, 16);
  Shared := Counters;
  Shared['build'] := 1;
  Counters.TryUpdate('build', 2, 1);
end;
```

The interface owns the reference above. Keep it alive while using the
concrete pointer and never call Free on an interface-owned object.
Stop workers and release tokens before dropping the final reference.

### Configuration and routing

`Create` defaults to a total bucket hint of 256 and 16 stripes.
`Create(InitialCapacity, AStripeCount)` accepts 4, 8, 16, 32 or 64 stripes.
Other stripe counts raise `EArgumentOutOfRangeException`. The read-only
`StripeCount` is fixed for the instance. The capacity hint rounds up to
a power of two and is split among tables with at least four buckets each.
For custom keys use `Create(HashFunc, EqualityComparer, InitialCapacity, AStripeCount)`.
Both numeric arguments are optional for this overload.

```text
 Key --> Dictionary hash AND $7FFFFFFF
          |
          +-- high bits of 31-bit result --> stripe and recursive lock
          +-- low bits AND bucket mask ----> chain in that table

 Count or snapshot --> lock 0 --> lock 1 --> ... --> last lock
                       release in reverse after reading all tables
```

With 16 stripes, hash bits 30 through 27 select the table. The
[striped HashSet](lock-striping.md) uses a different 32-bit routing rule.
A custom hash returning only small integers can send every key to stripe
zero. Equal keys must hash identically. Keep key state stable. Hash and
equality callbacks must be deterministic, thread-safe and non-reentrant.
Hashing can run before locking. Equality, value comparison and managed
value finalization can run under a stripe lock. Avoid acquiring other
collection locks or reentering the map from those callbacks.

Each stripe has separate buckets, allocator, count and growth.
The adaptive build flag affects the original Dictionary. The striped
class keeps one lock per partition in both builds.

### Atomicity and costs

| Calls | Synchronization |
|---|---|
| Indexed access, Add, TryAdd, Remove, TryRemove, ContainsKey, TryGetValue, AddOrSetValue, GetOrAdd, TryUpdate | One stripe. Expected O(1) plus hash and comparison costs. Growth can visit every entry in that stripe. |
| AddOrUpdate | Reads and commits in separate attempts. The updater runs outside internal locks and can run multiple times. |
| `IsEmpty`, `HasAtLeast(N)` | [Exact threshold checks](lock-striping.md#exact-threshold-checks) stop once the locked stripes contain enough entries. |
| Count, Lock | All stripes in increasing order. Count is exact at one instant. The token owner may nest calls. |
| TryGetValues, TryRemoveBatch, RemoveRange | All stripes for a nonempty request. Other workers wait even on unrelated keys. |
| AddRange, Clear, EnsureCapacity, TrimExcess, Compact, ContainsValue | All stripes. Each partition trims independently. |
| ToArray, GetKeys, GetValues, enumeration | Copy a consistent shallow snapshot under all locks. The loop releases its internal locks before visiting the copy. |

The [atomic method contracts](thread-safety-and-iteration.md#atomic-workflows)
apply to both classes. Keep the concrete reference for these methods.
An updater must tolerate retries. It may reenter the map, but an outer
manual token remains held. Avoid holding a token while locking another
collection. There is no guarantee of FIFO order, bounded retries or
starvation freedom. Exact counts cost more as stripe count increases.

AddRange snapshots a source dictionary before locking the destination.
The striped array loop reuses the destination locks and hashes each
input once. Later duplicate keys overwrite earlier values. Exceptions can leave a
prefix applied. Separate snapshots of keys and values may reflect
different instants. Use ToArray for corresponding pairs. Shallow copies
do not keep raw objects alive. Whole-map scans can visit all buckets and
entries. Bucket diagnostics and First/Last belong to the original class.

## Dependencies

- Free Pascal 3.2.2 is verified; newer compatible releases are expected but are
  not tested by this repository
- `Generics.Collections` for `TPair`
- `SyncObjs`
- `HashFunctions`
- `ThreadSafeCollections.Interfaces`
- `ThreadSafeCollections.ErrorMessages`

## Storage Model

The dictionary uses separate chaining:

```pascal
FBuckets: array of PEntry;

TEntry = record
  Key: TKey;
  Value: TValue;
  Hash: Cardinal;
  Next: PEntry;
end;
```

Entries are allocated by a slab allocator:

```pascal
ENTRY_BLOCK_SIZE = 256;
```

Freed entries are recycled through a freelist. The allocator has no lock of its own; callers must hold the dictionary lock.

## Construction

```pascal
constructor Create;
constructor Create(InitialCapacity: integer);
constructor Create(
  const AHashFunc: specialize THashFunction<TKey>;
  const AEqualityComparer: specialize TEqualityComparison<TKey>);
constructor Create(
  InitialCapacity: integer;
  const AHashFunc: specialize THashFunction<TKey>;
  const AEqualityComparer: specialize TEqualityComparison<TKey>);
```

Use [`EnsureCapacity`](capacity.md) to reserve for a total number of
entries after construction. On a striped Dictionary this hint is shared
evenly. Capacity arguments to constructors still refer to buckets.

Default bucket count is 16. Capacity is rounded to a power of two and is at least 4.

For `string` and `integer` keys, the default constructor selects a built-in hash path. Most keys use `Generics.Defaults.TEqualityComparer<TKey>.Default` for equality. Floating-point keys follow the [numeric rules below](#hashing). For custom key types, provide both a hash function and an equality comparer when the RTL default is not the desired contract.

```pascal
type
  TPersonKey = record
    FirstName: string;
    LastName: string;
  end;

function HashPerson(const Key: TPersonKey): Cardinal;
begin
  Result := XXHash32(Key.FirstName + '|' + Key.LastName);
end;

function ComparePerson(const Left, Right: TPersonKey): Boolean;
begin
  Result := (Left.FirstName = Right.FirstName) and
            (Left.LastName = Right.LastName);
end;

var
  Dict: specialize TThreadSafeDictionary<TPersonKey, Integer>;
begin
  Dict := specialize TThreadSafeDictionary<TPersonKey, Integer>.Create(@HashPerson, @ComparePerson);
  try
    // Use dictionary.
  finally
    Dict.Free;
  end;
end;
```

## Public API

Core operations:

```pascal
procedure Add(const Key: TKey; const Value: TValue);
function Remove(const Key: TKey): Boolean;
function TryGetValue(const Key: TKey; out Value: TValue): Boolean;
procedure AddOrSetValue(const Key: TKey; const Value: TValue);
function ContainsKey(const Key: TKey): Boolean;
function GetItem(const Key: TKey): TValue;
procedure SetItem(const Key: TKey; const Value: TValue);
procedure Clear;
property Count: Integer read GetCount;   // property on concrete and interface
property Items[const Key: TKey]: TValue read GetItem write AddOrSetValue; default;
```

Navigation and maintenance:

```pascal
function First(out Key: TKey; out Value: TValue): Boolean;
function Last(out Key: TKey; out Value: TValue): Boolean;
function GetBucketCount: integer;
procedure ResizeBuckets(NewSize: integer);
property BucketCount: integer read GetBucketCount;
procedure TrimExcess;
procedure Compact;  // concrete classes
procedure EnsureCapacity(Minimum: Integer);  // concrete classes
```

Bulk and query operations:

```pascal
// Concrete dictionaries only
function TryGetValues(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
function TryRemoveBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;
function RemoveRange(const Keys: array of TKey): Integer;

// Other bulk and query operations
function GetKeys: specialize TKeyArray<TKey>;
function GetValues: specialize TValueArray<TValue>;
function TryAdd(const Key: TKey; const Value: TValue): Boolean;
procedure AddRange(const ADictionary: specialize IThreadSafeDictionary<TKey, TValue>);
procedure AddRange(const AArray: specialize TPairArray<TKey, TValue>);
function ToArray: specialize TPairArray<TKey, TValue>;
function ContainsValue(const Value: TValue): Boolean;
function GetEnumerator: TEnumerator;
function Lock: ILockToken;
```

## Hashing

A custom hash callback takes precedence for every key type. Otherwise the
dictionary uses `XXHash32` for `string`, `MultiplicativeHash` for `Integer`,
a numeric hash for floating-point keys and the RTL default equality
comparer’s `GetHashCode` for other keys.

For `Single`, `Double` (including `Real`) and `Extended`, the default
callbacks treat positive and negative zero as one key and all NaNs as
one key. Positive and negative infinity are distinct. Other values keep
their original precision. Updating `-0.0` therefore changes the value you
read back at `0.0`.

For example, `Int64` keys that differ only in their high 32 bits can now
spread across buckets. Two separately allocated `UnicodeString` values
with the same text still find the same entry.

**Equal keys must hash alike.** If you compare names case-insensitively,
apply the same case folding before hashing. For records with padding,
managed fields or fields you ignore during comparison, supply callbacks
that use the same logical fields. See the [record example](#construction).

## Thread Safety

Each operation synchronizes access to the dictionary. Use a token when a sequence of calls must be atomic.

`Lock()` returns an `ILockToken`. Since v0.8.9 the lock is re-entrant for the
owning thread, so holding a token and calling public methods on the same
dictionary is safe and makes that sequence atomic with respect to other
threads. See [Lock Tokens (RAII)](lock-tokens.md).

`AddRange(ADictionary)` calls `ADictionary.ToArray` to create a source
snapshot, releases the source lock, and then applies that snapshot to the
destination. Holding an outer token while copying between collections
can defeat that lock ordering.

## Adaptive locking

Define `TSC_ADAPTIVE_DICTIONARY` when compiling from source to try this
experimental mode. Rebuild all dependent units with the same define. Use a
separate unit directory to keep the two builds apart. From the repository root
on Linux, compile and run an example with the following commands.

```bash
mkdir -p build-temp/adaptive/units build-temp/adaptive/bin
fpc -B -dTSC_ADAPTIVE_DICTIONARY -Fusrc -FUbuild-temp/adaptive/units -FEbuild-temp/adaptive/bin examples/DictionaryIterator/DictionaryIterator.lpr
./build-temp/adaptive/bin/DictionaryIterator
```

To return to the default, omit the define and rebuild with `-B`. The shipped
Lazarus package uses the default. See [testing both modes](../project/building.md#running-the-tests).

The adaptive build allocates four recursive critical sections for dictionaries
with `Integer` or `AnsiString` keys, `Integer` values and no custom hash or
equality callbacks. All other dictionaries use one exclusive critical section.
The list, deque and hash set are unaffected.

- The dictionary starts with one active lock. Under contention, the low two
  hash bits select a group of buckets. `TryGetValue` and `AddOrSetValue` on an
  existing key can run alongside operations on other groups.
- `Add` and `TryAdd` serialize allocation. A run of 32 insertion attempts
  without an intervening lookup or update on the primary group switches
  back to a single active lock. This threshold is an implementation detail.
- Resizing, snapshots, removal and manual lock tokens retain exclusive access
  to the whole dictionary. All locks are taken in a fixed order. Reentrant
  calls by the token owner remain supported.

Measure your own key distribution and mix of operations before enabling this
mode. Keys concentrated in one group still contend, and operations requiring
all four locks can cost more. Neither build guarantees fairness.

## Iteration

The enumerator takes one snapshot through the same `ToArray` method
available to callers. It releases the dictionary lock before the loop body.

```pascal
constructor TThreadSafeDictionary.TEnumerator.Create(ADictionary: TThreadSafeDictionary);
begin
  inherited Create;
  FSnapshotIndex := -1;
  FSnapshot := ADictionary.ToArray;
end;
```

Consequences:

- Other threads may modify the dictionary during iteration.
- The iterator does not see changes made after the snapshot.
- The iterator is safe if the dictionary resizes or clears after the snapshot.
- Multiple dictionary iterators can proceed independently after their snapshots are built.

## Load Factor and Resizing

Constants:

```pascal
INITIAL_BUCKET_COUNT = 16;
LOAD_FACTOR = 0.75;
ENTRY_BLOCK_SIZE = 256;
```

`CheckLoadFactor` doubles the bucket array when `FCount / Length(FBuckets)` exceeds `LOAD_FACTOR`.

`ResizeBuckets(NewSize)` is public. It validates that the requested size can hold the current count at the configured load factor, rounds to the next power of two, then resizes.

`ResizeBuckets`, `BucketCount`, `First`, and `Last` are **concrete-only** API
(not part of `IThreadSafeDictionary`). They are intentional diagnostics and
advanced tuning members; `First`/`Last` return an implementation-dependent
pair. Treat them as extras for inspection/performance work, not as v1.0
interface promises.

`Compact` also packs surviving entries into fewer allocation blocks on both
concrete dictionaries. Use it after a sustained drop in size. See
[reclaiming memory](memory.md) for lock scope and temporary storage.

`TrimExcess` resizes down to a power-of-two bucket count based on the current item count and load factor, but never below the minimum.

## ContainsValue

`ContainsValue` scans every entry and delegates to `FindValue`. Values are compared with `Generics.Defaults.TEqualityComparer<TValue>.Default`, which provides type-aware equality for managed values such as strings as well as scalar values.

## Complexity

| Operation | Complexity |
|---|---|
| `Add`, `TryAdd`, `TryGetValue`, `ContainsKey`, `Remove`, `GetItem`, `SetItem` | O(1) average, O(n) worst under collisions |
| `First`, `Last` | O(bucket count) worst case |
| `Clear` | O(n) |
| `Resize`, `ResizeBuckets`, `TrimExcess`, `EnsureCapacity` | O(old buckets + new buckets + entries) on resize |
| `GetKeys`, `GetValues`, `ToArray`, snapshot enumerator construction | O(n) |
| `ContainsValue` | O(n) |
| `TryGetValues`, `TryRemoveBatch`, `RemoveRange` | O(m) average for m requested keys, plus lock acquisition and value handling |
| `AddRange(AArray)` | O(m) average, plus resize costs |
| `AddRange(ADictionary)` | O(m) average after taking a source snapshot |

## Usage Examples

Basic usage:

```pascal
var
  Dict: specialize TThreadSafeDictionary<string, Integer>;
  Value: Integer;
begin
  Dict := specialize TThreadSafeDictionary<string, Integer>.Create;
  try
    Dict.Add('one', 1);
    Dict.AddOrSetValue('two', 2);

    if Dict.TryGetValue('one', Value) then
      WriteLn(Value);

    if Dict.ContainsKey('two') then
      Dict.Remove('two');
  finally
    Dict.Free;
  end;
end;
```

For a bulk import, each worker can build its own array and submit it with
`AddRange`. In the [Linux insertion comparison](../../benchmarks/contention/README.md),
batches of 256 were fastest among the four sizes tested with four writers.
The destination stays locked for each batch. With concurrent readers, the
[reader latency experiment](../../benchmarks/reader-latency/README.md)
suggests starting with two entries under default locking or individual adds
under adaptive locking when low reader latency is important. Keep `Add` or `TryAdd` if duplicate keys must
be rejected. The array overload of `AddRange` replaces existing values.

```pascal
var
  Dict: specialize TThreadSafeDictionary<string, Integer>;
  Pairs: array[0..1] of specialize TPair<string, Integer>;
begin
  Dict := specialize TThreadSafeDictionary<string, Integer>.Create;
  try
    Pairs[0].Key := 'one';
    Pairs[0].Value := 1;
    Pairs[1].Key := 'two';
    Pairs[1].Value := 2;

    Dict.AddRange(Pairs);
  finally
    Dict.Free;
  end;
end;
```

Snapshot iteration:

```pascal
var
  Pair: specialize TPair<string, Integer>;
begin
  for Pair in Dict do
    WriteLn(Pair.Key, ': ', Pair.Value);
end;
```

## Notes and Limitations

- Both modes use recursive exclusive locks. Neither uses a reader/writer lock.
- Iteration is snapshot-based, not live.
- Entry order is implementation-dependent and follows bucket/chaining layout.
- `First` and `Last` are not insertion-order operations.
- `ContainsValue` is a full scan using the RTL's type-aware default equality comparer.
- The dictionary does not own or automatically free class instances stored in
  keys or values.
- There is no `DEBUG_LOGGING` constant or runtime debug logging switch in this unit.
