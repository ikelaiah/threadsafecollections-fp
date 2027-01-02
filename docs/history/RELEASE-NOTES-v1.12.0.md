# ThreadSafeCollections-FP v1.12.0

Integer Deque batches now use at most two contiguous copies for
`PushRangeBack`, `TryPeekFrontBatch`, `TryPopFrontBatch` and
`PopFrontUpTo`. Rebuild from clean units to pick up the change.
All public signatures and locking defaults stay the same.

In two Linux runs, two producers and two consumers moving 262,144
integers in batches of 64 took 65–66% less elapsed time than v1.11.0.
The [concurrency study](../../benchmarks/concurrency/README.md)
includes raw results, string controls and a comparison of default,
adaptive and striped dictionaries under skewed access.

[Download the interactive dashboard](https://github.com/ikelaiah/threadsafecollections-fp/releases/download/v1.12.0/v1.12.0-results.html)
and open the HTML file offline to compare throughput and latency by
worker count, batch size and key distribution.

Retired integer slots may keep their bytes until overwritten.
Managed elements still use typed copies and cleanup.

[Upgrade guide](../start/upgrading.md) · [Change summary](PR_v1.12.0.md)
