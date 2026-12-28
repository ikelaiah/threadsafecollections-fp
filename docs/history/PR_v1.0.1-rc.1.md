# v1.0.1-rc.1 change summary

[PR #24](https://github.com/ikelaiah/threadsafecollections-fp/pull/24)
adds opt-in adaptive locking for eligible dictionaries. Lookups and
existing-key updates can run on separate stripes under contention.
Snapshots, resizing and explicit lock tokens preserve whole-map exclusion.

Tests cover concurrent growth, snapshots, nested tokens and reentrant
callbacks. Linux and Windows CI exercise both modes.
See the [candidate notes](RELEASE-NOTES-v1.0.1-rc.1.md) for build instructions.
