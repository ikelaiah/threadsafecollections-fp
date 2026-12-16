# v1.0.0-rc.1 change summary

The candidate exercises the existing library from the perspective of a
developer installing it for the first time or rebuilding an application.
There are no changes to the collection implementations.

| Review area | Evidence |
|---|---|
| Source compatibility | [Upgrade runner](../../tools/check_upgrade.py) reads the client from the v0.9.0 tag and builds it in empty directories. |
| Legacy hashing | [Migration example](../../tests/UpgradeHash.lpr) checks the result for three known bytes. |
| Concurrency | [Stress runner](../../tools/run_stress.py) checks exit status, test counts, seeds and HeapTrc output for each process. |
| Packaging | [Upgrade guide](../start/upgrading.md) explains separate unit output directories and rollback. |
| Documentation | [Publisher tests](../../tools/test_build_all_docs.py) verify the candidate preview keeps the stable landing page. |

See the [release notes](RELEASE-NOTES-v1.0.0-rc.1.md) for the gate review.
