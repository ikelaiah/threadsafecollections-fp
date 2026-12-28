# v1.1.0 change summary

The [new concrete methods](../guides/thread-safety-and-iteration.md#atomic-workflows)
cover common check-then-act races. Existing interfaces keep their method
order and identifiers. Compare the [original](../../tests/api-v0.9.0.txt)
and [updated](../../tests/api-v1.1.0.txt) declarations.

The [workflow tests](../../tests/AtomicWorkflowTests.pas) cover managed
values, conflict retries, reentry, exceptions, snapshot lifetime, contested
claims and increments. A seeded model checks 5,000 operations. Short
concurrent histories check return values and final state against legal
serial orders. These checks run under both dictionary configurations.

See the [release notes](RELEASE-NOTES-v1.1.0.md) and
[upgrade checks](../start/upgrading.md).
