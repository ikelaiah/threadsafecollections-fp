# v1.0.0 change summary

The release promotes the native source contract reviewed in v0.9.0.
The library sources, public declaration snapshot and compatibility client
are unchanged from the candidate.

- [Package verification](../../tools/check_upgrade.py) now includes the
  candidate tag alongside v0.9.0 and the new checkout.
- [Release metadata checks](../../tools/check-release-metadata.ps1)
  reject a leftover candidate suffix in stable labels.
- [Manual validation](../../tools/check_built_docs.py) checks each manual's
  source reference against the catalogue. The landing page and offline ZIP
  open v1.0.0 and keep the earlier manuals available.
- The [benchmark review](../guides/performance.md#stable-release-recheck)
  includes raw timings and machine details for three additional runs.

See the [release notes](RELEASE-NOTES-v1.0.0.md) for compatibility and
the [upgrade guide](../start/upgrading.md) for build instructions.
