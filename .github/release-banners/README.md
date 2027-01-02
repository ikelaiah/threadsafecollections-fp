# GitHub release banners

Use the `release-banners` branch for artwork so the library source archives stay small.
The [generator](release-banner.html) runs offline in a browser. It embeds the lock
mark from [the project logo](../../docs/assets/threadsafe-collections-fp-logo.svg).

![ThreadSafeCollections-FP v1.9.0 — Dictionary Key Batches](v1.9.0.png)

## Create a banner

1. Download `release-banner.html` and open it locally in a current browser.
2. Enter the version or documentation tag, feature title and subtitle. Keep each line short
   enough to read in the preview. The generator adjusts text size and disables
   export if the text would overlap the illustration.
3. Select **Download PNG**. Save the 1280 × 400 image beside this file using
   the suggested filename. Check the image at a narrow width.
4. Commit the PNG on `release-banners` and push that branch. Copy the full commit
   hash from `git rev-parse HEAD` so the image stays the same as the branch evolves.

| Version | Accent |
|---|---|
| Major, such as v2.0.0 | Gold |
| Minor, such as v1.9.0 | Blue and cyan |
| Patch, such as v1.9.1 | Green |
| Candidate, such as v2.0.0-rc.1 | Purple |
| Manual, such as docs-v1.9.0-docsprout-1.22.0 | Coral with a book icon |

## Use it in a GitHub release

Put the image on its own line above the release description with a blank line
after it. Replace `COMMIT`, the version, title and filename in this example.
Keep essential information in the text of the release as well.

```markdown
![ThreadSafeCollections-FP v1.9.0 — Dictionary Key Batches](https://raw.githubusercontent.com/ikelaiah/threadsafecollections-fp/COMMIT/.github/release-banners/v1.9.0.png)
```

Preview the release, check the image and save the description. For an existing
release, keep its original tag, assets and other notes intact.

## Release archive

Select a version to read the release notes or a title to open its banner.

| Release | Banner |
|---|---|
| [docs-v1.12.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.12.0-docsprout-1.22.0) | [Offline Manual](docs-v1.12.0-docsprout-1.22.0.png) |
| [docs-v1.11.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.11.0-docsprout-1.22.0) | [Offline Manual](docs-v1.11.0-docsprout-1.22.0.png) |
| [docs-v1.10.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.10.0-docsprout-1.22.0) | [Offline Manual](docs-v1.10.0-docsprout-1.22.0.png) |
| [docs-v1.9.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.9.0-docsprout-1.22.0) | [Offline Manual](docs-v1.9.0-docsprout-1.22.0.png) |
| [docs-v1.8.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.8.0-docsprout-1.22.0) | [Offline Manual](docs-v1.8.0-docsprout-1.22.0.png) |
| [docs-v1.7.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.7.0-docsprout-1.22.0) | [Offline Manual](docs-v1.7.0-docsprout-1.22.0.png) |
| [docs-v1.6.0-docsprout-1.22.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/docs-v1.6.0-docsprout-1.22.0) | [Offline Manual](docs-v1.6.0-docsprout-1.22.0.png) |
| [v1.12.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.12.0) | [Faster Deque Batches](v1.12.0.png) |
| [v1.11.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.11.0) | [Bounded Batch Pops](v1.11.0.png) |
| [v1.10.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.10.0) | [Deque Batch Previews](v1.10.0.png) |
| [v1.9.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.9.0) | [Dictionary Key Batches](v1.9.0.png) |
| [v1.8.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.8.0) | [Capacity Planning](v1.8.0.png) |
| [v1.7.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.7.0) | [Memory Reclamation](v1.7.0.png) |
| [v1.6.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.6.0) | [Atomic Batch Claims](v1.6.0.png) |
| [v1.5.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.5.0) | [Exact Size Checks](v1.5.0.png) |
| [v1.4.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.4.0) | [Striped Dictionaries](v1.4.0.png) |
| [v1.3.2](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.3.2) | [Lock Striping in Depth](v1.3.2.png) |
| [v1.3.1](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.3.1) | [Performance Engineering](v1.3.1.png) |
| [v1.3.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.3.0) | [Sorted Lists](v1.3.0.png) |
| [v1.2.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.2.0) | [Striped Hash Sets](v1.2.0.png) |
| [v1.1.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.1.0) | [Atomic Operations](v1.1.0.png) |
| [v1.0.1](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.0.1) | [Adaptive Locking](v1.0.1.png) |
| [v1.0.1-rc.1](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.0.1-rc.1) | [Adaptive Locking Preview](v1.0.1-rc.1.png) |
| [v1.0.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.0.0) | [First Stable Release](v1.0.0.png) |
| [v1.0.0-rc.1](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v1.0.0-rc.1) | [First Release Candidate](v1.0.0-rc.1.png) |
| [v0.9.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.9.0) | [Public API Freeze](v0.9.0.png) |
| [v0.8.11](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.11) | [Hashing and Equality](v0.8.11.png) |
| [v0.8.10](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.10) | [Collection Edge Cases](v0.8.10.png) |
| [v0.8.9](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.9) | [Reentrant Locking](v0.8.9.png) |
| [v0.8.8](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.8) | [Concurrency Testing](v0.8.8.png) |
| [v0.8.7](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.7) | [Automated Verification](v0.8.7.png) |
| [v0.8.6](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.6) | [Five-Minute Quick Start](v0.8.6.png) |
| [v0.8.5](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.5) | [Faster Set Intersection](v0.8.5.png) |
| [v0.8.4](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.4) | [Sorted List Lookup](v0.8.4.png) |
| [v0.8.3](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.3) | [API Cheat Sheet](v0.8.3.png) |
| [v0.8.2](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.2) | [Concurrency Fixes](v0.8.2.png) |
| [v0.8.1](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.1) | [Operation Costs](v0.8.1.png) |
| [v0.8.0](https://github.com/ikelaiah/threadsafecollections-fp/releases/tag/v0.8.0) | [Faster Bulk Operations](v0.8.0.png) |
