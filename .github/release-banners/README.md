# GitHub release banners

Use the `release-banners` branch for artwork so the library source archives stay small.
The [generator](release-banner.html) runs offline in a browser. It embeds the lock
mark from [the project logo](../../docs/assets/threadsafe-collections-fp-logo.svg).

![ThreadSafeCollections-FP v1.9.0 — Dictionary Key Batches](v1.9.0.png)

## Create a banner

1. Download `release-banner.html` and open it locally in a current browser.
2. Enter the release version, feature title and subtitle. Keep each line short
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

## Use it in a GitHub release

Put the image on its own line above the release description with a blank line
after it. Replace `COMMIT`, the version, title and filename in this example.
Keep essential information in the text of the release as well.

```markdown
![ThreadSafeCollections-FP v1.9.0 — Dictionary Key Batches](https://raw.githubusercontent.com/ikelaiah/threadsafecollections-fp/COMMIT/.github/release-banners/v1.9.0.png)
```

Preview the release, check the image and save the description. For an existing
release, keep its original tag, assets and other notes intact.
