# Maintaining the ThreadSafeCollections-FP documentation site

## Publishing with DocSprout 1.22.0

Use Python 3.13 and a full clone with all tags. In a virtual environment
at the repository root, run the following commands with a fresh output directory.

~~~sh
python -m pip install -r tools/docs-requirements.txt
python tools/publish_docs.py --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
python -m http.server --directory site --bind 127.0.0.1 8000
~~~

Open [the local site](http://127.0.0.1:8000/). Choose **Style** to switch
between Classic, Paper, E-ink and Glassmorphic. On phones, open **Display**
first. **Mode** controls light, dark and system colours independently.

The publisher stages the catalogue in temporary native DocSprout layouts.
It reads Markdown from the refs in `docs/versions.json` and applies the
branding in `docs/docsprout.json` across all editions. Add `--preview` to use
the checkout for the edition under development. The ZIP and its SHA-256 file
in `artifacts/` cover the whole catalogue. Extract the ZIP before opening
`index.html` offline.

The older builder remains available for historical layout parsing, regression
tests and compatibility checks. Use `tools/publish_docs.py` for the Pages site.

## Add or reorganise a page

1. Add the Markdown page under `docs/`.
2. Add its path to `required_pages` in `docs/layout.json`.
3. Add it to a `navigation` section for a primary page, or to `hidden_pages`
   when keeping an existing URL without placing it in the main sidebar.
4. Run the checks below.

`hidden_pages` are still generated and indexed so existing bookmarks remain
useful; they are simply not first-class navigation.

The documentation home page is `docs/index.md`, and its introduction and shortcuts use
the `homepage` block in `docs/layout.json`.

## Change a recipe

Recipes live in `docs/guides/recipes.md`. Every Pascal code block must match a
compiled-and-run program under `examples/documentation/` with the same expected
output, otherwise `tools/check_docs.py` and `tools/test_docs_examples.py` fail:

- edit the matching `examples/documentation/NN_*.pas` program and its
  `NN_*.output` expectation;
- match the `pascal` and `output` blocks to the program and expected output;
- refer to it with `[Source program](../../examples/documentation/NN_*.pas)`.

## Add a version

Add `release` and `source_ref` to `docs/versions.json`. Set `docs/layout.json`
to the same release. For a prerelease, set `candidate` in the catalogue
and keep `current` on the latest stable manual. The default build previews
the candidate from the checkout and reads the other manuals from tags.
The offline ZIP carries the candidate version. At stable promotion remove
`candidate` and update `current`.
The release workflow reads all versions from tags.
The builder supports the flat Markdown tree used by v0.8.8 through its
legacy navigation fallback.

## Local verification

```text
pwsh -NoProfile -File ./tools/check-release-metadata.ps1 -ExpectedVersion 1.10.0
pwsh -NoProfile -File ./tools/check-docs.ps1
python tools/test_docs_examples.py
python tools/test_build_docs.py
python tools/test_build_all_docs.py
python tools/test_check_built_docs.py
python tools/test_check_docs.py
python tools/check_docs.py
python tools/publish_docs.py --preview --site-root site --offline-dir artifacts
python tools/check_built_docs.py --site site
```

The site includes local copies of linked Pascal examples for offline reading.
The resulting archive is `artifacts/threadsafecollections-fp-docs-<version>.zip`
with a matching `.sha256` checksum. Open `site/index.html` through a local web
server when visually checking the site.

The CI workflow checks changes on push. Publishing a GitHub release starts
`release.yml`, which verifies the tag against the release metadata.
After it passes, `documentation.yml` runs from the default branch, builds
each manual from its tag and deploys to the protected Pages environment.
Running the documentation workflow manually on `main` publishes that
catalogue from its immutable refs. Use the local commands above for a private preview.
