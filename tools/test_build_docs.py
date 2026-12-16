#!/usr/bin/env python3
"""Regression tests for the lightweight documentation publisher."""

from __future__ import annotations

import json
import re
import sys
import tempfile
import unittest
from pathlib import Path


TOOLS = Path(__file__).resolve().parent
ROOT = TOOLS.parent
sys.path.insert(0, str(TOOLS))

from build_docs import build_site, markdown_to_html  # noqa: E402


class BuildDocsTests(unittest.TestCase):
    def test_pascal_types_and_wildcards_survive_inline_formatting(self) -> None:
        page = markdown_to_html("`TList<T>` and `Push*` or `Pop*` **here**", str)
        self.assertIn("<code>TList&lt;T&gt;</code>", page.body)
        self.assertIn("<code>Push*</code> or <code>Pop*</code>", page.body)
        self.assertIn("<strong>here</strong>", page.body)

    def test_wrapped_steps_stay_in_the_same_ordered_list(self) -> None:
        page = markdown_to_html("1. Create\n   a list.\n2. Call\n   `Sort`.\n\nDone.", str)
        self.assertEqual(
            "<ol><li>Create a list.</li><li>Call <code>Sort</code>.</li></ol>\n<p>Done.</p>",
            page.body,
        )

    def write_fixture(self, root: Path) -> tuple[Path, Path, Path]:
        source = root / "docs"
        output = root / "site" / "1.9.1"
        site_root = output.parent
        (source / "start").mkdir(parents=True)
        (source / "index.md").write_text(
            "# ThreadSafeCollections-FP documentation\n\n"
            "Start with the [guide](start/guide.md).\n",
            encoding="utf-8",
        )
        (source / "start" / "guide.md").write_text(
            "# A tiny guide\n\n"
            "> [!NOTE]\n"
            "> This guide keeps Pascal's familiar 1-based indexing.\n\n"
            "## Repeat\n\n"
            "```pascal\n"
            "Writeln('Hello');\n"
            "```\n\n"
            "### Details\n\n"
            "The call writes one line.\n\n"
            "## Repeat\n\n"
            "The stable duplicate heading uses a distinct anchor.\n",
            encoding="utf-8",
        )
        (source / "layout.json").write_text(
            json.dumps(
                {
                    "schema_version": 2,
                    "release": "1.9.1",
                    "site_title": "ThreadSafeCollections-FP documentation",
                    "description": "Practical ThreadSafeCollections-FP documentation.",
                    "required_pages": ["index.md", "start/guide.md"],
                    "navigation": [
                        {
                            "title": "Getting Started",
                            "pages": [
                                {"path": "index.md", "title": "Introduction"},
                                {"path": "start/guide.md", "title": "Beginner Guide"},
                            ],
                        }
                    ],
                    "project": [{"title": "GitHub repository", "url": "https://github.com/example/ThreadSafeCollections-FP"}],
                    "homepage": {
                        "tagline": "A modern string toolkit for Free Pascal and Lazarus.",
                        "actions": [{"label": "Get Started", "path": "start/guide.md"}],
                    },
                }
            ),
            encoding="utf-8",
        )
        versions = source / "versions.json"
        versions.write_text(
            json.dumps(
                {
                    "schema_version": 1,
                    "current": "1.9.1",
                    "site_url": "https://example.invalid/ThreadSafeCollections-FP",
                    "repository_url": "https://github.com/example/ThreadSafeCollections-FP",
                    "versions": [{"release": "1.9.1", "source_ref": "main"}],
                }
            ),
            encoding="utf-8",
        )
        return source, output, site_root

    def test_builds_documentation_shell_navigation_and_pascal_code(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))

            build_site(source, output, site_root, source / "versions.json")

            index = (output / "index.html").read_text(encoding="utf-8")
            guide = (output / "start" / "guide.html").read_text(encoding="utf-8")
            landing = (site_root / "index.html").read_text(encoding="utf-8")
            self.assertIn('href="start/guide.html"', index)
            self.assertIn('class="doc-sidebar"', guide)
            self.assertIn('aria-label="Breadcrumb"', guide)
            self.assertIn('class="page-navigation"', guide)
            self.assertIn('class="on-page"', guide)
            self.assertIn('class="copy-code"', guide)
            self.assertIn('class="admonition admonition-note"', guide)
            self.assertIn('class="heading-anchor"', guide)
            self.assertIn('id="repeat-2"', guide)
            self.assertIn('rel="icon" href="../assets/favicon.svg"', guide)
            self.assertIn('rel="icon" href="1.9.1/assets/favicon.svg"', landing)
            self.assertTrue((output / "assets/favicon.svg").is_file())
            self.assertIn('id="version-select"', guide)
            self.assertIn('<pre><code class="language-pascal">', guide)
            self.assertTrue((output / "assets" / "site.css").is_file())
            self.assertTrue((output / "assets" / "site.js").is_file())
            self.assertTrue((output / "search-index.json").is_file())
            self.assertTrue((output / "search-index.js").is_file())
            self.assertIn(':root[data-theme="dark"]', (output / "assets" / "site.css").read_text(encoding="utf-8"))
            self.assertIn(
                "max-width: min(var(--reading-width), 52rem);",
                (output / "assets" / "site.css").read_text(encoding="utf-8"),
            )
            self.assertIn("ThreadSafeSearchIndex", (output / "assets" / "site.js").read_text(encoding="utf-8"))
            self.assertEqual("Getting Started", json.loads((output / "search-index.json").read_text(encoding="utf-8"))[1]["section"])
            self.assertIn("ThreadSafeCollections-FP documentation", landing)

    def test_example_links_use_the_local_program_even_offline(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source, output, site_root = self.write_fixture(root)
            program = root / "examples" / "Hello" / "Hello.lpr"
            program.parent.mkdir(parents=True)
            program.write_text("program Hello; begin end.", encoding="utf-8")
            (source / "start" / "guide.md").write_text(
                "# Hello\n\n[Run it](../../examples/Hello/Hello.lpr)\n", encoding="utf-8"
            )

            build_site(source, output, site_root, source / "versions.json")

            page = (output / "start" / "guide.html").read_text(encoding="utf-8")
            self.assertIn('href="../examples/Hello/Hello.lpr"', page)
            self.assertEqual(program.read_bytes(), (output / "examples/Hello/Hello.lpr").read_bytes())

    def test_rejects_a_broken_internal_link(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))
            (source / "index.md").write_text(
                "# ThreadSafeCollections-FP documentation\n\n[Missing](missing.md)\n",
                encoding="utf-8",
            )

            with self.assertRaisesRegex(ValueError, "broken internal link"):
                build_site(source, output, site_root, source / "versions.json")

    def test_rejects_an_unsafe_markdown_url(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))
            (source / "index.md").write_text(
                "# ThreadSafeCollections-FP documentation\n\n[Unsafe](javascript:alert(1))\n",
                encoding="utf-8",
            )

            with self.assertRaisesRegex(ValueError, "unsafe link"):
                build_site(source, output, site_root, source / "versions.json")

    def test_links_project_markdown_to_its_repository_source(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source, output, site_root = self.write_fixture(root)
            (root / "CHANGELOG.md").write_text("# Changelog\n", encoding="utf-8")
            (source / "index.md").write_text(
                "# ThreadSafeCollections-FP documentation\n\n[Changelog](../CHANGELOG.md#release-notes)\n",
                encoding="utf-8",
            )

            build_site(source, output, site_root, source / "versions.json")

            index = (output / "index.html").read_text(encoding="utf-8")
            self.assertIn("https://github.com/example/ThreadSafeCollections-FP/blob/main/CHANGELOG.md#release-notes", index)

    def test_builds_a_preserved_release_from_its_own_source(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source, _output, site_root = self.write_fixture(root)
            (source / "layout.json").write_text(
                json.dumps({"schema_version": 1, "release": "1.9.0"}),
                encoding="utf-8",
            )
            versions = source / "versions.json"
            metadata = json.loads(versions.read_text(encoding="utf-8"))
            metadata["versions"].append({"release": "1.9.0", "source_ref": "v1.9.0"})
            versions.write_text(json.dumps(metadata), encoding="utf-8")
            output = site_root / "1.9.0"

            build_site(source, output, site_root, versions, release="1.9.0")

            release = json.loads((output / "release.json").read_text(encoding="utf-8"))
            self.assertEqual("1.9.0", release["release"])

    def test_rejects_an_undeclared_selected_release(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))

            with self.assertRaisesRegex(ValueError, "not declared"):
                build_site(source, output, site_root, source / "versions.json", release="2.0.0")

    def test_builds_unlisted_compatibility_pages_without_showing_them_in_navigation(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))
            (source / "history.md").write_text(
                "# Historical release note\n\nPreserved for an existing link.\n",
                encoding="utf-8",
            )
            layout_path = source / "layout.json"
            layout = json.loads(layout_path.read_text(encoding="utf-8"))
            layout["hidden_pages"] = ["history.md"]
            layout["required_pages"].append("history.md")
            layout_path.write_text(json.dumps(layout), encoding="utf-8")

            build_site(source, output, site_root, source / "versions.json")

            index = (output / "index.html").read_text(encoding="utf-8")
            self.assertTrue((output / "history.html").is_file())
            self.assertNotIn('href="history.html"', index)

    def test_copies_and_renders_documentation_images(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            source, output, site_root = self.write_fixture(Path(directory))
            (source / "assets").mkdir()
            (source / "assets" / "mark.svg").write_text(
                '<svg xmlns="http://www.w3.org/2000/svg"/>', encoding="utf-8"
            )
            (source / "index.md").write_text(
                "# ThreadSafeCollections-FP documentation\n\n"
                "![ThreadSafeCollections mark](assets/mark.svg)\n",
                encoding="utf-8",
            )

            build_site(source, output, site_root, source / "versions.json")

            index = (output / "index.html").read_text(encoding="utf-8")
            self.assertIn('src="assets/mark.svg"', index)
            self.assertIn('alt="ThreadSafeCollections mark"', index)
            self.assertTrue((output / "assets" / "mark.svg").is_file())

    def test_current_generated_site_contains_no_stringkit_branding(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            site_root = Path(directory) / "site"
            versions = ROOT / "docs" / "versions.json"
            current = json.loads((ROOT / "docs/layout.json").read_text(encoding="utf-8"))["release"]
            build_site(ROOT / "docs", site_root / current, site_root, versions)

            generated = "\n".join(
                path.read_text(encoding="utf-8")
                for path in site_root.rglob("*")
                if path.is_file() and path.suffix in {".css", ".html", ".js", ".json", ".txt"}
            ).lower()
            self.assertNotIn("stringkit", generated)


    def test_version_selector_lists_all_versions_with_a_single_current(self) -> None:
        def options(html: str) -> list[tuple[str, str, str]]:
            return re.findall(r'<option value="([^"]+)"([^>]*)?>(.*?)</option>', html)

        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source, _output, site_root = self.write_fixture(root)
            versions = source / "versions.json"
            metadata = json.loads(versions.read_text(encoding="utf-8"))
            metadata["versions"].append({"release": "1.9.0", "source_ref": "v1.9.0"})
            versions.write_text(json.dumps(metadata), encoding="utf-8")
            output = site_root / "1.9.1"

            build_site(source, output, site_root, versions)

            current_html = (output / "index.html").read_text(encoding="utf-8")
            current_options = options(current_html)
            labels = {text for _, _attrs, text in current_options}
            self.assertEqual({"v1.9.1 (current)", "v1.9.0"}, labels)
            self.assertNotIn("v1.9.0 (current)", current_html)
            by_label = {text: (value, attrs) for value, attrs, text in current_options}
            current_option = by_label["v1.9.1 (current)"]
            self.assertTrue("selected" in current_option[1], current_options)
            self.assertEqual("index.html", current_option[0])
            legacy_option = by_label["v1.9.0"]
            self.assertTrue("selected" not in legacy_option[1], current_options)
            self.assertEqual("../1.9.0/index.html", legacy_option[0])

            # v1.9.0 site: same shared catalogue, nothing about 1.9.0 is current.
            (source / "layout.json").write_text(json.dumps({"schema_version": 1, "release": "1.9.0"}), encoding="utf-8")
            legacy_output = site_root / "1.9.0"
            build_site(source, legacy_output, site_root, versions, release="1.9.0")

            legacy_html = (legacy_output / "index.html").read_text(encoding="utf-8")
            legacy_options = options(legacy_html)
            legacy_labels = {text for _v, _a, text in legacy_options}
            self.assertEqual({"v1.9.1 (current)", "v1.9.0"}, legacy_labels)
            self.assertNotIn("v1.9.0 (current)", legacy_html)
            legacy_by_label = {text: (value, attrs) for value, attrs, text in legacy_options}
            self.assertEqual("index.html", legacy_by_label["v1.9.0"][0])
            self.assertTrue("selected" in legacy_by_label["v1.9.0"][1], legacy_options)
            self.assertEqual("../1.9.1/index.html", legacy_by_label["v1.9.1 (current)"][0])
            self.assertTrue("selected" not in legacy_by_label["v1.9.1 (current)"][1], legacy_options)

    def test_builds_legacy_documentation_without_layout_json(self) -> None:
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            source = root / "docs"
            output = root / "site" / "1.9.1"
            site_root = output.parent
            source.mkdir(parents=True)
            # Historical tag with a flat markdown tree and no documentation
            # infrastructure (no layout.json): README.md is the site home.
            (source / "README.md").write_text(
                "# Legacy documentation\n\nHome page. See [Notes](notes.md).\n",
                encoding="utf-8",
            )
            (source / "notes.md").write_text("# Notes\n\nSome notes.\n", encoding="utf-8")
            (source / "versions.json").write_text(
                json.dumps(
                    {
                        "schema_version": 1,
                        "current": "1.9.1",
                        "site_url": "https://example.invalid/threadsafecollections-fp",
                        "repository_url": "https://github.com/example/threadsafecollections-fp",
                        "versions": [{"release": "1.9.1", "source_ref": "v1.9.1"}],
                    }
                ),
                encoding="utf-8",
            )

            build_site(source, output, site_root, source / "versions.json")

            self.assertTrue((output / "index.html").is_file())
            self.assertTrue((output / "notes.html").is_file())
            index_html = (output / "index.html").read_text(encoding="utf-8")
            self.assertIn('href="notes.html"', index_html)
            self.assertIn('id="version-select"', index_html)
            self.assertIn('class="doc-sidebar"', index_html)
            index_entries = json.loads((output / "search-index.json").read_text(encoding="utf-8"))
            self.assertEqual({"index.html", "notes.html"}, {entry["url"] for entry in index_entries})


if __name__ == "__main__":
    unittest.main()
