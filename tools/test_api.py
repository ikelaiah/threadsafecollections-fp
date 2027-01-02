"""Exercise the public API snapshot independently of the frozen file."""
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

from check_api import ROOT, declarations


class FreezeTest(unittest.TestCase):
    def test_original_declarations_kept_in_order(self):
        old = (ROOT / "tests/api-v0.9.0.txt").read_text(encoding="utf-8")
        new = (ROOT / "tests/api-v1.4.0.txt").read_text(encoding="utf-8")
        previous = (ROOT / "tests/api-v1.3.0.txt").read_text(encoding="utf-8")
        lines = iter(new.splitlines())
        for line in previous.splitlines():
            self.assertTrue(line in lines, f"Removed or reordered v1.3 declaration: {line}")
        lines = iter(new.splitlines())
        for line in old.splitlines():
            self.assertTrue(line in lines, f"Removed or reordered declaration: {line}")
        # A new required interface member breaks third-party implementations.
        start = "ILockToken = interface"
        end = "[ThreadSafeCollections.List.pas]"

        def interfaces(snapshot):
            return snapshot.split(start, 1)[1].split(end, 1)[0]

        self.assertEqual(interfaces(old), interfaces(new))
        # Only one new class, immediately before the HashSet unit.
        boundary = "[ThreadSafeCollections.HashSet.pas]"
        prefix, suffix = previous.split(boundary)
        self.assertTrue(new.startswith(prefix.rstrip() + "\ngeneric TStripedDictionary<"))
        self.assertEqual(suffix, new.split(boundary)[1])

    def test_threshold_additions(self):
        before = (ROOT / "tests/api-v1.4.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.5.0.txt").read_text(encoding="utf-8")
        query = "  function HasAtLeast(Minimum: Integer): Boolean;\n"
        empty = "  function IsEmpty: Boolean;\n"
        self.assertEqual(current.count(query), 2)
        self.assertEqual(current.replace(query + empty, "", 1).replace(query, ""), before)

    def test_batch_additions(self):
        before = (ROOT / "tests/api-v1.5.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.6.0.txt").read_text(encoding="utf-8")
        for name, count in (("TryTakeBatch", 2), ("TryPopFrontBatch", 1), ("TryPopBackBatch", 1)):
            declaration = f"  function {name}(Amount: Integer; out Items: specialize TArray<T>): Boolean;\n"
            self.assertEqual(current.count(declaration), count)
            current = current.replace(declaration, "")
        self.assertEqual(current, before)

    def test_compaction_additions(self):
        before = (ROOT / "tests/api-v1.6.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.7.0.txt").read_text(encoding="utf-8")
        self.assertEqual(current.count("  procedure Compact;\n"), 4)
        current = current.replace("  procedure Compact;\n", "")
        deque = "  procedure TrimExcess;\n  property Capacity: Integer read GetCapacity;\n"
        self.assertEqual(current.replace(deque, "", 1), before)

    def test_capacity_additions(self):
        before = (ROOT / "tests/api-v1.7.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.8.0.txt").read_text(encoding="utf-8")
        reserve = "  procedure EnsureCapacity(Minimum: Integer);\n"
        helper = "function BucketsForEntries(Entries: Int64): Integer;\n"
        self.assertEqual(current.count(reserve), 5)
        self.assertEqual(current.replace(reserve, "").replace(helper, "", 1), before)

    def test_dictionary_batch_additions(self):
        before = (ROOT / "tests/api-v1.8.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.9.0.txt").read_text(encoding="utf-8")
        for signature in (
            "  function TryGetValues(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;\n",
            "  function TryRemoveBatch(const Keys: array of TKey; var Values: specialize TValueArray<TValue>): Boolean;\n",
            "  function RemoveRange(const Keys: array of TKey): Integer;\n",
        ):
            self.assertEqual(current.count(signature), 2)
            current = current.replace(signature, "")
        self.assertEqual(current, before)

    def test_deque_peek_additions(self):
        before = (ROOT / "tests/api-v1.9.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.10.0.txt").read_text(encoding="utf-8")
        for end in ("Front", "Back"):
            line = f"  function TryPeek{end}Batch(Amount: Integer; out Items: specialize TArray<T>): Boolean;\n"
            self.assertEqual(current.count(line), 1)
            current = current.replace(line, "")
        self.assertEqual(current, before)

    def test_deque_drain_additions(self):
        before = (ROOT / "tests/api-v1.10.0.txt").read_text(encoding="utf-8")
        current = (ROOT / "tests/api-v1.11.0.txt").read_text(encoding="utf-8")
        for end in ("Front", "Back"):
            line = f"  function Pop{end}UpTo(Maximum: Integer; out Items: specialize TArray<T>): Integer;\n"
            self.assertEqual(current.count(line), 1)
            current = current.replace(line, "")
        self.assertEqual(current, before)

    def test_concurrency_preserves_api(self):
        snapshots = ROOT / "tests"
        self.assertEqual((snapshots / "api-v1.11.0.txt").read_bytes(),
                         (snapshots / "api-v1.12.0.txt").read_bytes())

    def test_consumer(self):
        with tempfile.TemporaryDirectory() as work:
            subprocess.run(["fpc", "-B", "-Cr", "-Co", "-Fusrc", f"-FU{work}", f"-FE{work}",
                            "tests/PublicApi.lpr"], cwd=ROOT, check=True)
            exe = Path(work) / ("PublicApi.exe" if os.name == "nt" else "PublicApi")
            subprocess.run([str(exe)], check=True, timeout=30)

    def test_documents_and_private_details_are_ignored(self):
        source = """unit Test; interface
          type
          TBox = class
          private
             function Hidden: Integer;
          public
             procedure Put(const A: Integer = 0);
          end;
          implementation
          end."""
        self.assertEqual(declarations(source), declarations(
            source.replace("Hidden", "Internal").replace("procedure", "// note\n procedure")))
        self.assertNotEqual(declarations(source), declarations(source.replace("= 0", "= 1")))
        self.assertNotEqual(declarations(source), declarations(source.replace("public", "private")))

    def test_interface_identity_and_order_are_preserved(self):
        source = """unit Test; interface
        type
        IBox = interface
          ['{A8F9D6B3-C2E4-4F5D-9E8A-1B7D3F2C8A0D}']
          procedure A;
          procedure B;
        end;
        implementation
        end."""
        self.assertNotEqual(declarations(source), declarations(source.replace("A8F9", "B8F9")))
        self.assertNotEqual(declarations(source), declarations(
            source.replace("procedure A;\n          procedure B;", "procedure B;\n          procedure A;")))

    def test_nested_enumerator_retains_outer_visibility(self):
        source = """unit Test; interface
        type
          TBox = class
          private
            type
              TEnumerator = class
              public
                function MoveNext: Boolean;
              end;
            procedure Hidden;
          public
            function GetEnumerator: TEnumerator;
          end;
        implementation
        end."""
        api = declarations(source)
        self.assertIn("MoveNext", api)
        self.assertIn("GetEnumerator", api)
        self.assertNotIn("Hidden", api)


if __name__ == "__main__":
    unittest.main()
