"""Small offline regression for release approvals and package notice changes."""
from pathlib import Path
import tempfile
import tarfile
import unittest
from check import verify
from companion import sha


class Approval(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.volume = root / "ubuntu-sources-01.tar"
        self.volume.write_bytes(b"fixture")
        self.folder = root / "compliance"
        self.folder.mkdir()
        (self.folder / "SOURCES").mkdir()
        for p in [
            "dependencies.tsv",
            "review.tsv",
            "system.tsv",
            "gpu.tsv",
            "THIRD_PARTY_NOTICES.md",
            "ubuntu-source.tsv",
            "notices.sha256",
            "SOURCES/sources.lock",
            "SOURCES/scworkbench.tar.gz",
        ]:
            (self.folder / p).write_text("fixture")
        (self.folder / "ubuntu.sha256").write_text(
            sha(self.volume) + "  " + self.volume.name + "\n"
        )
        items = [
            sha(p) + "  " + str(p.relative_to(self.folder))
            for p in self.folder.rglob("*")
            if p.is_file()
        ]
        manifest = self.folder / "SHA256SUMS"
        manifest.write_text("\n".join(items) + "\n")
        self.approved = sha(manifest)
        self.archive = root / "compliance.tar.gz"
        self.pack()

    def pack(self):
        with tarfile.open(self.archive, "w:gz") as tar:
            tar.add(self.folder, arcname="compliance")

    def test_allowed(self):
        verify(self.archive, self.approved)

    def test_no_review(self):
        for value in ("", "0" * 64):
            with self.assertRaises(ValueError):
                verify(self.archive, value)

    def test_modified_evidence(self):
        for file in (
            "dependencies.tsv",
            "notices.sha256",
            "gpu.tsv",
            "SOURCES/scworkbench.tar.gz",
        ):
            with self.subTest(file=file):
                p = self.folder / file
                p.write_text("mutated")
                self.pack()
                with self.assertRaises(ValueError):
                    verify(self.archive, self.approved)
                p.write_text("fixture")

    def test_source_volume(self):
        self.volume.write_bytes(b"bad")
        with self.assertRaises(ValueError):
            verify(self.archive, self.approved)
        self.volume.unlink()
        with self.assertRaises(FileNotFoundError):
            verify(self.archive, self.approved)


if __name__ == "__main__":
    unittest.main()
