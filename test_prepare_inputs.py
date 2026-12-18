"""We check archive selection and restoration without contacting Zenodo."""
from io import BytesIO
import json
from pathlib import Path
from tempfile import TemporaryDirectory
import unittest
from unittest.mock import patch
from zipfile import ZipFile

import Prepare_inputs as inputs


class TestInputs(unittest.TestCase):
    def setUp(self):
        work = TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name).resolve()
        override = patch.object(inputs, "ROOT", self.root)
        override.start()
        self.addCleanup(override.stop)
        self.archive = self.root / "sample.zip"
        self.path = self.root / "test" / "sample.csv"
        self.path.parent.mkdir()
        self.path.write_bytes(b"example\n")
        with ZipFile(self.archive, "w") as z:
            z.write(self.path, "test/sample.csv")
        self.info = {
            "archive": self.archive.name,
            "size": self.archive.stat().st_size,
            "sha256": inputs.digest(self.archive),
            "files": {"test/sample.csv": {"size": 8, "sha256": inputs.digest(self.path)}},
        }
        (self.root / "Input_archive.json").write_text(json.dumps(self.info))
        self.path.unlink()
        self.entry = {
            "record_url": "https://zenodo.org/records/123",
            "public_access_verified": True,
            "files": [{"filename": self.archive.name, "bytes": self.info["size"],
                       "sha256": self.info["sha256"]}],
        }

    @staticmethod
    def catalogue(*records):
        return BytesIO(json.dumps({"records": records}).encode())

    @patch.object(inputs, "urlopen")
    def test_download_only_verified_match(self, request):
        request.side_effect = [self.catalogue(self.entry), BytesIO(self.archive.read_bytes())]
        self.archive.unlink()
        inputs.prepare(verify=True)
        self.assertEqual(request.call_args.args[0].full_url, "https://zenodo.org/records/123/files/sample.zip?download=1")
        self.assertEqual(self.path.read_bytes(), b"example\n")

    @patch.object(inputs, "urlopen")
    def test_missing_private_and_stale_entries(self, request):
        self.archive.unlink()
        private = dict(self.entry, public_access_verified=False)
        stale = dict(self.entry, files=[dict(self.entry["files"][0], sha256="old")])
        for records in ([], [private], [stale]):
            request.return_value = self.catalogue(*records)
            with self.assertRaisesRegex(SystemExit, "--archive"):
                inputs.prepare()
            self.assertFalse(self.path.exists())
        self.assertEqual(request.call_count, 3)

    @patch.object(inputs, "urlopen")
    def test_pinned_record_is_independent_of_catalogue(self, request):
        info = dict(self.info, zenodo_record="456")
        self.assertEqual(inputs.record_number(info), "456")
        request.assert_not_called()

    def test_bad_archive_and_modified_inputs(self):
        self.archive.write_bytes(b"x" * self.info["size"])
        with self.assertRaisesRegex(ValueError, "Incorrect or incomplete"):
            inputs.prepare()
        self.assertFalse(self.path.exists())
        self.path.write_bytes(b"changed\n")
        inputs.prepare()
        self.assertEqual(self.path.read_bytes(), b"changed\n")
        with self.assertRaisesRegex(ValueError, "differs"):
            inputs.prepare(verify=True)
