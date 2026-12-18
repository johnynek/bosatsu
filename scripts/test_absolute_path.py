import errno
import os
import unittest
from unittest.mock import patch

import Bosatsu.IO.Path as PathIO
import Bosatsu.IO.System as SystemIO
import ProgExt


def path_from_text(text):
    parsed = PathIO.string_to_Path(text)
    if parsed[0] != 1:
        raise AssertionError("invalid test path: {!r}".format(text))
    return parsed[1]


def path_bytes(path):
    return ProgExt._bytes_view_slice(PathIO.path_to_Bytes(path))


@unittest.skipUnless(os.name == "posix", "requires POSIX getcwdb behavior")
class AbsolutePathTest(unittest.TestCase):
    def test_absolute_root_succeeds_when_working_directory_is_unavailable(self):
        root = path_from_text("/")
        with patch.object(
            os,
            "getcwdb",
            side_effect=OSError(errno.ENOENT, "working directory removed"),
        ) as failed_cwd:
            result = ProgExt._run_prog_value(SystemIO.absolute_path(root))

        self.assertTrue(result[0], result[1])
        self.assertEqual(path_bytes(result[1]), b"/")
        self.assertEqual(failed_cwd.call_count, 0)

    def test_relative_path_propagates_working_directory_not_found(self):
        relative = path_from_text("link/../child")
        with patch.object(
            os,
            "getcwdb",
            side_effect=OSError(errno.ENOENT, "working directory removed"),
        ) as failed_cwd:
            result = ProgExt._run_prog_value(SystemIO.absolute_path(relative))

        self.assertFalse(result[0])
        self.assertEqual(result[1], (ProgExt._IOERR_NOT_FOUND, "working_dir"))
        self.assertEqual(failed_cwd.call_count, 1)

    def test_healthy_cwd_leaves_absolute_path_lexically_unchanged(self):
        absolute = path_from_text("/link/../child")
        with patch.object(os, "getcwdb", return_value=b"/base") as healthy_cwd:
            result = ProgExt._run_prog_value(SystemIO.absolute_path(absolute))

        self.assertTrue(result[0], result[1])
        self.assertEqual(path_bytes(result[1]), b"/link/../child")
        self.assertEqual(healthy_cwd.call_count, 0)

    def test_healthy_cwd_joins_relative_path_lexically(self):
        relative = path_from_text("link/../child")
        with patch.object(os, "getcwdb", return_value=b"/base") as healthy_cwd:
            result = ProgExt._run_prog_value(SystemIO.absolute_path(relative))

        self.assertTrue(result[0], result[1])
        self.assertEqual(path_bytes(result[1]), b"/base/link/../child")
        self.assertEqual(healthy_cwd.call_count, 1)


if __name__ == "__main__":
    unittest.main(verbosity=2)
