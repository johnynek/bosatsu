import errno
import unittest
from unittest.mock import patch

import Bosatsu.IO.Process as ProcessIO
import ProgExt


INHERITED_STDIO = ((0,), (0,), (0,))


def spawn_calls(program, args):
    bosatsu_args = ProgExt.py_to_bosatsu_list(args)
    # Structs are tuples; mixed-arity enums use tagged tuples in Python.
    command = (program, bosatsu_args, (0,), (0,))
    prepared = (
        program,
        bosatsu_args,
        ProgExt._none,
        False,
        ProgExt.py_to_bosatsu_list([]),
    )
    return (
        ("spawn", lambda: ProgExt.spawn_process(program, bosatsu_args, INHERITED_STDIO)),
        ("spawn_command", lambda: ProcessIO.spawn_command(command, INHERITED_STDIO)),
        ("spawn_prepared", lambda: ProgExt.spawn_prepared(prepared, INHERITED_STDIO)),
    )


class SpawnRegressionTest(unittest.TestCase):
    def assert_invalid(self, program, args):
        for entry_point, make_action in spawn_calls(program, args):
            with self.subTest(entry_point=entry_point, program=program, args=args):
                with patch.object(
                    ProgExt.subprocess,
                    "Popen",
                    side_effect=PermissionError(errno.EACCES, "launcher sentinel"),
                ) as launch, patch.object(
                    ProgExt,
                    "_stdio_to_popen_arg",
                    wraps=ProgExt._stdio_to_popen_arg,
                ) as prepare_stdio:
                    ok, err = ProgExt._run_prog_value(make_action())

                self.assertFalse(ok, err)
                self.assertEqual(ProgExt._IOERR_INVALID_ARGUMENT, err[0], err)
                launch.assert_not_called()
                prepare_stdio.assert_not_called()

    def test_empty_program(self):
        self.assert_invalid("", [])

    def test_nul_in_program_or_argument(self):
        for text in ("", "plain", "two words", "λ🙂"):
            for index in range(len(text) + 1):
                invalid = text[:index] + "\0" + text[index:]
                self.assert_invalid(invalid, ["safe"])
                for arg_index in range(3):
                    args = ["safe"] * 3
                    args[arg_index] = invalid
                    self.assert_invalid("program", args)

    def test_valid_argv_and_missing_executable_mapping(self):
        valid_program = "bosatsu-missing-test-command"
        valid_args = ["", "two words", "λ🙂"]
        expected_argv = [valid_program, *valid_args]

        for entry_point, make_action in spawn_calls(valid_program, valid_args):
            with self.subTest(entry_point=entry_point):
                with patch.object(
                    ProgExt.subprocess,
                    "Popen",
                    side_effect=FileNotFoundError(errno.ENOENT, "missing executable"),
                ) as launch:
                    action = make_action()
                    launch.assert_not_called()
                    ok, err = ProgExt._run_prog_value(action)

                self.assertFalse(ok, err)
                self.assertEqual(ProgExt._IOERR_NOT_FOUND, err[0], err)
                launch.assert_called_once()
                self.assertEqual(expected_argv, launch.call_args.args[0])


if __name__ == "__main__":
    unittest.main()
