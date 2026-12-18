import errno
import unittest
from unittest.mock import patch

import Bosatsu.IO.Process as ProcessIO
import ProgExt


INHERITED_STDIO = ((0,), (0,), (0,))


def spawn_actions(program, args):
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
        ("spawn_process", ProgExt.spawn_process(
            program, bosatsu_args, INHERITED_STDIO)),
        ("spawn_command", ProcessIO.spawn_command(command, INHERITED_STDIO)),
        ("spawn_prepared", ProgExt.spawn_prepared(prepared, INHERITED_STDIO)),
    )


def nul_variants(value):
    return [
        value[:index] + "\0" + value[index:]
        for index in range(len(value) + 1)
    ]


def generated_nul_cases():
    cases = []
    for value in ("", "plain", "two words", "λ🙂"):
        for insertion_index, invalid_value in enumerate(nul_variants(value)):
            cases.append((
                "generated NUL program in {!r} at {}".format(value, insertion_index),
                invalid_value,
                ["safe"],
            ))
            for argument_index in range(3):
                args = (
                    ["safe"] * argument_index
                    + [invalid_value]
                    + ["safe"] * (2 - argument_index)
                )
                cases.append((
                    "generated NUL argument in {!r} at {} at argument {}".format(
                        value, insertion_index, argument_index),
                    "program",
                    args,
                ))
    return cases


class SpawnRegressionTest(unittest.TestCase):
    def assert_invalid_cases(self, cases):
        for case_name, program, args in cases:
            for path_name, action in spawn_actions(program, args):
                with self.subTest(case=case_name, launch_path=path_name):
                    with patch.object(
                        ProgExt.subprocess,
                        "Popen",
                        side_effect=PermissionError(
                            errno.EACCES, "launcher sentinel"),
                    ) as launch:
                        with patch.object(
                            ProgExt,
                            "_stdio_to_popen_arg",
                            wraps=ProgExt._stdio_to_popen_arg,
                        ) as prepare_stdio:
                            ok, err = ProgExt._run_prog_value(action)
                            with self.subTest(observation="error constructor"):
                                self.assertFalse(
                                    ok, (case_name, path_name, err))
                                self.assertEqual(
                                    ProgExt._IOERR_INVALID_ARGUMENT,
                                    err[0],
                                    (case_name, path_name, err),
                                )
                            with self.subTest(observation="launcher"):
                                launch.assert_not_called()
                            with self.subTest(observation="stdio preparation"):
                                prepare_stdio.assert_not_called()

    def test_explicit_invalid_program_and_argument_strings(self):
        self.assert_invalid_cases([
            ("empty program", "", []),
            ("NUL in program", "program\0name", []),
            ("NUL in argument", "program", ["argument\0value"]),
        ])

    def test_generated_nul_insertions_in_programs_and_arguments(self):
        self.assert_invalid_cases(generated_nul_cases())

    def test_action_construction_does_not_launch(self):
        with patch.object(ProgExt.subprocess, "Popen") as launch:
            actions = spawn_actions("valid-program", ["argument"])
            for path_name, _ in actions:
                with self.subTest(launch_path=path_name):
                    launch.assert_not_called()

    def test_valid_argv_and_missing_executable_mapping(self):
        valid_program = "bosatsu-missing-test-command"
        valid_args = ["", "two words", "λ🙂"]
        expected_argv = [valid_program, *valid_args]

        for path_name, action in spawn_actions(valid_program, valid_args):
            with self.subTest(launch_path=path_name):
                with patch.object(
                    ProgExt.subprocess,
                    "Popen",
                    side_effect=FileNotFoundError(
                        errno.ENOENT, "missing executable"),
                ) as launch:
                    ok, err = ProgExt._run_prog_value(action)
                    self.assertFalse(ok, (path_name, err))
                    self.assertEqual(
                        ProgExt._IOERR_NOT_FOUND, err[0], (path_name, err))
                    launch.assert_called_once()
                    self.assertEqual(
                        expected_argv, launch.call_args.args[0], path_name)


if __name__ == "__main__":
    unittest.main()
