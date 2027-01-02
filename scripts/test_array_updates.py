import unittest
from unittest.mock import patch

import ArrayUpdates
import Bosatsu.Array as Array
import Bosatsu.Proto.Wire as Wire
import ProgExt


class ArrayUpdatesTest(unittest.TestCase):
    def test_operands_evaluated_once_in_order(self):
        # Use a slice so copying the entire backing tuple would also fail.
        original = ((2, 3, 4, 5), 1, 2)
        for update, expected in (
            (ArrayUpdates.push, (3, 4, 8)),
            (ArrayUpdates.insert, (3, 8, 4)),
            (ArrayUpdates.remove, (3,)),
            (ArrayUpdates.replace, (3, 8)),
        ):
            indexed = update is not ArrayUpdates.push
            for index in ([1, -1, 3] if indexed else [1]):
                with self.subTest(update=update.__name__, index=index):
                    calls = []

                    def producer(name, value):
                        def produce(_):
                            calls.append(name)
                            return value
                        return produce

                    args = {"array": producer("array", original)}
                    if indexed:
                        args["index"] = producer("index", ProgExt.int_low_bits_to_Int64(index))
                    if update is not ArrayUpdates.remove:
                        args["item"] = producer("item", 8)
                    with patch.object(ProgExt, "int64_to_Int", wraps=ProgExt.int64_to_Int) as unbox:
                        result = update(*args.values())
                        # push inserts at the length, so it unboxes one
                        # index as the other three do.
                        self.assertEqual(unbox.call_count, 1)
                    self.assertEqual(calls, list(args))
                    if index == 1:
                        self.assertEqual(result, (expected, 0, len(expected)))
                    else:
                        self.assertIs(result, original)

    def test_positive_range_overflow(self):
        with self.assertRaisesRegex(MemoryError, "9223372036854775808"):
            Array.range_Array(1 << 63)
        with self.assertRaisesRegex(MemoryError, "9223372036854775808"):
            Array.range_from_Array(4, (1 << 63) + 4)

    def test_oversized_field_rejected_before_concatenation(self):
        with patch.object(ProgExt, "length_Bytes", return_value=ProgExt.int_low_bits_to_Int64(1 << 31)), \
                patch.object(ProgExt, "concat_all_Bytes") as concat:
            with self.assertRaisesRegex(ValueError, "2147483648"):
                Wire.field_length_delimited(1, ProgExt.empty_Bytes)
            concat.assert_not_called()
