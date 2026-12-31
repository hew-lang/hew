#!/usr/bin/env python3
"""Behavioural checks for checked encoding extern verification."""

import importlib.util
import unittest
from pathlib import Path

PATH = Path(__file__).resolve().parents[1] / "verify-extern-string-abi.py"
SPEC = importlib.util.spec_from_file_location("extern_string_abi", PATH)
assert SPEC and SPEC.loader
VERIFIER = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(VERIFIER)


class CheckedEncodingAbi(unittest.TestCase):
    def check(self, symbol, params, result, rust_params, rust_result):
        return VERIFIER.check_signatures(
            {symbol: ("std/encoding/example.hew", 1, params, result)},
            {symbol + "_checked": ("provider.rs", rust_params, rust_result)},
        )

    def test_managed_constructor_and_string_result(self):
        self.assertFalse(
            self.check(
                "hew_data_from_string",
                ["string"],
                "Value",
                ["*const HewString", "*const HewValueLayout", "*mut i32"],
                "*mut HewDataValue",
            )
        )
        self.assertFalse(
            self.check(
                "hew_data_stringify",
                ["Value", "i32"],
                "string",
                ["*const HewDataValue", "i32", "*const HewValueLayout", "*mut i32"],
                "*mut HewString",
            )
        )

    def test_in_place_mutation(self):
        self.assertFalse(
            self.check(
                "hew_data_object_set",
                ["Value", "string", "Value"],
                "",
                [
                    "*mut HewDataValue",
                    "*const HewString",
                    "*mut HewDataValue",
                    "*mut i32",
                ],
                "",
            )
        )

    def test_refuses_invalid_publication_slots_and_carriers(self):
        for params, result in [
            (["*const HewString"], "*mut HewDataValue"),
            (
                ["*const HewString", "*mut HewValueLayout", "*mut i32"],
                "*mut HewDataValue",
            ),
            (
                ["*const HewString", "*const HewValueLayout", "*const i32"],
                "*mut HewDataValue",
            ),
            (
                ["*const c_char", "*const HewValueLayout", "*mut i32"],
                "*mut HewDataValue",
            ),
            (["*const HewString", "*const HewValueLayout", "*mut i32"], "i64"),
        ]:
            with self.subTest(params=params, result=result):
                self.assertTrue(
                    self.check(
                        "hew_data_from_string", ["string"], "Value", params, result
                    )
                )

    def test_raw_export_cannot_substitute_for_missing_checked_export(self):
        failures = VERIFIER.check_signatures(
            {
                "hew_data_from_string": (
                    "std/encoding/value.hew",
                    1,
                    ["string"],
                    "Value",
                )
            },
            {
                "hew_data_from_string": (
                    "raw.rs",
                    ["*const HewString"],
                    "*mut HewDataValue",
                )
            },
        )
        self.assertIn("hew_data_from_string_checked", str(failures))

    def test_suspending_operation_is_checked_at_its_submission(self):
        declaration = {"hew_send": ("send.hew", 1, ["Conn", "string"], "string")}
        submissions = {"hew_send": "hew_async_send"}

        def definition(text):
            return {
                "hew_async_send": (
                    "send.rs",
                    ["*const HewConn", text, "*const HewWaker"],
                    "*const HewAsyncIo",
                )
            }

        self.assertEqual(
            VERIFIER.check_signatures(
                declaration, definition("*const HewString"), submissions
            ),
            {},
        )
        self.assertIn(
            "param1 is *const c_char",
            str(
                VERIFIER.check_signatures(
                    declaration, definition("*const c_char"), submissions
                )
            ),
        )

    def test_in_place_mutation_requires_void_result(self):
        self.assertTrue(
            self.check(
                "hew_data_object_set",
                ["Value", "string", "Value"],
                "",
                [
                    "*mut HewDataValue",
                    "*const HewString",
                    "*mut HewDataValue",
                    "*mut i32",
                ],
                "*mut HewDataValue",
            )
        )


if __name__ == "__main__":
    unittest.main()
