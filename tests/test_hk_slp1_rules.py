"""Static HK→SLP1 rule checks. Does not execute VBScript or EmEditor."""

import re
import unittest
from pathlib import Path

MACROS = Path(__file__).resolve().parents[1] / "EmEditor Macros" / "TransConverters"
FORWARD = (MACROS / "HK_SLP1.vbee").read_text(encoding="utf-8-sig")
REVERSE = (MACROS / "SLP1_HK.vbee").read_text(encoding="utf-8-sig")
TOKENS = [
    ("gh", "G"), ("G", "N"), ("N", "R"), ("jh", "J"), ("J", "Y"),
    ("th", "T"), ("T", "w"), ("dh", "D"), ("D", "q"), ("z", "S"),
    ("S", "z"), ("kh", "K"), ("RR", "F"), ("ph", "P"), ("bh", "B"),
]


def apply_literal_rules(source, text):
    """Model the old case-sensitive literal statements (and unchanged inverse)."""
    for line in source.splitlines():
        line = line.strip()
        if not line or line.startswith("'"):
            continue
        match = re.fullmatch(
            r'document\.selection\.Replace\s*"([^"]+)"\s*,\s*"([^"]+)"\s*,\s*(.+)',
            line,
        )
        if not match:
            raise AssertionError(f"Not a literal Replace statement: {line}")
        before, after, flags = match.groups()
        if not {"eeReplaceAll", "eeFindReplaceCase"} <= set(flags.split(" Or ")):
            raise AssertionError(f"Not a case-sensitive replace-all: {line}")
        text = text.replace(before, after)
    return text


def one_pass_spec(source):
    logical = re.sub(r" _\n[ \t]*", " ", source)

    def vb_string(name):
        match = re.search(
            rf'^{name} = ("[^"\n]*"(?: & "[^"\n]*")*)$', logical, re.M
        )
        if not match:
            raise AssertionError(f"Missing literal {name} in VBScript")
        return "".join(re.findall(r'"([^"]*)"', match[1]))

    expression = re.fullmatch(
        r"\\J \(\{(.*)\}\)\['\\0'\]", vb_string("replacement")
    )
    if not expression:
        raise AssertionError("Expected a literal lookup by the original regex match")
    mapping = {}
    for pair in expression[1].split(","):
        entry = re.fullmatch(r"(?:([A-Za-z]+)|'([ḷ])'):'([A-Za-z|])'", pair)
        if not entry:
            raise AssertionError(f"Not a literal replacement pair: {pair}")
        key = entry[1] or entry[2]
        if key in mapping:
            raise AssertionError(f"Repeated pattern key: {key}")
        mapping[key] = entry[3]
    return re.compile(vb_string("pattern")), mapping


def convert(text):
    if not re.search(r"^pattern =", FORWARD, re.M):
        return apply_literal_rules(FORWARD, text)
    pattern, mapping = one_pass_spec(FORWARD)
    return pattern.sub(lambda match: mapping[match[0]], text)


class HarvardKyotoRulesTest(unittest.TestCase):
    def test_fifteen_synthetic_tokens_against_inverse(self):
        for token, expected in TOKENS:
            with self.subTest(token=token):
                converted = convert(token)
                self.assertEqual(converted, expected)
                self.assertEqual(apply_literal_rules(REVERSE, converted), token)

    def test_longer_prefixes_and_legacy_lateral(self):
        source = "lRR lR RRR R Th T Dh D ḷ"
        converted = convert(source)
        self.assertEqual(converted, "X x Ff f W w Q q |")
        self.assertEqual(apply_literal_rules(REVERSE, converted), source)

    def test_unmatched_symbols_and_whitespace_are_unchanged(self):
        self.assertEqual(convert(" [kh]\t# Ω\r\n123🙂\u00a0?! "), " [K]\t# Ω\r\n123🙂\u00a0?! ")
        self.assertEqual(convert(""), "")

    def test_single_case_sensitive_host_call_uses_the_source_lookup(self):
        self.assertEqual(FORWARD.count("document.selection.Replace"), 1)
        self.assertIn(
            "document.selection.Replace(pattern, replacement, "
            "eeFindReplaceCase Or eeFindReplaceRegExp Or eeReplaceAll)",
            FORWARD,
        )
        pattern, mapping = one_pass_spec(FORWARD)
        self.assertEqual(len(mapping), 24)
        for token, encoded in mapping.items():
            with self.subTest(token=token):
                self.assertIsNotNone(pattern.fullmatch(token))
                self.assertEqual(apply_literal_rules(REVERSE, encoded), token)


if __name__ == "__main__":
    unittest.main()
