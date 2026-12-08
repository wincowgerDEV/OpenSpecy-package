"""Regression checks for named classes in supervised reference workflows."""
import csv
from pathlib import Path
import sys
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO))
from workflows.strict_material_classes import is_specific_class


class NamedMaterials(unittest.TestCase):
    def test_catchall_alternatives_are_ineligible(self):
        for value in (None, "", "N/A", "Unidentified", "Other_Class", "ＯＴＨＥＲ",
                      "Other plastics", "other-materials", "(mineral)|(other material)",
                      "(other plastic)|(polyethylene)"):
            with self.subTest(label=value):
                self.assertFalse(is_specific_class(value))

    def test_named_classes_remain_eligible(self):
        for value in ("polyethers", "polythioethers", "polysiloxanes", "organic matter",
                      "mineral", "(polyesters)|(polyethers)", "poly(ethylene oxide)"):
            with self.subTest(label=value):
                self.assertTrue(is_specific_class(value))

    def test_reviewed_hierarchy(self):
        path = REPO / "workflows/data/material_group_reference.csv"
        with path.open(encoding="utf-8-sig", newline="") as source:
            for group in csv.DictReader(source):
                with self.subTest(label=group["material_class"]):
                    self.assertEqual(is_specific_class(group["material_class"]),
                                     group["material_group"] != "generic")


if __name__ == "__main__":
    unittest.main()
