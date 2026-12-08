"""Eligibility of classification targets in the Open Specy v1 reference workflow."""

import re
import unicodedata
from functools import lru_cache


_UNRESOLVED = frozenset({
    "", "na", "n a", "nan", "nat", "none", "null", "missing", "unknown",
    "unidentified", "unspecified", "unlabeled", "unlabelled", "undetermined",
    "unresolved", "unassigned", "unclassified", "unmapped", "generic",
    "misc", "miscellaneous", "not available", "not applicable", "not specified",
    "not identified", "not assigned", "not classified", "not determined",
    "material", "materials", "plastic", "plastics", "polymer", "polymers",
    "nonplastic", "nonplastics", "non plastic", "non plastics", "not plastic",
})


@lru_cache(maxsize=2048)
def _reason(text):
    text = unicodedata.normalize("NFKC", text).casefold()
    text = re.sub(r"\bn\s*/\s*a\b", "na", text)
    for alternative in re.split(r"[|;/]|\bor\b", text):
        words = re.findall(r"[^\W_]+", alternative, flags=re.UNICODE)
        if "other" in words or "others" in words:
            return "Catch-all material class"
        if " ".join(words) in _UNRESOLVED or any(
            word in {"unknown", "unidentified", "unclassified", "miscellaneous", "unspecified"}
            for word in words
        ):
            return "Missing or nonspecific material class"
    return ""


def class_exclusion_reason(value):
    """Return the reason to exclude a target or multi-answer truth rubric, else ''.

    Run on the independently assigned class, after documented source corrections.
    Material type (e.g. plastic) and method abstentions are separate fields.
    A named target must also belong to the source's reviewed label vocabulary.
    """
    return _reason("" if value is None else str(value))


def is_specific_class(value):
    return not class_exclusion_reason(value)
