"""Reject known placeholders without assuming all future packages have one owner."""
from pathlib import Path
import re
import sys


def validate(root):
    for desc in sorted(root.glob("scw*/DESCRIPTION")):
        terms = desc.read_text()
        lic = desc.parent / "LICENSE"
        if "MIT + file LICENSE" in terms and not lic.is_file():
            raise ValueError(f"Missing {lic}")
        if lic.is_file():
            terms += "\n" + lic.read_text()
        if re.search(
            r"Pilot (Reviewer|Authors)|@example[.](org|invalid|com|net)", terms, re.I
        ):
            raise ValueError(
                f"Placeholder author, copyright or contact in {desc.parent}"
            )


if __name__ == "__main__":
    validate(Path(sys.argv[1]))
