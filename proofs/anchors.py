"""The source sites the proofs' mutation runners apply their defects to."""

from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def parse(parser, sites):
    """Parse a mutation runner's arguments once every anchor is sound.

    `sites` lists (defect, source path, anchor text). A refactor that moves or
    copies a site leaves its defect nowhere to go, so each anchor must occur
    exactly once. `--anchors-only` stops after this check.
    """
    parser.add_argument(
        "--anchors-only",
        action="store_true",
        help="check that every anchor matches exactly once, and run no proof",
    )
    selected = parser.parse_args()
    stale = []
    for defect, path, anchor in sites:
        shown = path.relative_to(ROOT)
        if not path.is_file():
            stale.append(f"{defect}: {shown} does not exist")
        elif (matches := path.read_text().count(anchor)) != 1:
            stale.append(f"{defect}: {matches} matches in {shown} for {anchor!r}")
    if stale:
        raise SystemExit(
            "\n".join(
                [
                    f"{len(stale)} of {len(sites)} mutation anchors do not match "
                    "exactly once; re-anchor each to the code that now holds its rule:"
                ]
                + stale
            )
        )
    if selected.anchors_only:
        print(f"All {len(sites)} mutation anchors match exactly once")
        raise SystemExit
    return selected
