from dataclasses import dataclass
from typing import Callable

# A "facet" is a part of an AOC puzzle that has its own answer. These include
# the two (or, on the last puzzle of the year, just one) main parts, as well as
# any test cases given in the puzzle text, found elsewhere, or that I came up
# with myself. A facet can be run on any input. Facets are identified by
# strings. The first main part of each puzzle has the name 'p1', and the second 
# main part, for puzzles that have it, has the name 'p2'.

HasFacetImpl = Callable[[int, int, str], bool]
"""A callable that takes a year, a day and the name of a facet, and returns a 
Boolean indicating whether the puzzle on that year and day has a facet with 
that name."""

RunFacetImpl = Callable[[int, int, str, str], str]
"""A callable that takes a year, a day, the name of a facet, and the content of
an input, and returns the answer obtained by running the facet's code on the
input, for the puzzle on the given year and day."""

TestDefs = list[tuple[str, str, list[tuple[str, str]]]]
"""A list of 3-tuples, where each item corresponds to a test input. The first
item is the name of the input, the second item is the content of the input, and
the third item is a list of 2-tuples, where each item corresponds to a facet.
Within each of these 2-tuples, the first item is the name of the facet, and the
second item is the expected answer for that facet and input."""

TestDefsImpl = Callable[[int, int], TestDefs]
"""A callable that takes a year and a day and returns the TestDefs for the
puzzle on that year and day."""

@dataclass
class Method:
    has_facet: HasFacetImpl
    run_facet: RunFacetImpl
    test_defs: TestDefsImpl = lambda year, day: []

    def run_part(self, year: int, day: int, part: int, ip: str) -> str:
        return self.run_facet(year, day, f'p{part}', ip)

methods = {}

def register(
    name: str,
    has_facet: HasFacetImpl,
    run_facet: RunFacetImpl,
    test_defs: TestDefsImpl=lambda year, day: []
):
    methods[name] = Method(has_facet, run_facet, test_defs)