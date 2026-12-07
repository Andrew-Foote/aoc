from solutions.python.lib.utils import cycle_info_floyd
from hypothesis import given
from hypothesis import strategies as st

@st.composite
def lists_with_indices(draw):
	n1 = draw(st.lists(st.integers(), unique=True, min_size=2))
	n2 = draw(st.integers(min_value=0, max_value=len(n1) - 1))
	return (n1, n2)

@given(lists_with_indices())
def test_cycle_info_floyd(value) -> None:
	elems, boundary = value
	initial_seg = elems[:boundary]
	cyclic_seg = elems[boundary:]
	x0 = elems[0]
	fmap = {x: y for x, y in zip(elems, elems[1:])}
	fmap[elems[-1]] = cyclic_seg[0]

	assert cycle_info_floyd(x0, lambda x: fmap[x]) == (
		boundary, len(cyclic_seg)
	)
