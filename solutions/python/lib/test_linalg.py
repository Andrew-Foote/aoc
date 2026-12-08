from fractions import Fraction
from solutions.python.lib.linalg import Matrix, Vector
from hypothesis import example, given
from hypothesis import strategies as st

def test_from_rows_and_cols() -> None:
    m1 = Matrix.from_rows([[1, 2, 3], [4, 5, 6]])
    m2 = Matrix.from_cols([[1, 4], [2, 5], [3, 6]])
    assert m1 == m2

def test_str() -> None:
    m1 = Matrix.from_rows([[1, 2, 3], [4, 5, Fraction(6, 7)]])
    assert str(m1) == '[[1, 2, 3], [4, 5, 6/7]]'

def test_from_func() -> None:
    m2 = Matrix.from_func(2, 3, lambda i, j: i + j)
    m1 = Matrix.from_rows([[0, 1, 2], [1, 2, 3]])
    assert m1 == m2

def test_identity() -> None:
    m1 = Matrix.identity(3)
    m2 = Matrix.from_cols([[1, 0, 0], [0, 1, 0], [0, 0, 1]])
    assert m1 == m2

def test_row_setitem() -> None:
    m = Matrix.from_rows([[1, 2, 3], [4, 5, 6]])
    m.rows[0] = [10, 20, 30]
    assert list(m.rows) == [[10, 20, 30], [4, 5, 6]]

def test_col_setitem() -> None:
    m = Matrix.from_rows([[1, 2, 3], [4, 5, 6]])
    m.cols[1] = [20, 50]
    assert list(m.rows) == [[1, 20, 3], [4, 50, 6]]

def test_getitem() -> None:
    m = Matrix.from_rows([[1, 2, 3], [4, 5, 6]])
    entries = (m[0, 0], m[1, 0], m[1, 2])
    assert entries == (1, 4, 6)
    assert all(isinstance(entry, Fraction) for entry in entries)

def test_setitem() -> None:
    m = Matrix.from_rows([[1, 2, 3], [4, 5, 6]])
    m[1, 1] = 999
    a = m[1, 1]
    assert a == 999
    assert isinstance(a, Fraction)


def test_row_slice() -> None:
    m = Matrix([[1, 2, 3], [4, 5, 6]])
    assert m[0, :] == Vector([1, 2, 3])
    assert m[1, :] == Vector([4, 5, 6])

def test_col_slice() -> None:
    m = Matrix([[1, 2, 3], [4, 5, 6]])
    assert m[:, 0] == Vector([1, 4])
    assert m[:, 1] == Vector([2, 5])
    assert m[:, 2] == Vector([3, 6])

@example([0, 0, 0, 1])
@given(st.lists(st.integers(), min_size=4, max_size=4))
def test_row_echelon_form(entries) -> None:
    m = Matrix.from_rows([entries[:2], entries[2:]])
    m.put_in_row_echelon_form()
    pivots = [m.pivot_index(i) for i in range(m.height)]
    assert all(i < j or i == j == 2 for i, j in zip(pivots, pivots[1:])), str(m)