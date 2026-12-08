from abc import ABC, abstractmethod
from collections import deque
from collections.abc import Callable, Generator, Iterable, MutableSequence
from dataclasses import dataclass
from fractions import Fraction
from typing import overload, Self

def _normalize_slice(s: slice | int, limit: int) -> slice:
    if isinstance(s, int):
        start = s
        stop = s + 1
        step = 1
    else:
        step = 1 if s.step is None else s.step
        backwards = step < 0

        start = (limit if backwards else 0) if s.start is None else s.start
        stop = (0 if backwards else limit) if s.stop is None else s.stop

    return slice(start, stop, step)

Fractionable = int | Fraction

@dataclass
class Vector:
    components: list[Fraction]

    @property
    def dim(self) -> int:
        return len(self.components)

    def __iter__(self) -> Generator[Fraction]:
        yield from self.components

class RowsOrCols(MutableSequence, ABC):
    matrix: 'Matrix'

    def __init__(self, matrix: 'Matrix') -> None:
        self.matrix = matrix

    @abstractmethod
    def __len__(self) -> int:
        ...

    @abstractmethod
    def _base_getitem(self, i: int) -> list[Fraction]:
        ...

    @abstractmethod
    def _base_setitem(self, i: int, entries: list[Fraction]) -> None:
        ...

    @abstractmethod
    def _base_delitem(self, i: int) -> None:
        ...

    @abstractmethod
    def insert(self, i: int, entries: list[Fraction]) -> None:
        ...

    @overload
    def __getitem__(self, i: int) -> list[Fraction]:
        ...

    @overload
    def __getitem__(self, i: slice) -> list[list[Fraction]]:
        ...

    def __getitem__(self, i):
        dim = int(isinstance(i, slice))
        i = _normalize_slice(i, len(self))
        result = [self._base_getitem(j) for j in range(i.start, i.stop, i.step)]
        if not dim: result = result[0]
        return result
    
    @overload
    def __setitem__(self, i: int, entries: list[Fraction]) -> None:
        ...

    @overload
    def __setitem__(self, i: slice, entries: Iterable[list[Fraction]]) -> None:
        ...

    def __setitem__(self, i, entries):
        dim = int(isinstance(i, slice))
        if not dim: entries = [entries]
        i = _normalize_slice(i, len(self))

        for j, entry in zip(range(i.start, i.stop, i.step), entries):
            self._base_setitem(j, entry)
    
    def __iter__(self) -> Generator[list[Fraction]]:
        for i in range(len(self)):
            yield self[i]

    def __delitem__(self, i: int | slice) -> None:
        n = len(self)
        i = _normalize_slice(i, n)
        js = range(n) if i.step < 0 else range(n + 1, 0, -1)

        for j in js:
            self._base_delitem(j)

class Rows(RowsOrCols):
    def __len__(self):
        return self.matrix.height

    def _base_getitem(self, i):
        return self.matrix._rows[i]
    
    def _base_setitem(self, i, row):
        self.matrix._rows[i] = row

    def _base_delitem(self, i):
        del self.matrix._rows[i]

    def insert(self, i, row):
        self.matrix._rows.insert(i, row)

class Cols(RowsOrCols):
    def __len__(self):
        return self.matrix.width

    def _base_getitem(self, j):
        return [self.matrix._rows[i][j] for i in range(self.matrix.height)]

    def _base_setitem(self, j, col):
        m = self.matrix.height

        if len(col) != m:
            raise ValueError(f'expected column of length {m}')

        for i in range(m):
            self.matrix._rows[i][j] = col[i]

    def _base_delitem(self, j):
        for i in range(self.matrix.height):
            del self.matrix._rows[i][j]

    def insert(self, j, col):
        m = self.matrix.height

        if len(col) != m:
            raise ValueError(f'expected column of length {m}')

        for i in range(m):
            self.matrix._rows[i].insert(j, col[i])

@dataclass
class Matrix:
    _rows: list[list[Fraction]]

    def __post_init__(self):
        rows = self._rows

        if not rows:
            raise ValueError('a matrix must have at least one row')

        if not rows[0]:
            raise ValueError('a matrix must have at least one column')

        ncols = len(rows[0])

        for i, row in enumerate(rows[1:]):
            if (rowlen := len(row)) != ncols:
                raise ValueError(
                    f'row {i + 1} has length {rowlen}, but row 1 has length'
                    f' {ncols}'
                )

    def __str__(self) -> str:
        return ''.join((
            '[', ', '.join(''.join((
                '[', ', '.join(str(a) for a in row), ']'
            )) for row in self.rows), ']'
        ))

    @classmethod
    def from_rows(cls, rows: Iterable[Iterable[Fractionable]]) -> Self:
        return cls([[Fraction(a) for a in row] for row in rows])

    @classmethod
    def from_cols(cls, cols: Iterable[Iterable[Fractionable]]) -> Self:
        return cls.from_rows(zip(*cols))
    
    @classmethod
    def from_func(
        cls, m: int, n: int, f: Callable[[int, int], Fractionable]
    ) -> Self:
        
        return cls.from_rows(((f(i, j) for j in range(n)) for i in range(m)))

    @classmethod
    def identity(cls, n: int) -> Self:
        return cls.from_func(n, n, lambda i, j: i == j)

    @property
    def width(self) -> int:
        return len(self._rows[0])

    @property
    def height(self) -> int:
        return len(self._rows)

    def dims(self) -> tuple[int, int]:
        return (self.height, self.width)

    @property
    def rows(self) -> 'Rows': 
        return Rows(self)

    @rows.setter
    def rows(self, value: list[Fractionable]) -> None:
        self.rows[:] = [[Fraction(a) for a in row] for row in value]

    @property
    def cols(self) -> 'Cols':
        return Cols(self)
    
    @cols.setter
    def cols(self, value: list[Fractionable]) -> None:
        self.cols[:] = [[Fraction(a) for a in col] for col in value]

    @overload
    def __getitem__(self, indices: tuple[int, int]) -> Fraction:
        ...

    @overload
    def __getitem__(self, indices: tuple[int, slice]) -> Vector:
        ...

    @overload
    def __getitem__(self, indices: tuple[slice, int]) -> Vector:
        ...

    @overload
    def __getitem__(self, indices: tuple[slice, slice]) -> Self:
        ...

    def __getitem__(self, indices):
        i, j = indices
        rowdim = 1 if isinstance(i, slice) else 0
        coldim = 1 if isinstance(j, slice) else 0
        i = _normalize_slice(i, self.height)
        j = _normalize_slice(j, self.width)

        submatrix = self.__class__([
            [self._rows[i1][j1] for j1 in range(j.start, j.stop, j.step)]
            for i1 in range(i.start, i.stop, i.step)
        ])

        match (rowdim, coldim):
            case (0, 0):
                return submatrix._rows[0][0]
            case (0, 1):
                return Vector(submatrix.rows[0])
            case (1, 0):
                return Vector(submatrix.cols[0])
            case (1, 1):
                return submatrix
            case _:
                assert False

    @overload
    def __setitem__(
        self, indices: tuple[int, int], value: Fractionable
    ) -> None: ...

    @overload
    def __setitem__(self, indices: tuple[int, slice], value: Vector) -> None:
        ...

    @overload
    def __setitem__(self, indices: tuple[slice, int], value: Vector) -> None:
        ...

    @overload
    def __setitem__(self, indices: tuple[slice, slice], value: Self) -> None:
        ...

    def __setitem__(self, indices, value):
        i, j = indices
        rowdim = 1 if isinstance(i, slice) else 0
        coldim = 1 if isinstance(j, slice) else 0
        i = _normalize_slice(i, self.height)
        j = _normalize_slice(j, self.width)

        match (rowdim, coldim):
            case (0, 0):
                new_submatrix = self.__class__([[Fraction(value)]])
            case (0, 1):
                new_submatrix = self.__class__([[a] for a in value.components])
            case (1, 0):
                new_submatrix = self.__class__([[value.components]])
            case (1, 1):
                new_submatrix = value
            case _:
                assert False

        for i0, i1 in enumerate(range(i.start, i.stop, i.step)):
            for j0, j1 in enumerate(range(j.start, j.stop, j.step)):
                self.rows[i1][j1] = new_submatrix._rows[i0][j0]

    def __add__(self, other: Self) -> Self:
        return self.__class__.from_func(
            self.height, self.width, lambda i, j: self[i, j] + other[i, j]
        )

    def __rmul__(self, other: Fractionable) -> Self:
        return self.__class__.from_func(
            self.height, self.width, lambda i, j: Fraction(other) * self[i, j]
        )

    def __neg__(self) -> Self:
        return (-1) * self

    def __truediv__(self, other: Fractionable) -> Self:
        return (Fraction(1) / other) * self

    def __matmul__(self, other: Self) -> Self:
        return self.__class__.from_func(
            self.height, other.width, lambda i, j: dot(self[i, :], self[:, j])
        )
    
    def pivot_index(self, i: int) -> int:
        """Returns the column index of the first nonzero entry in the i'th row.
        """
        for j, v in enumerate(self[i, :]):
            if v != 0:
                return j

        return self.width

    def do_type_1_row_op(self, i1: int, i2: int) -> None:
        self.rows[i1], self.rows[i2] = self.rows[i2], self.rows[i1]

    def do_type_2_row_op(self, i: int, scalar: Fraction) -> None:
        if not scalar:
            raise ValueError(
                'in a type 2 row operation the scalar must be nonzero'
            )

        for j in range(self.width):
            self[i, j] *= scalar

    def do_type_3_row_op(self, i1: int, i2: int, scalar: Fraction) -> None:
        for j in range(self.width):
            self[i1, j] += scalar * self[i2, j]

    def put_in_row_echelon_form(self) -> None:
        # eliminate any pairs of rows with the same pivot index
        zero_rows: deque[int] = deque()
        nonzero_rows: deque[int] = deque()

        for i in range(self.height):
            j = self.pivot_index(i)

            if j == self.width:
                continue

            a = self[i, j]

            for i1 in range(i + 1, self.height):
                b = self[i1, j]
                self.do_type_3_row_op(i1, i, -(b / a))

        # rearrange the rows so that their pivot indices are strictly
        # increasing
        new_row_indices = sorted(
            range(self.height), key=lambda i: self.pivot_index(i)
        )

        self.rows = [self.rows[i] for i in new_row_indices]

def dot(u: Vector, v: Vector) -> Fraction:
    return sum((x * y for x, y in zip(u, v)), start=Fraction(0))