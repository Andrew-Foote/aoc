from contextlib import chdir
from dataclasses import dataclass
import functools as ft
import json
import os
from pathlib import Path
import subprocess
import methodlib

class CompileError(Exception):
    pass

@ft.cache
def project_path() -> Path:
    return Path(f'solutions/c')

@dataclass(frozen=True)
class HasFacetMode:
    facet: str

@dataclass(frozen=True)
class RunFacetMode:
    facet: str
    ip: str

@dataclass(frozen=True)
class TestDefsMode:
    pass

Mode = HasFacetMode | RunFacetMode | TestDefsMode

def _run(year: int, day: int, mode: Mode) -> str:
    args: tuple[str, ...]
    ip: str | None

    match mode:
        case HasFacetMode(facet):
            args = 'has_facet', facet
            ip = None
        case RunFacetMode(facet, ip):
            args = 'run_facet', facet
        case TestDefsMode():
            args = 'test_defs',
            ip = None

    with chdir(project_path()):
        try:
            subprocess.run([
                'gcc', f'y{year}/d{day}.c', 
                '-o', f'y{year}/d{day}.o', 
                '-Wall', '-Wextra', '-Wpedantic',
                '-I', 'lib'
            ]).check_returncode()
        except subprocess.CalledProcessError:
            raise CompileError from None

        try:
            return subprocess.check_output(
                [f'y{year}/d{day}.o', *args], encoding='utf-8', input=ip
            )
        except subprocess.CalledProcessError as e:
            if e.output is not None:
                e.add_note(e.output)

            raise

def has_facet(year: int, day: int, facet: str) -> bool:
    output = _run(year, day, HasFacetMode(facet))

    match output:
        case 'y':
            return True
        case 'n':
            return False
        case _:
            raise RuntimeError(
                f"expected 'y' or 'n' as 'has_facet' output, got '{output}'"
            )

def run_facet(year: int, day: int, facet: str, ip: str) -> str:
    return _run(year, day, RunFacetMode(facet, ip))

def test_defs(year: int, day: int) -> methodlib.TestDefs:
    output = _run(year, day, TestDefsMode())
    decoded = json.loads(output)
    result: methodlib.TestDefs = []

    for name, ip, facets in decoded:
        result.append((name, ip, [
            (facet[0], facet[1]) for facet in facets
        ]))

    return result

methodlib.register('c', has_facet, run_facet, test_defs)