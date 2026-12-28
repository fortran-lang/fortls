import os
from pathlib import PureWindowsPath
from types import SimpleNamespace
from urllib.parse import urlsplit

import pytest

from fortls import jsonrpc


class LexicalWindowsPath(PureWindowsPath):
    # The Windows path flavour does the parsing. Do not attempt to reach a share.
    def resolve(self):
        return self


@pytest.fixture
def windows(monkeypatch):
    monkeypatch.setattr(jsonrpc, "os", SimpleNamespace(name="nt"))
    monkeypatch.setattr(jsonrpc, "Path", LexicalWindowsPath)


CASES = [
    (r"\\buildhost\proj\main.f90", "file://buildhost/proj/main.f90"),
    (r"\\buildhost\proj\a b#%.f90", "file://buildhost/proj/a%20b%23%25.f90"),
    (r"\\BuildHost\proj\café.f90", "file://BuildHost/proj/caf%C3%A9.f90"),
    (r"\\buildhost\proj\a%20b.f90", "file://buildhost/proj/a%2520b.f90"),
]


@pytest.mark.parametrize("path,uri", CASES)
def test_server_name_is_uri_authority(windows, path, uri):
    actual = jsonrpc.path_to_uri(path)
    assert actual == uri
    assert urlsplit(actual).netloc.lower() == "buildhost"


@pytest.mark.parametrize("path,uri", CASES)
def test_unc_path_from_client(windows, path, uri):
    assert jsonrpc.path_from_uri(uri) == path


def test_local_drive_uri_is_unchanged(windows):
    path = r"C:\fortran src\main.f90"
    uri = "file:///C%3A/fortran%20src/main.f90"
    assert jsonrpc.path_to_uri(path) == uri
    assert jsonrpc.path_from_uri(uri) == path


def test_legacy_five_slashes_still_readable(windows):
    assert jsonrpc.path_from_uri("file://///buildhost/proj/main.f90") == CASES[0][0]


def test_native_uri_roundtrip(tmp_path):
    path = tmp_path / "a b#%.f90"
    uri = jsonrpc.path_to_uri(str(path))
    if os.name != "nt":
        assert uri == path.as_uri()
    assert jsonrpc.path_from_uri(uri) == str(path.resolve())
