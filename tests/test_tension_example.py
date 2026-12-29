# Copyright (C) 2023 - 2026 Synopsys, Inc. and ANSYS, Inc. All rights reserved.
# SPDX-License-Identifier: MIT

import importlib.util
import os
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from ansys.dyna.core import Deck


EXAMPLE_DIR = Path(__file__).resolve().parents[1] / "examples" / "Tension_Test"
spec = importlib.util.spec_from_file_location("tension_example", EXAMPLE_DIR / "plot_tension_test.py")
example = importlib.util.module_from_spec(spec)
spec.loader.exec_module(example)


def test_tension_deck_and_reusable_mesh(tmp_path):
    example.write_input_files(tmp_path)
    assert (tmp_path / example.MESH_NAME).read_bytes() == (
        EXAMPLE_DIR / "data" / example.MESH_NAME
    ).read_bytes()

    deck = Deck()
    deck.import_file(str(tmp_path / example.INPUT_NAME))
    deck = deck.expand(cwd=str(tmp_path), strict=True)
    nodes = next(deck.get_kwds_by_type("NODE")).nodes.set_index("nid")
    elements = next(deck.get_kwds_by_type("ELEMENT")).elements
    assert len(nodes) == 44
    assert len(elements) == 10
    assert nodes["x"].min() == 0
    assert nodes["x"].max() == 10
    for _, element in elements.iterrows():
        points = nodes.loc[[element[f"n{i}"] for i in range(1, 9)], ["x", "y", "z"]].to_numpy()
        assert np.linalg.det(np.array([points[1] - points[0], points[3] - points[0], points[4] - points[0]])) > 0

    loads = list(deck.get_kwds_by_type("LOAD"))
    assert {load.nid.iloc[0] for load in loads} == {41, 42, 43, 44}
    assert all(load.dof.iloc[0] == 1 and load.lcid.iloc[0] == 1 for load in loads)
    curve = next(deck.get_kwds_by_type("DEFINE")).curves
    assert curve["o1"].tolist() == [0, 52.5, 52.5]
    assert curve["a1"].tolist() == [0, 1e-4, 1.5e-4]
    supports = next(deck.get_kwds_by_type("BOUNDARY")).nodes.set_index("nid")
    assert supports["dofx"].tolist() == [1, 1, 1, 1]
    assert supports["dofy"].tolist() == [1, 0, 0, 0]
    assert supports["dofz"].tolist() == [1, 1, 0, 0]


def test_displacement_history_uses_time_ids(monkeypatch, tmp_path):
    class Field:
        def __init__(self, value):
            self.value = value

        def get_entity_data_by_id(self, node_id):
            assert node_id == 41
            return np.array([[self.value, 0, 0]])

    class Fields(list):
        def get_label_space(self, index):
            return {"time": [2, 1][index]}

    class Result:
        def on_time_scoping(self, value):
            assert value == -1
            return self

        def on_mesh_scoping(self, value):
            assert value == [41]
            return self

        def eval(self):
            return Fields([Field(0.01), Field(0.0)])

    class Sources:
        def set_result_file_path(self, path, key):
            assert path == str(tmp_path / "d3plot")
            assert key == "d3plot"

    frequencies = SimpleNamespace(scoping=SimpleNamespace(ids=[1, 2]), data=[0.0, 1e-4])
    model = SimpleNamespace(
        metadata=SimpleNamespace(time_freq_support=SimpleNamespace(time_frequencies=frequencies)),
        results=SimpleNamespace(displacement=Result()),
    )
    monkeypatch.setattr(example.dpf, "DataSources", Sources)
    monkeypatch.setattr(example.dpf, "Model", lambda sources: model)

    times, displacement = example.displacement_history(tmp_path / "d3plot")
    assert times == [0.0, 1e-4]
    assert displacement == [0.0, 0.01]


def test_main_checks_solver_outputs_and_restores_directory(monkeypatch, tmp_path):
    monkeypatch.setattr(example.tempfile, "mkdtemp", lambda **kwargs: str(tmp_path))
    original_directory = Path.cwd()

    def run(input_file, working_directory):
        assert input_file == example.INPUT_NAME
        assert Path(working_directory) == tmp_path
        assert (tmp_path / input_file).is_file()
        os.chdir(tmp_path)
        (tmp_path / "d3plot").touch()

    monkeypatch.setattr(example, "run_dyna", run)
    with pytest.raises(FileNotFoundError, match="nodout"):
        example.main()
    assert Path.cwd() == original_directory


def test_main_plots_solver_results(monkeypatch, tmp_path):
    monkeypatch.setattr(example.tempfile, "mkdtemp", lambda **kwargs: str(tmp_path))

    def run(input_file, working_directory):
        (tmp_path / "d3plot").touch()
        (tmp_path / "nodout").touch()

    monkeypatch.setattr(example, "run_dyna", run)
    monkeypatch.setattr(example, "displacement_history", lambda path: ([0.0, 1e-4], [0.0, 0.01]))
    monkeypatch.setattr(example.plt, "show", lambda: None)
    try:
        example.main()
        assert example.plt.gca().lines[0].get_ydata().tolist() == [0.0, 0.01]
    finally:
        example.plt.close("all")
