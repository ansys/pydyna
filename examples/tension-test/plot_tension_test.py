# Copyright (C) 2023 - 2026 Synopsys, Inc. and ANSYS, Inc. All rights reserved.
# SPDX-License-Identifier: MIT

"""
Elastic tension test
--------------------

This example creates a solid bar and pulls it in tension. It is inspired by the
tension exercises in the `LS-DYNA Knowledge Base
<https://lsdyna.synopsys.com/knowledge-base/simple-examples/intro-by-ai-tabiei/>`_.
The geometry, mesh, material, and loading below are an original, simplified
model, not the knowledge-base input deck.

The consistent units are millimeters, seconds, tonnes, and newtons. A 10 mm
long bar with a 1 mm square cross section is loaded to 210 N. For a Young's
modulus of 210,000 N/mm², the static extension is ``F L / (E A) = 0.01 mm``.
The explicit solution is dynamic, so it can oscillate around this estimate.

Running the complete example requires a supported LS-DYNA installation and
license. PyDyna's local solver runner supports Windows and Linux; alternatively
configure the LS-DYNA container described in the PyDyna documentation. Result
postprocessing also requires an Ansys DPF server capable of reading ``d3plot``.
"""

###############################################################################
# Build the mesh and loading
# ~~~~~~~~~~~~~~~~~~~~~~~~~~
# Ten fully integrated solid elements form the bar. The left face is fixed in
# the axial direction, with three additional transverse constraints preventing
# rigid-body motion. Equal nodal forces are applied to the four right-face
# nodes, increasing linearly to 210 N and then holding.
# A conservative timestep scale keeps the fully integrated elements stable.

from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
import logging
import os
from pathlib import Path
import subprocess
import tempfile

import ansys.dpf.core as dpf
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import pyvista as pv

from ansys.dyna.core import Deck, keywords as kwd
from ansys.dyna.core.lib.deck_plotter import get_polydata
from ansys.dyna.core.run import run_dyna

logger = logging.getLogger(__name__)

MESH_NAME = "tension_mesh.k"
INPUT_NAME = "tension.k"


def create_mesh() -> tuple[kwd.Node, kwd.ElementSolid]:
    """Create the 44 nodes and 10 hexahedral elements of the bar."""
    nodes = kwd.Node()
    nodes.nodes = pd.DataFrame(
        [
            {"nid": 4 * x + i + 1, "x": float(x), "y": y, "z": z}
            for x in range(11)
            for i, (y, z) in enumerate(((0.0, 0.0), (1.0, 0.0), (1.0, 1.0), (0.0, 1.0)))
        ]
    )
    elements = kwd.ElementSolid()
    elements.set_legacy_format()
    elements.elements = pd.DataFrame(
        [
            dict(
                zip(
                    ("eid", "pid", "n1", "n2", "n3", "n4", "n5", "n6", "n7", "n8"),
                    (i + 1, 1, n, n + 4, n + 5, n + 1, n + 3, n + 7, n + 6, n + 2),
                )
            )
            for i in range(10)
            for n in (4 * i + 1,)
        ]
    )
    return nodes, elements


def write_mesh(path: Path) -> None:
    """Write an LS-DYNA include file that can also be hosted as example data."""
    nodes, elements = create_mesh()
    path.write_text(f"{nodes.write()}\n{elements.write()}\n", encoding="utf-8")


def write_input_files(directory: Path) -> None:
    """Write the mesh and complete LS-DYNA input deck to an existing directory."""
    write_mesh(directory / MESH_NAME)

    supports = kwd.BoundarySpcNode()
    supports.nodes = pd.DataFrame(
        {
            "nid": [1, 2, 3, 4],
            "dofx": [1, 1, 1, 1],
            "dofy": [1, 0, 0, 0],
            "dofz": [1, 1, 0, 0],
        }
    )
    force = kwd.DefineCurve(lcid=1)
    force.curves = pd.DataFrame({"a1": [0.0, 1e-4, 1.5e-4], "o1": [0.0, 52.5, 52.5]})

    deck = Deck()
    deck.title = "Elastic bar under tension (mm, s, tonne, N)"
    deck.extend(
        [
            kwd.ControlTermination(endtim=1.5e-4),
            kwd.ControlTimestep(tssfac=0.5),
            kwd.DatabaseBinaryD3Plot(dt=5e-6),
            kwd.DatabaseNodout(dt=1e-6),
            kwd.DatabaseHistoryNode(id1=41),
            kwd.Part(heading="Elastic bar", pid=1, secid=1, mid=1),
            kwd.SectionSolid(secid=1, elform=2),
            kwd.MatElastic(mid=1, ro=7.85e-9, e=210000.0, pr=0.3),
            supports,
            force,
            *(kwd.LoadNodePoint(nid=nid, dof=1, lcid=1) for nid in (41, 42, 43, 44)),
            kwd.Include(filename=MESH_NAME),
        ]
    )
    deck.export_file(str(directory / INPUT_NAME))


###############################################################################
# View the model
# ~~~~~~~~~~~~~~
# The diagram shows the actual finite-element mesh, the axially restrained
# left-face nodes, and the four nodal forces pulling the right face along +x.
# Arrow lengths are illustrative, not proportional to displacement.


def plot_model(directory: Path) -> None:
    """Display the bar mesh, axial restraint, and applied loading."""
    deck = Deck()
    deck.import_file(str(directory / INPUT_NAME))
    mesh = get_polydata(deck, cwd=str(directory))
    nodes = next(deck.expand(cwd=str(directory)).get_kwds_by_type("NODE")).nodes
    supports = nodes.loc[nodes["x"] == 0.0, ["x", "y", "z"]].to_numpy()
    loaded_nodes = nodes.loc[nodes["x"] == 10.0, ["x", "y", "z"]].to_numpy()

    plotter = pv.Plotter(window_size=(1000, 500))
    plotter.add_mesh(mesh, color="lightsteelblue", show_edges=True)
    plotter.add_points(supports, color="darkorange", point_size=14, render_points_as_spheres=True)
    plotter.add_arrows(loaded_nodes, np.tile([1.5, 0.0, 0.0], (len(loaded_nodes), 1)), color="crimson")
    plotter.add_point_labels(
        [[0.0, 0.5, 1.4], [11.0, 0.5, 1.4]],
        ["Axial restraint", "210 N total (+x)"],
        font_size=16,
        show_points=False,
        always_visible=True,
    )
    plotter.add_text("Elastic tension test: 10 x 1 x 1 mm", font_size=14)
    plotter.add_axes()
    plotter.camera_position = [(17.0, -12.0, 9.0), (5.5, 0.5, 0.5), (0.0, 0.0, 1.0)]
    plotter.show()


###############################################################################
# Solve and inspect the results
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The generated ``tension_mesh.k`` is a standalone include dataset. It can be
# uploaded to an example-data repository if desired; the example regenerates
# it locally and does not require a download. The solver writes ``d3plot`` and
# ``nodout`` in the same directory. Open ``d3plot`` in LS-PrePost to inspect
# the deformation, or use ``nodout`` for the displacement history of node 41.
# The plot below reads the node's displacement from ``d3plot`` using PyDPF-Core.


def displacement_history(result_file: Path) -> tuple[list[float], list[float]]:
    """Read the time and axial displacement of node 41 from the result."""
    data_sources = dpf.DataSources()
    data_sources.set_result_file_path(str(result_file), "d3plot")
    model = dpf.Model(data_sources)
    frequencies = model.metadata.time_freq_support.time_frequencies
    time_by_id = dict(zip(frequencies.scoping.ids, frequencies.data))
    fields = model.results.displacement.on_time_scoping(-1).on_mesh_scoping([41]).eval()
    history = sorted(
        (float(time_by_id[fields.get_label_space(i)["time"]]), float(field.get_entity_data_by_id(41)[0, 0]))
        for i, field in enumerate(fields)
    )
    if not history:
        raise ValueError(f"No displacement results for node 41 in {result_file}")
    times, displacements = zip(*history)
    return list(times), list(displacements)


def main() -> None:
    """Show the model, run LS-DYNA, and plot the displacement history."""
    directory = Path(tempfile.mkdtemp(prefix="pydyna_tension_")).resolve()
    write_input_files(directory)
    logger.info("Input deck and mesh: %s", directory)
    plot_model(directory)

    # The local runner changes the process working directory.
    original_directory = Path.cwd()
    solver_output = StringIO()
    try:
        with redirect_stdout(solver_output), redirect_stderr(solver_output):
            run_dyna(INPUT_NAME, working_directory=str(directory))
    except subprocess.CalledProcessError as error:
        # Sphinx-Gallery otherwise hides the solver's output in a failed build.
        raise RuntimeError(f"LS-DYNA failed in {directory}:\n{solver_output.getvalue()}") from error
    finally:
        os.chdir(original_directory)
    logger.info("%s", solver_output.getvalue())

    for filename in ("d3plot", "nodout"):
        if not (directory / filename).is_file():
            raise FileNotFoundError(f"LS-DYNA did not produce {directory / filename}")
    logger.info("Results: %s", directory)

    times, displacements = displacement_history(directory / "d3plot")
    plt.plot(times, displacements, label="Node 41")
    plt.axhline(0.01, color="black", linestyle="--", label="Static estimate at 210 N")
    plt.xlabel("Time (s)")
    plt.ylabel("Axial displacement (mm)")
    plt.title("Elastic tension test")
    plt.legend()
    plt.tight_layout()
    plt.show()


if __name__ == "__main__":
    logging.basicConfig(level=logging.INFO, format="%(message)s")
    main()
