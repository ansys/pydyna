# Copyright (C) 2023 - 2026 Synopsys, Inc. and ANSYS, Inc. All rights reserved.
# SPDX-License-Identifier: MIT

"""
Linear spring-mass vibration
----------------------------

This example recreates `Kennedy's linear spring-mass system
<https://lsdyna.synopsys.com/example-17/>`_ from the LS-DYNA Knowledge Base.
It constructs the model with PyDyna keyword objects: a discrete elastic spring,
a point mass, an initial spring offset, and a fixed support. The model
parameters and controls match the published dataset.

For mass :math:`m` and spring stiffness :math:`k`, the undamped period is
:math:`T=2\\pi\\sqrt{m/k}`. We compare this with the time of the first
displacement extremum in the solver's ``nodout`` results. The source example
uses a consistent set of units; the resulting period is in its time unit.

This example requires a licensed LS-DYNA installation or a configured PyDyna
solver container.
"""

###############################################################################
# Build the model using PyDyna keywords
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Node 1 carries a point mass. Node 2 is fixed, and a discrete spring joins
# them. A nonzero initial spring offset initiates the vibration.

from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
import logging
import os
from pathlib import Path
import re
import subprocess
import tempfile

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from ansys.dyna.core import Deck, keywords as kwd
from ansys.dyna.core.run import run_dyna

logger = logging.getLogger(__name__)
INPUT_NAME = "spring_mass.k"


def create_deck() -> Deck:
    """Build the published spring-mass model as PyDyna keywords."""
    nodes = kwd.Node()
    nodes.nodes = pd.DataFrame({"nid": [1, 2], "x": [0.0, 0.0], "y": [0.0, 1.0], "z": [0.0, 0.0]})
    spring = kwd.ElementDiscrete()
    spring.elements = pd.DataFrame({"eid": [1], "pid": [1], "n1": [1], "n2": [2], "offset": [1.0]})
    support = kwd.BoundarySpcNode()
    support.nodes = pd.DataFrame(
        {"nid": [2], "dofx": [1], "dofy": [1], "dofz": [1], "dofrx": [1], "dofry": [1], "dofrz": [1]}
    )

    deck = Deck()
    deck.title = "Linear spring-mass vibration"
    deck.extend(
        [
            kwd.ControlTermination(endtim=0.15, endmas=0.0),
            kwd.ControlTimestep(dtinit=1e-4, tssfac=1e-4),
            kwd.DatabaseNodout(dt=1e-4, binary=1),
            kwd.DatabaseBinaryD3Plot(dt=1e-3),
            kwd.DatabaseHistoryNode(id1=1),
            kwd.Part(heading="Linear elastic spring", pid=1, secid=1, mid=1),
            kwd.SectionDiscrete(secid=1, dro=0, cdl=0.0, tdl=0.0),
            kwd.MatSpringElastic(mid=1, k=5.0),
            spring,
            kwd.ElementMass(eid=2, nid=1, mass=0.002588),
            nodes,
            support,
        ]
    )
    return deck


def read_node_displacement(path: Path, node_id: int) -> tuple[np.ndarray, np.ndarray]:
    """Read the selected node's translational y-displacement from ASCII nodout."""
    times = []
    displacements = []
    time = None
    in_translation = False
    time_pattern = re.compile(r"\bat time\s+([+-]?[\d.]+(?:[EeDd][+-]?\d+)?)", re.IGNORECASE)
    with path.open(encoding="utf-8") as file:
        for line in file:
            match = time_pattern.search(line)
            if match:
                time = float(match.group(1).replace("D", "E").replace("d", "e"))
                in_translation = False
            elif "nodal point" in line.lower():
                in_translation = "y-disp" in line.lower()
            elif in_translation and time is not None and line[:10].strip() == str(node_id):
                times.append(time)
                displacements.append(float(line[22:34].replace("D", "E").replace("d", "e")))
                in_translation = False
    if len(times) < 3 or np.any(np.diff(times) <= 0):
        raise ValueError(f"No valid displacement history for node {node_id} in {path}")
    return np.asarray(times), np.asarray(displacements)


def plot_model(mass: float, stiffness: float, node_id: int) -> None:
    """Draw a schematic of the fixed support, spring, and point mass."""
    fig, ax = plt.subplots(figsize=(8, 2.5))
    ax.add_patch(plt.Rectangle((0.5, -0.35), 0.7, 0.7, color="tab:orange"))
    ax.plot([1.2, 1.7], [0, 0], color="tab:blue")
    ax.plot([1.7, 2.2, 2.7, 3.2, 3.7, 4.2, 4.7, 5.2, 5.7], [0, 0.3, -0.3, 0.3, -0.3, 0.3, -0.3, 0, 0])
    ax.plot([5.7, 5.7], [-0.5, 0.5], color="black", linewidth=4)
    ax.text(0.85, 0.65, f"Mass {mass:g}\n(node {node_id}, y=0)", ha="center")
    ax.text(3.6, 0.65, f"Spring stiffness: {stiffness:g}", ha="center")
    ax.text(5.7, 0.65, "Fixed node (y=1)", ha="center")
    ax.annotate("+y", xy=(3.0, -0.6), xytext=(2.3, -0.6), arrowprops={"arrowstyle": "->"})
    ax.set_xlim(-0.5, 6.1)
    ax.set_ylim(-0.9, 1.2)
    ax.set_aspect("equal")
    ax.axis("off")
    fig.tight_layout()
    plt.show()


###############################################################################
# Solve and compare the vibration period
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The initial spring offset releases the mass from rest. Its first displacement
# extremum therefore occurs at approximately half the analytical period.
# The output interval limits the accuracy of the measured period.


def main() -> None:
    """Generate the model, run LS-DYNA, and plot its response."""
    directory = Path(tempfile.mkdtemp(prefix="pydyna_spring_mass_")).resolve()
    deck = create_deck()
    deck.export_file(str(directory / INPUT_NAME))
    mass_card = next(deck.get_kwds_by_full_type("ELEMENT", "MASS"))
    spring_card = next(deck.get_kwds_by_full_type("MAT", "SPRING_ELASTIC"))
    mass = mass_card.mass
    stiffness = spring_card.k
    node_id = mass_card.nid
    if mass <= 0 or stiffness <= 0:
        raise ValueError("The spring mass and stiffness must be positive")
    period = 2 * np.pi * np.sqrt(mass / stiffness)
    logger.info("Input and results directory: %s", directory)
    plot_model(mass, stiffness, node_id)

    original_directory = Path.cwd()
    output = StringIO()
    try:
        with redirect_stdout(output), redirect_stderr(output):
            run_dyna(INPUT_NAME, working_directory=str(directory))
    except subprocess.CalledProcessError as error:
        raise RuntimeError(f"LS-DYNA failed in {directory}:\n{output.getvalue()}") from error
    finally:
        os.chdir(original_directory)

    times, displacement = read_node_displacement(directory / "nodout", node_id)
    end_time = next(deck.get_kwds_by_full_type("CONTROL", "TERMINATION")).endtim
    if times[-1] < end_time * 0.99:
        raise ValueError(f"Nodal results end at {times[-1]:g}, before the requested end time {end_time:g}")
    first_half_cycle = times <= period * 0.75
    excursion = displacement - displacement[0]
    peak_index = np.argmax(np.abs(excursion[first_half_cycle]))
    measured_period = 2 * (times[first_half_cycle][peak_index] - times[0])
    if np.max(np.abs(excursion)) < 1e-6 or abs(measured_period / period - 1) > 0.05:
        raise ValueError(f"Unexpected spring response: measured period {measured_period:g}, expected {period:g}")
    logger.info("Analytical period: %.6g; measured period: %.6g", period, measured_period)

    plt.figure()
    plt.plot(times, displacement, label=f"Node {node_id} y-displacement")
    plt.axvline(period / 2, color="black", linestyle="--", label="Analytical half-period")
    plt.xlabel("Time (model units)")
    plt.ylabel("Displacement (model units)")
    plt.title("Linear spring-mass vibration")
    plt.legend()
    plt.tight_layout()
    plt.show()


if __name__ == "__main__":
    logging.basicConfig(level=logging.INFO, format="%(message)s")
    main()
