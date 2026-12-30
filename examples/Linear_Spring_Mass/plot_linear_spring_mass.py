# Copyright (C) 2023 - 2026 Synopsys, Inc. and ANSYS, Inc. All rights reserved.
# SPDX-License-Identifier: MIT

"""
Linear spring-mass vibration
----------------------------

This example runs `Kennedy's linear spring-mass system
<https://lsdyna.synopsys.com/example-17/>`_ from the LS-DYNA Knowledge Base.
The original dataset contains a discrete elastic spring, a point mass, an
initial spring offset, and a fixed support. PyDyna reads the model parameters
and launches LS-DYNA; the original keyword input is run without modification.

For mass :math:`m` and spring stiffness :math:`k`, the undamped period is
:math:`T=2\\pi\\sqrt{m/k}`. We compare this with the time of the first
displacement extremum in the solver's ``nodout`` results. The source example
uses a consistent set of units; the resulting period is in its time unit.

This example needs internet access to obtain the original dataset, as well as
a licensed LS-DYNA installation or a configured PyDyna solver container.
"""

###############################################################################
# Download and inspect the original dataset
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# The original input is downloaded from the knowledge base rather than
# redistributed here. The script keeps it and the results in a temporary
# directory, whose location is logged for reuse.

from contextlib import redirect_stderr, redirect_stdout
import gzip
from io import BytesIO, StringIO
import logging
import os
from pathlib import Path
import re
import subprocess
import tempfile

import matplotlib.pyplot as plt
import numpy as np
import requests

from ansys.dyna.core import Deck
from ansys.dyna.core.run import run_dyna

logger = logging.getLogger(__name__)
DATA_URL = "https://lsdyna.synopsys.com/wp-content/uploads/dynaexamples/ex_17_spring_elform_0.k.gz"
INPUT_NAME = "spring_mass.k"
MAX_DATA_BYTES = 1_000_000


def download_input(directory: Path) -> Path:
    """Download and decompress the original keyword file."""
    with requests.get(DATA_URL, stream=True, timeout=30) as response:
        response.raise_for_status()
        compressed = response.raw.read(MAX_DATA_BYTES + 1)
    if len(compressed) > MAX_DATA_BYTES:
        raise ValueError("The compressed input exceeds the expected size")
    with gzip.GzipFile(fileobj=BytesIO(compressed)) as source:
        data = source.read(MAX_DATA_BYTES + 1)
    if len(data) > MAX_DATA_BYTES:
        raise ValueError("The decompressed input exceeds the expected size")
    path = directory / INPUT_NAME
    path.write_bytes(data)
    return path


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
    """Run the published model and plot its response."""
    directory = Path(tempfile.mkdtemp(prefix="pydyna_spring_mass_")).resolve()
    input_path = download_input(directory)
    deck = Deck()
    deck.import_file(str(input_path))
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
