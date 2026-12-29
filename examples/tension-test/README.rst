Elastic tension test
====================

This example builds and solves an original elastic bar model, inspired by the
tension examples in the LS-DYNA Knowledge Base.

Run ``python examples/Tension_Test/plot_tension_test.py`` with PyDyna,
Matplotlib, PyVista, a supported licensed LS-DYNA solver, and a DPF server installed.
The output directory is logged when the script runs. It contains the generated
input deck, mesh include, and solver results. The displacement plot compares the
dynamic response with the 0.01 mm static estimate at the final load.
The example also displays a 3D mesh diagram with axial restraints and load arrows.
The model uses a conservative timestep scale of 0.5 for explicit stability
with its fully integrated solid elements.

The original, generated mesh is also available as ``data/tension_mesh.k`` for
hosting in an example-data repository. The script regenerates this dataset, so
no download or separately installed data file is required.
