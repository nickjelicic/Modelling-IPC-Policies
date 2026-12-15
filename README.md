# Modelling IPC Policies

R code for the discrete-event simulation (DES) model described in the paper "Hospital Infection Control and Patient Flow: An Analytical and Simulation Approach to Quantify Policy Trade-offs".

The model simulates infection transmission and patient flow within a hospital ward, and quantifies the consequences of infection prevention and control (IPC) policies, for example keeping a bay open versus closing it for different quarantine periods. Outputs are metrics for infection risk and for patient flow, reported at a set of user-chosen stopping times.

The model uses only simulated patients. No patient-level or hospital data are included in this repository.

## Contents

- `Simulation_model_code/` - the simulation model, organised into five R scripts. A separate README in the folder describes each script, and `Example runs.R` shows how to run them.
- `tests/` - tests for the simulation code.

## Running the tests

The tests use the [testthat](https://testthat.r-lib.org/) package (`install.packages("testthat")`). From the repository root, run:

    testthat::test_file("tests/test_simulation.R")

## Licence

MIT. See `LICENSE`.
