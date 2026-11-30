# Prototype Tests

This directory contains tests for Ampersand's prototype generation and population functionality.

## Directory Structure

- **ISAtest/** - Tests for ISA (inheritance) relationships in prototypes
- **shouldFail/** - Tests that are expected to fail during prototype generation
- **shouldSucceed/** - Tests that are expected to succeed during prototype generation
  - **WithMeatgrinder/** - Tests specifically for the meatgrinder population functionality

## About Generated Population Files

A test that runs `ampersand population` writes a file `*_generated_pop.json` next to its script, such as `residutest_generated_pop.json`.
These files are output and not test fixtures.
The pattern `*.json` in `.gitignore` keeps them out of git, and the regression runner compares only exit codes, so no test reads them.

The correctness of the meatgrinder is tested by the round trip over FormalAmpersand in `stack test`:
it grinds the scripts in `testing/Travis/testcases/FormalAmpersandRoundtrip`, restores them from their meta-population, and compares the results.
See [The round trip over FormalAmpersand](../../../../docs/reference-material/metamodel-and-meatgrinder.md#the-round-trip-over-formalampersand).

## Test Configuration

Each test directory contains a `testinfo.yaml` file that specifies:
- Commands to run
- Expected exit codes
- Build recipes to test (Standard, Prototype, Grind, RAP, etc.)

See the parent [testing/Travis/README.md](../../README.md) for more information about the test framework.
