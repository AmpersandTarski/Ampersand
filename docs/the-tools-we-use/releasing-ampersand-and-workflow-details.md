---
description: >-
  This page is a work instruction for whoever does the periodic release. We use
  github actions to do a release. The aim is to do a release every 4 weeks, but
  it depends on the need to do so.
---

# How to release an Ampersand upgrade

## Branching strategy

- Use your own feature branch to experiment. You will typically spawn it from the main branch. Commit your branch frequently, so other team members can see what you are doing and help out if needed.
- If you intend to merge your results somewhere in the future, describe your intentions now in the file `ReleaseNotes.md` in the root of the repository (in your own branch, of course). This ensures that these release notes will be merged into the main branch when the time is there.
- Use a pull request to announce that you want to merge your branch into the main branch.
- Take ownership of your branch(es). Ask for help to ensure progress and direction.
- The main branch is used only for code that is ready for release. @hanjoosten is currently the primary guardian of the release process.
- The [Ampersand repository at Github](https://github.com/AmpersandTarski/Ampersand/) contains the authoritative source code of Ampersand.

## Releasing at GitHub

A release is a version number on `main`, a GitHub release, and the Docker images that the release workflow builds from it.

1. On a branch from `main`, set the new version in `package.yaml` and in `ampersand.cabal` (the line `version:`), following [semantic versioning](https://semver.org).
2. In `ReleaseNotes.md`, move the entries under `## Unreleased` to a new heading `## vX.Y.Z`.
3. Open a pull request to `main`. The repository merges it automatically when the required checks are green (`gh pr merge <number> --auto --merge`).
4. Tag the merge commit on `main` with an annotated tag, `git tag -a vX.Y.Z -m "vX.Y.Z"`, and push the tag.
5. Create the GitHub release from that tag, `gh release create vX.Y.Z --notes-file <the section of the release notes>`.
   Only the release starts the workflow `release.yml`, which pushes the image [ampersandtarski/ampersand](https://hub.docker.com/r/ampersandtarski/ampersand) and attaches the binaries for Linux and Windows; a tag alone publishes nothing.
   A pre-release also moves the Docker tag `latest`, so a release that must not be used is replaced by a newer one, not by a pre-release.
6. Merge `main` into the branch `documentation` and push it; that rebuilds this documentation site.

Before step 4, run the regression test of the [prototype framework](https://github.com/AmpersandTarski/prototype) against the new compiler, because a compiler that passes its own tests can still break the installer of every prototype.
