---
description: >-
  To use the Ampersand compiler from the command line without installing
  Ampersand, you can call on Docker. This page gives you the quick "how-to's"
  for this purpose.
---

# Compiler

To run the Ampersand compiler on any computer that runs Docker, use the image [ampersandtarski/ampersand](https://hub.docker.com/r/ampersandtarski/ampersand) on Docker Hub.
In the folder of your script, on macOS or Linux:

```bash
docker run --rm --platform linux/amd64 -u "$(id -u):$(id -g)" -v "$PWD":/work -w /work ampersandtarski/ampersand check myscript.adl
```

In PowerShell on Windows, leave out `-u "$(id -u):$(id -g)"` and write `-v "${PWD}:/work"`.
Any command of [the command-line tool](../the-command-line-tool.md) can take the place of `check`.
The image exists for `linux/amd64`; `--platform linux/amd64` lets a Mac with an Apple chip run it too.

The tags of the image:

* `latest` is the most recent release.
* `v6`, `v6.4` and `v6.4.0` name a release by its major, minor or full version number, so `v6` follows every release of version 6.

To run the script as a prototype, see [Deploying your prototype](../guides/deploying-your-prototype.md).
