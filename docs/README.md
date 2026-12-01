Documentation
=============

This folder contains documentation in Scribble format.
The documentation is mainly used code generation by LLMs.
The DOM documentation now treats `include-lib dom` as the recommended
Rackety entry point for the split browser wrapper surface, including
the newer fetch, storage, and indexed-db wrappers.

For user guidance on build caches, compiler workers, browser loading,
compression, and HTTP caching, see the manual's
[Development and Deployment chapter](../pkgs/webracket-doc/scribblings/development-and-deployment.scrbl).
The [development note](separate-compilation-development-and-deployment.md)
retains the repository verification commands and measurement details.
See [Documentation Style and Principles](../DOCUMENTATION_STYLE.md) for the
manual's audience and editorial conventions.
