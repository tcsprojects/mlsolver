MLSolver
========

A tool for solving the satisfiability and validity problems for modal fixpoint logics.

Version 1.6.1, Copyright (c) 2008-2026, BSD 3 LICENSE

It is developed and maintained by:
- (c) Oliver Friedmann, University of Munich (http://oliverfriedmann.de)
- (c) Martin Lange, University of Kassel (http://carrick.fmv.informatik.uni-kassel.de/~mlange/)


## OPAM

You can install this package via OPAM under the name `mlsolver`:

```bash
opam install mlsolver
```

This installs the library, the `mlsolver` command and the generators
`mlsolver-ctlstarsudoku`, `mlsolver-elevatorts`, `mlsolver-ltmcparitybuechi`,
`mlsolver-mucalcsudoku`, `mlsolver-pdlsudoku` and `mlsolver-philosophersts`.


## Commands


### Build

```
dune build
```

### Release

1. Change the version in `dune-project` and in the banner in
   `src/apps/mlsolver/mlsolver.ml`, and update this README.
2. Update `CHANGES.md`.
3. Run `dune build` (this regenerates `mlsolver.opam`).
4. Commit, push and merge the changes into `master`.
5. Create a release on GitHub with a new tag `v1.x` on `master`.
6. Submit it to opam:
```
  opam publish https://github.com/tcsprojects/mlsolver/archive/refs/tags/v1.x.tar.gz mlsolver
```


## Test

You can verify that everything is working by calling the installed commands:

```bash
mlsolver-ltmcparitybuechi 3 | mlsolver -stenv -val ltmc "#phi" -pgs recursive
```

In a local build, use `dune exec` instead, e.g.

```bash
dune exec mlsolver-ltmcparitybuechi 3 | dune exec mlsolver -- -stenv -val ltmc "#phi" -pgs recursive
```
