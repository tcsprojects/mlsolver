## v1.6.1

- Install the `mlsolver` command and the generators (as
  `mlsolver-ctlstarsudoku`, `mlsolver-elevatorts`, `mlsolver-ltmcparitybuechi`,
  `mlsolver-mucalcsudoku`, `mlsolver-pdlsudoku`, `mlsolver-philosophersts`)
  with opam; before, only the library was installed
- Update the README


## v1.6

- Use PGSolver 5.0, whose library is wrapped as `Pgsolver`; the module
  that connects mlsolver to it is renamed to `Pgsolverbackend`
- Require OCaml 4.12 or later
- Drop the unused dependency on `num`
- Test on OCaml 4.12, 4.14 and 5.5 in CI


## v1.5

- Change from OASIS to DUNE
- Change from OCAML 4 to OCAML 5


## v1.4

Feb 24 2012		Oliver Friedmann
 - Added CTL+ procedure
 - Various minor improvements
 - Various minor fixes


Jun 14 2010		Oliver Friedmann
 - Removed automatic sorting of formula (see branching-width optimization)
 - Added parameters: -opt prefersmall and -opt preferlarge for sorting formulas


Apr 12 2010		Oliver Friedmann
 - Branching-width of CTL* and CTL games now linearly bounded in the size of the formula


Jan 17 2010		Oliver Friedmann
 - Added Model Checker for CTL
 - Added Validity Checker for CTL
 - Added Dining Philosophers Benchmark
 - Several Bugs Fixed
 - Enabled Local Solving Capabilities