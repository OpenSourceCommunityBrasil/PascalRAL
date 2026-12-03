# PascalRAL - migrator branch
This branch holds the sources of the PascalRAL project migrator, which converts Delphi and Lazarus projects between PascalRAL versions.

The migrator reuses some units of the installer (`src/classes`, `src/telas`); they are a copy of the ones in the `installer` branch, which ships the migrator binaries in its releases.

Layout:

- `ralmigrador.lpi` (window) and `ralmigra.lpi` (command line) at the root;
- `src/classes` (units without a screen), `src/telas` (screens), `src/languages` (`.po`), `src/api` and `src/regras` (data embedded in the executables);
- `tests/<name>/<name>.lpr` (run from the root) and `ferramentas/apidiff`.
