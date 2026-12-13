# PascalRAL packages for the Delphi Package Manager (DPM)

This folder holds one DPM package spec (`<id>.dspec`) per runtime package of PascalRAL,
for Delphi XE2 to 13. The DPM (<https://github.com/DelphiPackageManager/DPM>,
<https://docs.delphi.dev>) installs a package **per project**: it downloads the `.dpkg`,
compiles it with your Delphi and adds the search paths to your `.dproj`. Lazarus is not
served by the DPM; use the Lazarus packages in `pkg/Lazarus` or the installer.

## Ids

Every id starts with `OpenSourceCommunityBrasil.PascalRAL`:

| id | Delphi package(s) |
|---|---|
| `OpenSourceCommunityBrasil.PascalRAL` | `PascalRAL`, design `PascalRALDsgn`, `RALWizardDsgn` |
| `OpenSourceCommunityBrasil.PascalRAL.Engine.<Name>` | `<Name>RAL` (Indy, NetHttp, WebBroker, InProc, FastCGI, SCGI, Uwsgi, Sagui, MsQuic, NgHttp2) |
| `OpenSourceCommunityBrasil.PascalRAL.<Category>.<Item>` | `RAL<Category><Item>Package` and its `RAL<Category><Item>Dsgn` (Module, Plugin, Hosting, Storage, Store, Crypto, Compress, Client) |
| `OpenSourceCommunityBrasil.PascalRAL.Database`, `.Database.FireDAC`, `.Database.FireDAC.DAO` | `RALDBPackage`, `RALDBFireDACPackage`, `RALDBFireDACDAOPackage` and their design packages |
| `OpenSourceCommunityBrasil.PascalRAL.Net` | `RALNetPackage` |
| `OpenSourceCommunityBrasil.PascalRAL.Server` | no code: the core, the Indy engine and the authentication plugins in one id |

The `requires` of each package are the `dependencies` of its spec, so installing one id
brings what it needs. All RAL ids move together: a dependency is always `$version$`.

Not in the DPM:

- `SynopseRAL` (mORMot2), `RALDBZeosPackage`/`RALDBZeosDsgn` (Zeos) and `XSocketRAL`
  (Delphi-Cross-Socket): their libraries have no DPM package;
- `UniGUIRAL`/`UniGUIRALDsgn`: uniGUI is commercial;
- `KwikRAL` and `OkHttpRAL`: Android only, not yet built for Android here.

Use the installer (or the packages in `pkg/Delphi/D<version>`) for those.

**Indy.** `OpenSourceCommunityBrasil.PascalRAL.Engine.Indy` uses the Indy that comes with
the IDE (dependencies `Indy.System`, `Indy.Core` and `Indy.Protocols` with
`version: bundled`, so nothing is downloaded). It is declared only from Delphi 10 Seattle,
the first Delphi whose own Indy reaches 10.6.2, the floor of RAL. The DPM compiles without
the IDE library path, so an Indy updated by hand is not seen: on XE2 to XE8 use the
installer for the Indy engine.

## How a spec is laid out

- `variables: packageSource: D$compilershortversion$` and the projects in
  `pkg/Delphi/$packageSource$/...`: each Delphi compiles the package folder of its own
  version (`D130` for 13, `DXE2` for XE2), whose `.bpl` carries the IDE suffix
  (`PascalRAL370.bpl`).
- Every path starts at the repository root, and every `source` entry keeps its folder
  (`dest` is the folder of `src`), so the relative paths of the `.dpk` hold inside the
  package. `src/core/PascalRAL.inc` travels in every spec: each id lands in a folder of
  its own.
- `targetPlatforms` lists only the compilers and platforms where the package compiled.

Do not edit the specs and the packages apart: after a change in `pkg/Delphi/D130`, run
`pkgversions` and then `dpmcheck` (`.agents/tools`), which compares every spec with the
packages.

## Packing

From the repository root, with `dpm.exe` on the PATH (or `--dpm=<path to dpm.exe>`):

```bat
.agents\local\bin\dpmcheck.exe -pack=C:\feeds\pascalral
```

checks the specs, runs `dpm pack` for each one with the version of `RALVERSION`
(`src/core/RALConsts.pas`), checks that no `.dpkg` came out empty or without the units of
its packages, and copies them to the feed folder. It packs in `%TEMP%` first, because
some DPM versions cannot write a `.dpkg` on a mapped or shared disk.

One spec by hand:

```bat
dpm pack pkg\DPM\OpenSourceCommunityBrasil.PascalRAL.dspec -version=2.0.0 -b=. -o=C:\feeds\pascalral
```

## Testing from a local feed

```bat
dpm sources add -name=ral-local -source=C:\feeds\pascalral
dpm install OpenSourceCommunityBrasil.PascalRAL.Engine.Indy C:\work\MyServer\MyServer.dproj -compiler=13.0 -platforms=Win32,Win64 -Sources=ral-local
```

`-Sources=ral-local` keeps the DPM from asking delphi.dev for the same ids. Remove the
packages from the IDE first if the installer put RAL there: the IDE refuses a `.bpl`
loaded twice.

## Publishing

```bat
dpm push C:\feeds\pascalral\<file>.dpkg -source=delphi.dev -skipDuplicate
```

with the API key of the project's organization on delphi.dev. An id and version once
published cannot change.
