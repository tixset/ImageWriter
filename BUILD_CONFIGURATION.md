# Build Configuration

## Supported toolchain

| Item | Value |
|---|---|
| Compiler | Delphi 12 Athens (Embarcadero Studio 23.0) |
| Target | Win32 |
| Project format | `.dproj` |
| Build interface | Delphi IDE |

Delphi 12 Community Edition does not provide a supported command-line `dcc32`/MSBuild workflow. This repository does not contain `build.bat`; build from the IDE with **Project → Build**.

## Required checkout setup

HtmlViewer is a Git submodule used by `MainForm.pas`:

```cmd
git submodule update --init --recursive
```

Before building, verify that `lib\HtmlViewer\source\htmlview.pas` exists.

## Projects and build order

| Order | Project | Output | Purpose |
|---:|---|---|---|
| 1 | `ImageWriter.dproj` | `ImageWriter.exe` | Standard elevated GUI |
| 2 | `ImageWriterPro.dproj` | `ImageWriterPro.exe` | Non-elevated Pro GUI and service client |
| 3 | `ImageWriterSvc.dproj` | `ImageWriterSvc.exe` | LocalSystem disk-operation service |

Build all projects for Win32. The Pro installer expects `ImageWriterSvc.exe` next to the source `ImageWriterPro.exe` during the one-time elevated installation.

## Compiler settings

All projects use this search path:

```text
src;src\studio;src\studio\md5;src\studio\sha256;src\studio\random;src\managers;lib\HtmlViewer\source
```

Conditional defines:

| Define | Projects |
|---|---|
| `ZLIB_USE_DLL` | Standard, Pro, service |
| `IMAGEWRITER_PRO` | Pro and service |

DCU output directories are intentionally separate:

| Project | Path |
|---|---|
| Standard | `obj\<Config>\Std\` |
| Pro | `obj\<Config>\Pro\` |
| Service | `obj\<Config>\` |

Do not merge the Standard and Pro DCU directories: stale units compiled without `IMAGEWRITER_PRO` can silently change Pro behavior.

## Resources and version information

- `resources/resources.rc` and `resources/resources_pro.rc` are the resource sources.
- `resources/resources.RES` and `resources/resources_pro.RES` are compiled resources included by the two GUI `.dpr` files.
- `resources/update_rc.bat` regenerates the RC text and rebuilds both `.RES` files through Delphi's `cgrc.exe` and the Windows SDK resource compiler. This is required because `brcc32.exe` cannot compile the bundled 256px PNG icon.
- Compression DLL payloads are embedded as `RCDATA` resources.
- Payload provenance, hashes, and secure deployment are documented in
  `resources/README.md`.
- Application version `2.4.0.0` is synchronized in `.dof`, `.dproj`, manifests, RC/RES files, CLI constants, and release documentation.

## Secure Pro service installation

For a complete installation with automatic elevation and all-users Desktop and
Start Menu shortcuts, place both freshly built executables next to the script and run:

```cmd
install.bat
```

For a service-only/manual installation, run once from an elevated context:

```cmd
ImageWriterPro.exe --install
```

Installation copies the GUI and service atomically to the Win32 Program Files
directory (`%ProgramFiles(x86)%\ImageWriter\` on 64-bit Windows), installs
compression DLLs under `%ProgramData%\ImageWriter\Libraries\`, applies protected
ACLs, registers a quoted service path, and starts `ImageWriterProSvc`. Restart the
GUI from the shortcut created by `install.bat`; the service rejects clients from
other executable paths.

The same installation command stops `ShellHWDetection` and sets its startup type
to `Disabled` to suppress Windows format prompts for Linux partitions. This is a
persistent system-wide AutoPlay change and is not automatically reverted by
`--uninstall`. Restoration commands and side effects are documented in
`docs/README.md` and `docs/README.ru.md`.

Remove the service with:

```cmd
ImageWriterPro.exe --uninstall
```

There is no automatic legacy-worker fallback in the Pro write path when the service is unavailable; the operation stops and asks for service installation.

## Troubleshooting

### `htmlview.pas` not found

Run `git submodule update --init --recursive` and verify the submodule checkout.

### Pro functionality is missing

Verify `IMAGEWRITER_PRO` in the Pro/service project options, clean the appropriate `obj` directory, and rebuild in the documented order.

### `studio_tools.dcu` not found

Verify that `src\studio` and its hash/RNG subdirectories are in the Delphi search path.

### Service connection fails

Check the installation and service state:

```cmd
sc query ImageWriterProSvc
```

The GUI must run from the protected installed path. Re-run `ImageWriterPro.exe --install` as administrator when migrating an older portable service installation.

## Verification status

The public GitHub workflows validate repository structure and source conventions only. They do not compile Delphi projects or execute DUnit. A release must be built and tested on a Windows machine with Delphi 12; record the exact compiler edition and checks performed.
