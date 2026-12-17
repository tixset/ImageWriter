# Runtime resources

This directory contains application manifests, icons, RC sources, compiled RES
files, and the reviewed Win32 compression-library payloads embedded by the GUI
projects.

## Compression DLLs

The GUI executables embed 32-bit `zlib1.dll`, `libbz2.dll`, and `liblzma.dll` as
`RCDATA` in `resources.RES` and `resources_pro.RES`.

ImageWriter 2.4.0.0 does not load executable code from `%LOCALAPPDATA%`, the portable
executable directory, `lib/`, or `PATH`. During elevated Pro installation the
embedded DLLs are written atomically to:

```text
%ProgramData%\ImageWriter\Libraries\
├── zlib1.dll
├── libbz2.dll
└── liblzma.dll
```

The directory DACL permits modification only by `SYSTEM` and administrators;
regular users receive read/execute access. Each loader uses the corresponding
absolute path. If extraction or loading fails, that compression operation fails
closed.

| DLL | Formats | Loading |
|---|---|---|
| `zlib1.dll` | GZIP/ZIP support | On demand |
| `libbz2.dll` | BZIP2 support | On demand |
| `liblzma.dll` | XZ/LZMA support | On demand |

The reviewed payloads are tracked here so resource regeneration cannot silently
pick up unrelated x64 DLLs from a maintainer's machine. `update_rc.bat` rejects a
payload unless its PE machine is `IMAGE_FILE_MACHINE_I386` (`0x014c`). Current
SHA-256 values:

| Payload | SHA-256 |
|---|---|
| `zlib1.dll` | `d21b53a4361a811247752e1870ae6daa08cd5ed2196ff9641e7f6ca2470c751b` |
| `libbz2.dll` | `da25db24809479051d980be5e186926dd53233a76dfe357a455387646befca76` |
| `liblzma.dll` | `d29e32d5127169b7df659e2c16fcf5d152c07aa02ad314aa90811e48e31a64a4` |

Maintainers updating these files must use reviewed 32-bit binaries and run
`update_rc.bat`. The script regenerates the RC sources and compiles both RES files
through Delphi's `cgrc.exe` and the Windows SDK resource compiler; this is needed
because `brcc32.exe` cannot handle the bundled 256px PNG icon. Verify the embedded
versions and hashes before committing generated resources.

Do not work around a loading failure by copying DLLs beside an elevated executable.
Re-run the protected installation and inspect the Windows error reported by the
application. Verify the exact upstream provenance and GPL compatibility whenever a
bundled binary is updated.
