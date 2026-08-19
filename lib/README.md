# External Libraries

## HtmlViewer submodule

`lib/HtmlViewer` is a Git submodule required by `ImageWriter.dproj` and `ImageWriterPro.dproj`. Initialize it after cloning:

```cmd
git submodule update --init --recursive
```

The expected entry unit is `lib/HtmlViewer/source/htmlview.pas`. The pinned revision is recorded by Git; do not replace the submodule with an untracked local copy.

## Compression DLLs

The GUI executables embed 32-bit `zlib1.dll`, `libbz2.dll`, and `liblzma.dll` as `RCDATA` in `resources/resources.RES` and `resources/resources_pro.RES`.

For security, version 2.3.0 does not load executable code from `%LOCALAPPDATA%`, the portable executable directory, `lib/`, or `PATH`. During elevated Pro installation the embedded DLLs are written atomically to:

```text
%ProgramData%\ImageWriter\Libraries\
├── zlib1.dll
├── libbz2.dll
└── liblzma.dll
```

The directory DACL permits modification only by `SYSTEM` and administrators; regular users receive read/execute access. Each loader uses the corresponding absolute path. If extraction or loading fails, that compression operation fails closed.

| DLL | Formats | Loading |
|---|---|---|
| `zlib1.dll` | GZIP/ZIP support | On demand |
| `libbz2.dll` | BZIP2 support | On demand |
| `liblzma.dll` | XZ/LZMA support | On demand |

The DLL payload files are ignored by Git. Maintainers updating them must place the reviewed 32-bit binaries in `resources/`, regenerate the RC sources if necessary, compile both `.RES` files with a Windows resource compiler, and verify the embedded versions and hashes before committing generated resources.

Do not work around a loading failure by copying DLLs beside an elevated executable. Re-run the protected installation and inspect the Windows error reported by the application.

The libraries use GPL-compatible upstream licenses; verify the exact license and provenance whenever a bundled binary is updated.
