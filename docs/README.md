# ImageWriter 2.4.0.0 User and Architecture Guide

[Русская версия](README.ru.md) · [Repository overview](../README.md) · [Build guide](../BUILD_CONFIGURATION.md)

## Editions

| Binary | Elevation | Intended use |
|---|---|---|
| `ImageWriter.exe` | `requireAdministrator` | Standard GUI for local operations |
| `ImageWriterPro.exe` | `asInvoker` | Pro GUI, network-source access, client of the installed service |
| `ImageWriterSvc.exe` | `LocalSystem` service | Privileged physical-disk and volume operations for Pro |

ImageWriter targets Win32 on Windows 7 or later. Writing raw disks is destructive; always verify the physical target and keep backups.

## Installing ImageWriter Pro service

Place `install.bat`, freshly built `ImageWriterPro.exe`, and `ImageWriterSvc.exe`
together, then run:

```cmd
install.bat
```

The script requests administrator privileges, performs the protected installation,
verifies that `ImageWriterProSvc` is running, and creates all-users Desktop and
Start Menu shortcuts. For a service-only/manual installation, run as administrator:

```cmd
ImageWriterPro.exe --install
```

The installer:

1. creates protected Win32 Program Files and `%ProgramData%\ImageWriter\Libraries\` directories;
2. atomically installs the Pro GUI, service, and embedded compression DLLs;
3. registers a quoted service path and restricted service ACL;
4. stops `ShellHWDetection` and changes its startup type to `Disabled`;
5. starts `ImageWriterProSvc`.

On 64-bit Windows the Win32 application is installed under `%ProgramFiles(x86)%\ImageWriter\`;
on 32-bit Windows it uses `%ProgramFiles%\ImageWriter\`. Start the installed shortcut.
The service authenticates this exact protected client path. If the service is unavailable,
the Pro write path stops and asks for installation; it does not silently fall back to a
legacy elevated worker.

Remove the service with:

```cmd
ImageWriterPro.exe --uninstall
```

### Shell Hardware Detection and format prompts

Both `install.bat` and `ImageWriterPro.exe --install` stop and disable the Windows
`ShellHWDetection` service. This suppresses AutoPlay reactions that can otherwise
open repeated format prompts when Windows sees Linux partitions on removable media.

This setting applies system-wide, persists across reboots, and also disables normal
Windows AutoPlay/AutoRun media detection for other removable devices and users.
Uninstalling ImageWriter Pro does not restore the previous startup mode because the
installer does not know whether it was Automatic, Manual, or already Disabled before
installation.

To restore the usual Automatic startup manually, run from an elevated Command Prompt:

```cmd
sc.exe config ShellHWDetection start= auto
sc.exe start ShellHWDetection
```

If the machine intentionally used another startup mode before installation, restore
that mode instead.

## Security architecture

```text
ImageWriterPro.exe (medium integrity, protected Program Files path)
        │ authenticated named pipe
        ▼
ImageWriterSvc.exe (LocalSystem, Session 0)
        │ server-side target policy
        ▼
verified removable/USB physical disk (never the Windows system disk)
```

The pipe uses a medium-integrity ACL. After connection, the server obtains the client PID and absolute executable path before processing commands. IPC frames are limited to 8 MiB and validated before allocation. `READBLOCK` is limited to 512 bytes–4 MiB.

The service protocol uses `ipcCommand`, `ipcResponse`, and `ipcData` for persistent operations. A write sequence is:

1. `OPENDEVICE|<PhysicalDriveN>` → `ipcResponse OK`;
2. for each block, `WRITEDATA` → `READY`, then one `ipcData` payload → `OK:<bytes>`;
3. `CLOSEDEVICE` → `ipcResponse OK`.

There is no `ipcControl` message type. Block size is not fixed at 4 KiB.

## GUI workflow

1. Select the image or input device.
2. Select the target and verify model, capacity, and health information.
3. Configure block/count/seek/skip options when needed.
4. Confirm the destructive operation.
5. Review the log and resulting status.

Supported areas include raw images, archive input/output paths, MBR/GPT inspection,
device health information, network sources in Pro, progress reporting, themes, and
settings persistence. The elevated Standard GUI can perform raw SMART checks. The
normally non-elevated Pro GUI currently uses WMI health classification; its service
supplies privileged disk and partition information but does not expose SMART data.
Format-specific behavior depends on the corresponding embedded compression library
or external 7-Zip where required.

## CLI status

The CLI exposes `--list`, `--read`, `--write`, `--verify`, `--help`, and `--version`. In 2.4.0.0, only listing/help/version should be treated as stable automation interfaces.

Known defects:

- write requires `--force`, but post-write `--verify` is not a valid integrity guarantee;
- the parser uses `--verify` both as a command and an intended write option;
- read hashing currently produces `placeholder_hash`;
- CLI GZIP/ZIP creation paths are not release-quality.

Do not use these defective paths for backups or CI integrity decisions. See `CHANGELOG.md` and the dated audit reports for details.

Safe informational commands:

```cmd
ImageWriter.exe --cli --version
ImageWriter.exe --cli --help
ImageWriter.exe --cli --list
```

## Building

Use Delphi 12 Athens and initialize the HtmlViewer submodule:

```cmd
git submodule update --init --recursive
```

Build `ImageWriter.dproj`, `ImageWriterPro.dproj`, then `ImageWriterSvc.dproj` in the IDE. There is no supported `build.bat` workflow. See [BUILD_CONFIGURATION.md](../BUILD_CONFIGURATION.md).

## Project structure

```text
ImageWriter/
├── install.bat                   # Complete elevated Pro installation
├── ImageWriter.dpr/.dproj       # Standard GUI
├── ImageWriterPro.dpr/.dproj    # Pro GUI
├── ImageWriterSvc.dpr/.dproj    # Windows service
├── src/
│   ├── MainForm.pas/.dfm        # Shared VCL UI
│   ├── IPCPipe.pas              # Named-pipe transport and client authentication
│   ├── ServiceIPC.pas           # Service client
│   ├── WorkerCommands.pas       # Privileged command policy
│   ├── SecurityUtils.pas        # Protected directories and ACLs
│   ├── *Stream.pas              # Archive stream implementations
│   ├── managers/                # 16 business-logic units
│   └── studio/                  # Hash/RNG/helper units
├── resources/                   # Icons, manifests, RC and compiled RES files
├── lib/HtmlViewer/              # Required Git submodule
├── tests/                       # DUnit and PowerShell test sources
├── docs/                        # Current guides and technical notes
├── reports/                     # Dated audit snapshots
└── .github/workflows/           # Structural checks, not a Delphi build pipeline
```

`TUnixBinFile` is implemented inside `src/BinFile.pas`; there is no `UnixBinFile.pas` or `DiskIO.pas`. Filename casing in the tree is significant for tooling even though Windows itself is case-insensitive.

## Tests and CI

The repository contains test sources, but the complete DUnit runner currently fails to compile because `IPCIntegrationTests.pas` contains an obsolete second unit. Public workflows do not compile Delphi or run product tests. Consult [tests/README.md](../tests/README.md) and report only checks that actually executed.

## Configuration and data locations

- user settings: `%LOCALAPPDATA%\ImageWriter\ImageWriter.ini`;
- application logs: `%LOCALAPPDATA%\ImageWriter\Logs\`;
- protected compression DLLs: `%ProgramData%\ImageWriter\Libraries\`;
- protected Pro GUI/service installation: `%ProgramFiles(x86)%\ImageWriter\` on
  64-bit Windows, `%ProgramFiles%\ImageWriter\` on 32-bit Windows.

Settings are data, not executable code. Compression DLLs are deliberately not loaded from the user profile.

## Additional documentation

- [Security policy](../SECURITY.md)
- [Device health details](DEVICE_HEALTH_FEATURES.md)
- [Contribution guide](../CONTRIBUTING.md)
- [Release history](../CHANGELOG.md)
- [Security and documentation audits](../reports/)
