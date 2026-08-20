# ImageWriter Tests

This directory contains DUnit source tests and PowerShell test utilities. It is not currently a fully automated release gate.

## Current status

- `ImageWriterTests.dpr` references the available DUnit modules.
- `IPCIntegrationTests.pas` currently contains a second obsolete unit after the first `end.` and prevents the complete DUnit runner from compiling.
- GitHub workflows inspect repository/test structure but do not compile Delphi or execute DUnit.
- PowerShell scripts require compiled Windows binaries and, depending on the script, removable media or GUI interaction.
- CLI hash, post-write verification, and CLI archive-creation paths have known defects; tests must not treat their success messages as proof of integrity.

## Test inventory

```text
tests/
├── ImageWriterTests.dpr           # DUnit runner (currently blocked as noted above)
├── *Tests.pas                     # DUnit test units
├── run_tests.bat                  # Delphi 12 command-line runner where dcc32 is licensed/available
├── run_tests.ps1                  # PowerShell smoke-test orchestrator
├── Test-Integration.ps1           # GUI integration script
├── Test-ArchiveFormats.ps1        # Archive checks
├── Test-CLIInterface.ps1          # CLI smoke checks
├── Test-PartitionDetection.ps1    # Partition detection checks
├── Test-PartitionInfo.ps1         # MBR/GPT fixture checks
├── ImageWriterCLI.ps1             # UI-automation wrapper
└── Inspect-ImageWriterGUI.ps1     # UI Automation inspection helper
```

## Requirements

- Windows and PowerShell 5.1 or later;
- compiled ImageWriter binaries for integration tests;
- Delphi 12 Athens with DUnit for Pascal tests;
- initialized repository submodules;
- disposable removable media only for any test that performs real device I/O.

## Safety

Writing a disk image destroys data. Never infer safety from a drive letter or from the word “test”. Before a destructive test:

1. resolve the target to its physical disk;
2. verify that it is not the Windows system disk;
3. use disposable removable media;
4. require explicit human confirmation;
5. keep destructive tests disabled in shared or unattended CI.

The Pro service has server-side system-disk and removable/USB checks, but tests should still independently identify the target. The current CLI `--force` flag is mandatory for writes and does not provide a trustworthy verification result afterward.

## Running available checks

From PowerShell in `tests/`:

```powershell
.\run_tests.ps1 -JsonOutput -Verbose
.\Test-PartitionInfo.ps1 -CreateTestImages -Verbose
.\Test-CLIInterface.ps1
```

Read each script before enabling archive, GUI, or device-dependent switches. `Test-Integration.ps1` is the current filename; `IntegrationTests.ps1` does not exist.

`run_tests.ps1` inventories removable and fixed disks but does not attempt a
destructive write and therefore does not prove the application's fixed/system-disk
protection. Its compression-library check validates the tracked payload under
`resources/`, not a legacy copy under `lib/`.

Where a licensed Delphi 12 command-line compiler is available, `run_tests.bat` attempts to compile the DUnit runner. Until `IPCIntegrationTests.pas` is repaired, a full run is expected to fail at compilation; do not report it as passing.

## Reporting results

Record the commit, Windows version, Delphi edition, exact command, attached devices, tests executed/skipped, and exit code. A structural workflow check is not equivalent to a compiled or executed test.
