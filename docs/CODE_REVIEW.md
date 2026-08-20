# Legacy compatibility notes

This file is not a complete code or security review. It preserves two narrow compatibility observations originally recorded on 1 August 2026. For repository-wide findings, scope, evidence, and current status, use the dated reports under `reports/`.

## `ElevationHelper.pas:IsUserAdmin`

`IsUserAdmin` is used as a legacy fallback inside `IsProcessElevated`. It is not part of the primary Windows 7–11 execution path. Removing it is a cleanup decision, not a security fix by itself.

## `MainForm.pas:IsVistaOrLater`

The function is used for diagnostic logging and does not make security or feature decisions. `GetVersionEx` can report compatibility-shimmed data on modern Windows, so its output must be treated as informational only.

## Review references

- [Security and critical issues audit](../reports/SECURITY_AND_CRITICAL_ISSUES_AUDIT_2026-08-06.md)
- [Documentation audit](../reports/DOCUMENTATION_AUDIT_2026-08-06.md)
- [Security policy](../SECURITY.md)

The audit reports are historical snapshots: verify each finding against the current revision before acting on it.
