{******************************************************************************}
{                                                                              }
{  ImageWriter - Windows Service Helper Functions                             }
{                                                                              }
{  Copyright (c) 2024-2025 Anton Zelenov <tixset@gmail.com>                   }
{  GitHub: https://github.com/tixset/ImageWriter                              }
{                                                                              }
{  This program is free software: you can redistribute it and/or modify       }
{  it under the terms of the GNU General Public License as published by       }
{  the Free Software Foundation, either version 3 of the License, or          }
{  (at your option) any later version.                                        }
{                                                                              }
{  Description:                                                                }
{    Service management helper functions (install/uninstall/query).           }
{    Used by ImageWriterPro.exe GUI to manage the Windows service.            }
{    Does NOT depend on SvcMgr to avoid circular dependency issues.           }
{                                                                              }
{******************************************************************************}

unit ImageWriterSvc;

interface

uses
  Windows, SysUtils, Classes;

// Install/uninstall helpers
function InstallService: Boolean;
function UninstallService: Boolean;
function ServiceIsInstalled: Boolean;

implementation

uses
  WinSvc, SecurityUtils, ExtractZLib;

const
  SERVICE_NAME = 'ImageWriterProSvc';
  SERVICE_DISPLAY_NAME = 'ImageWriter Pro Service';
  SERVICE_DESCRIPTION_TEXT = 'Provides privileged disk operations for ImageWriter Pro. '
    + 'Enables writing disk images to physical drives without UAC prompts.';

  // Manual declarations (missing from WinSvc.pas in older IDEs)
  SERVICE_CONFIG_DESCRIPTION = 1;

type
  SERVICE_DESCRIPTION = record
    lpDescription: PWideChar;
  end;

function ChangeServiceConfig2(hService: SC_HANDLE; dwInfoLevel: DWORD;
  lpInfo: Pointer): BOOL; stdcall; external 'advapi32.dll' name 'ChangeServiceConfig2W';

// Redeclare StartService using Unicode variant
function ServiceStart(hService: SC_HANDLE; dwNumServiceArgs: DWORD;
  lpServiceArgVectors: Pointer): BOOL; stdcall; external 'advapi32.dll' name 'StartServiceW';

function ServiceChangeConfig(hService: SC_HANDLE; dwServiceType,
  dwStartType, dwErrorControl: DWORD; lpBinaryPathName, lpLoadOrderGroup: PWideChar;
  lpdwTagId: PDWORD; lpDependencies, lpServiceStartName, lpPassword,
  lpDisplayName: PWideChar): BOOL; stdcall; external 'advapi32.dll' name 'ChangeServiceConfigW';

function ConvertStringSecurityDescriptorToSecurityDescriptorW(
  StringSecurityDescriptor: PWideChar; StringSDRevision: DWORD;
  out SecurityDescriptor: PSECURITY_DESCRIPTOR; SecurityDescriptorSize: PDWORD
): BOOL; stdcall; external 'advapi32.dll';

function SetServiceObjectSecurityAPI(hService: SC_HANDLE;
  dwSecurityInformation: DWORD; lpSecurityDescriptor: PSECURITY_DESCRIPTOR): BOOL;
  stdcall; external 'advapi32.dll' name 'SetServiceObjectSecurity';

function LocalFree(hMem: HLOCAL): HLOCAL; stdcall; external 'kernel32.dll';

// Grant Authenticated Users rights to start/query the service so it can
// be started from a non-elevated process after the one-time admin install.
function GrantUsersServiceAccess(ServiceHandle: SC_HANDLE): Boolean;
const
  SDDL_REVISION_1 = 1;
  DACL_SECURITY_INFORMATION_VALUE = $00000004;
  // SDDL granting LocalSystem + Admins full control,
  // and Authenticated Users only the query/start rights needed by the GUI.
  SERVICE_SDDL = 'D:(A;;CCLCSWRPWPDTLOCRRC;;;SY)'  // LocalSystem: full
               + '(A;;CCDCLCSWRPWPDTLOCRSDRCWDWO;;;BA)'  // Admins: full
               + '(A;;CCLCSWLOCRRC;;;IU)'
               + '(A;;CCLCSWLOCRRC;;;SU)'
               + '(A;;CCLCSWRPLOCRRC;;;AU)';           // Authenticated Users: start+query
var
  SecurityDescriptor: PSECURITY_DESCRIPTOR;
begin
  Result := False;
  SecurityDescriptor := nil;
  if not ConvertStringSecurityDescriptorToSecurityDescriptorW(
    PWideChar(WideString(SERVICE_SDDL)), SDDL_REVISION_1,
    SecurityDescriptor, nil) then
    Exit;
  try
    Result := SetServiceObjectSecurityAPI(ServiceHandle,
      DACL_SECURITY_INFORMATION_VALUE, SecurityDescriptor);
  finally
    LocalFree(HLOCAL(SecurityDescriptor));
  end;
end;

function InstallFileAtomically(const SourcePath, TargetPath: string;
  out ErrorCode: DWORD): Boolean;
var
  TempPath: string;
begin
  Result := False;
  ErrorCode := ERROR_SUCCESS;
  TempPath := TargetPath + '.tmp.' + IntToStr(GetCurrentProcessId);
  DeleteFile(TempPath);
  if not CopyFile(PChar(SourcePath), PChar(TempPath), False) then
  begin
    ErrorCode := GetLastError;
    Exit;
  end;
  try
    if not MoveFileEx(PChar(TempPath), PChar(TargetPath),
      MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
    begin
      ErrorCode := GetLastError;
      Exit;
    end;
    Result := True;
  finally
    if FileExists(TempPath) then
      DeleteFile(TempPath);
  end;
end;

// Disable Windows Shell Hardware Detection so AutoPlay does not repeatedly
// offer to format Linux partitions when removable media is attached.
function DisableShellHardwareDetection(SCManager: SC_HANDLE;
  out ErrorMessage: string): Boolean;
const
  SHELL_HW_SERVICE_NAME = 'ShellHWDetection';
  STOP_TIMEOUT_MS = 30000;
var
  ServiceHandle: SC_HANDLE;
  Status: SERVICE_STATUS;
  LastErr: DWORD;
  StopStartedAt: DWORD;
begin
  Result := False;
  ErrorMessage := '';
  FillChar(Status, SizeOf(Status), 0);

  ServiceHandle := OpenService(SCManager, PChar(SHELL_HW_SERVICE_NAME),
    SERVICE_CHANGE_CONFIG or SERVICE_STOP or SERVICE_QUERY_STATUS);
  if ServiceHandle = 0 then
  begin
    LastErr := GetLastError;
    if LastErr = ERROR_SERVICE_DOES_NOT_EXIST then
    begin
      // Server Core and customized Windows images may omit this service.
      Result := True;
      Exit;
    end;
    ErrorMessage := 'Cannot open Shell Hardware Detection service: ' +
      SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')';
    Exit;
  end;

  try
    if not ServiceChangeConfig(ServiceHandle, SERVICE_NO_CHANGE,
      SERVICE_DISABLED, SERVICE_NO_CHANGE, nil, nil, nil, nil, nil, nil, nil) then
    begin
      LastErr := GetLastError;
      ErrorMessage := 'Cannot disable Shell Hardware Detection autostart: ' +
        SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')';
      Exit;
    end;

    if not QueryServiceStatus(ServiceHandle, Status) then
    begin
      LastErr := GetLastError;
      ErrorMessage := 'Cannot query Shell Hardware Detection status: ' +
        SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')';
      Exit;
    end;

    if Status.dwCurrentState <> SERVICE_STOPPED then
    begin
      if Status.dwCurrentState <> SERVICE_STOP_PENDING then
      begin
        if not ControlService(ServiceHandle, SERVICE_CONTROL_STOP, Status) then
        begin
          LastErr := GetLastError;
          if LastErr <> ERROR_SERVICE_NOT_ACTIVE then
          begin
            ErrorMessage := 'Cannot stop Shell Hardware Detection: ' +
              SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')';
            Exit;
          end;
        end;
      end;

      StopStartedAt := GetTickCount;
      repeat
        Sleep(250);
        if not QueryServiceStatus(ServiceHandle, Status) then
        begin
          LastErr := GetLastError;
          ErrorMessage := 'Lost Shell Hardware Detection status while stopping it: ' +
            SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')';
          Exit;
        end;
      until (Status.dwCurrentState = SERVICE_STOPPED) or
        (GetTickCount - StopStartedAt >= STOP_TIMEOUT_MS);

      if Status.dwCurrentState <> SERVICE_STOPPED then
      begin
        ErrorMessage := 'Shell Hardware Detection did not stop within 30 seconds.';
        Exit;
      end;
    end;

    Result := True;
  finally
    CloseServiceHandle(ServiceHandle);
  end;
end;

{ Service management functions }

function InstallService: Boolean;
var
  SCManager: SC_HANDLE;
  ServiceHandle: SC_HANDLE;
  SourceServicePath, SourceGuiPath, FilePath, GuiPath, QuotedFilePath: string;
  Desc: SERVICE_DESCRIPTION;
  Status: SERVICE_STATUS;
  WaitCount: Integer;
  LastErr, CopyError: DWORD;
  StartResult: BOOL;
  StatusMsg, ShellPolicyError: string;
begin
  Result := False;
  ServiceHandle := 0;
  FillChar(Status, SizeOf(Status), 0);

  SCManager := OpenSCManager(nil, nil,
    SC_MANAGER_CONNECT or SC_MANAGER_CREATE_SERVICE);
  if SCManager = 0 then
  begin
    MessageBox(0, 'Cannot open Service Control Manager.'#13#10
      + 'Run as Administrator to install the service.',
      'Error', MB_OK or MB_ICONERROR);
    Exit;
  end;

  try
    SourceGuiPath := ExpandFileName(ParamStr(0));
    SourceServicePath := ExtractFilePath(SourceGuiPath) + 'ImageWriterSvc.exe';
    FilePath := GetProtectedInstallPath + 'ImageWriterSvc.exe';
    GuiPath := GetProtectedInstallPath + 'ImageWriterPro.exe';
    QuotedFilePath := '"' + FilePath + '"';

    // Verify the service executable exists
    if not FileExists(SourceServicePath) then
    begin
      MessageBox(0, PChar('Service executable not found:'#13#10
        + SourceServicePath + #13#10
        + #13#10
        + 'Make sure ImageWriterSvc.exe is in the same directory as ImageWriterPro.exe.'),
        'Error', MB_OK or MB_ICONERROR);
      Exit;
    end;

    // Stop an existing service before replacing its image.
    ServiceHandle := OpenService(SCManager, PChar(SERVICE_NAME), SERVICE_ALL_ACCESS);
    if ServiceHandle <> 0 then
    begin
      if QueryServiceStatus(ServiceHandle, Status) and
        (Status.dwCurrentState <> SERVICE_STOPPED) then
      begin
        ControlService(ServiceHandle, SERVICE_CONTROL_STOP, Status);
        WaitCount := 0;
        while (WaitCount < 30) and QueryServiceStatus(ServiceHandle, Status) and
          (Status.dwCurrentState <> SERVICE_STOPPED) do
        begin
          Sleep(500);
          Inc(WaitCount);
        end;
        if Status.dwCurrentState <> SERVICE_STOPPED then
        begin
          MessageBox(0, 'Cannot stop the existing service to install the secured binary.',
            'Error', MB_OK or MB_ICONERROR);
          CloseServiceHandle(ServiceHandle);
          Exit;
        end;
      end;
      CloseServiceHandle(ServiceHandle);
      ServiceHandle := 0;
    end;

    if not EnsureProtectedDirectory(GetProtectedInstallPath) then
    begin
      MessageBox(0, 'Cannot create or secure the ImageWriter installation directory.',
        'Error', MB_OK or MB_ICONERROR);
      Exit;
    end;
    if (CompareText(SourceGuiPath, GuiPath) <> 0) and
      not InstallFileAtomically(SourceGuiPath, GuiPath, CopyError) then
    begin
      MessageBox(0, PChar('Cannot install the protected GUI executable: ' +
        SysErrorMessage(CopyError)), 'Error', MB_OK or MB_ICONERROR);
      Exit;
    end;
    if (CompareText(SourceServicePath, FilePath) <> 0) and
      not InstallFileAtomically(SourceServicePath, FilePath, CopyError) then
    begin
      MessageBox(0, PChar('Cannot install the protected service executable: ' +
        SysErrorMessage(CopyError)), 'Error', MB_OK or MB_ICONERROR);
      Exit;
    end;
    try
      ExtractAllCompressionDLLs;
    except
      on E: Exception do
      begin
        MessageBox(0, PChar('Cannot install protected compression libraries: ' + E.Message),
          'Error', MB_OK or MB_ICONERROR);
        Exit;
      end;
    end;

    ServiceHandle := CreateService(
      SCManager,
      PChar(SERVICE_NAME),
      PChar(SERVICE_DISPLAY_NAME),
      SERVICE_ALL_ACCESS,
      SERVICE_WIN32_OWN_PROCESS,
      SERVICE_DEMAND_START,
      SERVICE_ERROR_NORMAL,
      PChar(QuotedFilePath),
      nil, nil, nil, nil, nil
    );

    if ServiceHandle = 0 then
    begin
      LastErr := GetLastError;
      // If service already exists, try to open it
      if LastErr = ERROR_SERVICE_EXISTS then
      begin
        ServiceHandle := OpenService(SCManager, PChar(SERVICE_NAME), SERVICE_ALL_ACCESS);
        if ServiceHandle = 0 then
        begin
          MessageBox(0, PChar('Failed to open existing service. Error: '
            + SysErrorMessage(GetLastError)),
            'Error', MB_OK or MB_ICONERROR);
          Exit;
        end;
        if not ServiceChangeConfig(ServiceHandle, SERVICE_NO_CHANGE,
          SERVICE_DEMAND_START, SERVICE_ERROR_NORMAL, PChar(QuotedFilePath),
          nil, nil, nil, PChar('LocalSystem'), PChar(''),
          PChar(SERVICE_DISPLAY_NAME)) then
        begin
          MessageBox(0, PChar('Failed to secure the existing service path. Error: ' +
            SysErrorMessage(GetLastError)), 'Error', MB_OK or MB_ICONERROR);
          CloseServiceHandle(ServiceHandle);
          Exit;
        end;
      end
      else
      begin
        MessageBox(0, PChar('Failed to create service. Error: '
          + SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'),
          'Error', MB_OK or MB_ICONERROR);
        Exit;
      end;
    end;

    // Set service description
    Desc.lpDescription := PChar(SERVICE_DESCRIPTION_TEXT);
    ChangeServiceConfig2(ServiceHandle, SERVICE_CONFIG_DESCRIPTION, @Desc);

    if not GrantUsersServiceAccess(ServiceHandle) then
    begin
      MessageBox(0, 'Failed to apply the restricted service permissions.',
        'Error', MB_OK or MB_ICONERROR);
      CloseServiceHandle(ServiceHandle);
      Exit;
    end;

    if not DisableShellHardwareDetection(SCManager, ShellPolicyError) then
    begin
      MessageBox(0, PChar('ImageWriter Pro was installed, but Windows AutoPlay '
        + 'could not be disabled.'#13#10#13#10 + ShellPolicyError),
        'Error', MB_OK or MB_ICONERROR);
      CloseServiceHandle(ServiceHandle);
      Exit;
    end;

    // Start the service immediately (we have admin rights since we're installing)
    StartResult := ServiceStart(ServiceHandle, 0, nil);
    if StartResult then
    begin
      // Wait for service to actually reach RUNNING state (up to 60 seconds)
      WaitCount := 0;
      while WaitCount < 60 do
      begin
        Sleep(1000);
        Inc(WaitCount);
        if QueryServiceStatus(ServiceHandle, Status) then
        begin
          if Status.dwCurrentState = SERVICE_RUNNING then
            Break;
          if Status.dwCurrentState = SERVICE_STOPPED then
            Break; // Service failed to start
          // SERVICE_START_PENDING is expected - keep waiting
        end;
      end;

      CloseServiceHandle(ServiceHandle);
      Result := Status.dwCurrentState = SERVICE_RUNNING;

      if Status.dwCurrentState = SERVICE_RUNNING then
      begin
        MessageBox(0, PChar('ImageWriter Pro Service installed and started successfully.'#13#10
          + 'Shell Hardware Detection was stopped and disabled.'#13#10
          + 'For secure service access, restart ImageWriter from:'#13#10
          + GuiPath),
          'Success', MB_OK or MB_ICONINFORMATION);
      end
      else
      begin
        StatusMsg := 'ImageWriter Pro Service installed but failed to reach RUNNING state.'#13#10
          + #13#10
          + 'Final state: ' + IntToStr(Status.dwCurrentState) + #13#10;
        case Status.dwCurrentState of
          SERVICE_STOPPED: StatusMsg := StatusMsg + 'Service stopped (crashed during initialization).';
          SERVICE_START_PENDING: StatusMsg := StatusMsg + 'Service still starting (timeout after 60s).';
          SERVICE_PAUSED: StatusMsg := StatusMsg + 'Service paused.';
        end;
        StatusMsg := StatusMsg + #13#10 + #13#10
          + 'Diagnostic steps:'#13#10
          + '1. Check Windows Event Viewer → Windows Logs → System for SCM errors'#13#10
          + '2. Check Windows Event Viewer → Windows Logs → Application for ImageWriter errors'#13#10
          + '3. Run from Admin CMD: "' + FilePath + '" /debug'#13#10
          + '4. Verify ImageWriterSvc.exe exists at: ' + FilePath;
        MessageBox(0, PChar(StatusMsg), 'Warning', MB_OK or MB_ICONWARNING);
      end;
    end
    else
    begin
      LastErr := GetLastError;
      CloseServiceHandle(ServiceHandle);
      Result := LastErr = ERROR_SERVICE_ALREADY_RUNNING;

      if LastErr = ERROR_SERVICE_ALREADY_RUNNING then
      begin
        MessageBox(0, 'ImageWriter Pro Service is already running.'#13#10
          + 'Shell Hardware Detection was stopped and disabled.',
          'Success', MB_OK or MB_ICONINFORMATION);
      end
      else
      begin
        MessageBox(0, PChar('ImageWriter Pro Service installed but failed to start.'#13#10
          + 'Error: ' + SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'#13#10
          + #13#10
          + 'Possible causes:'#13#10
          + '1. The service executable (ImageWriterSvc.exe) is missing dependencies'#13#10
          + '2. The service encountered an error during initialization'#13#10
          + '3. Check Windows Event Viewer (System log) for details'#13#10
          + #13#10
          + 'Try running from Admin CMD: "' + FilePath + '" /debug'),
          'Warning', MB_OK or MB_ICONWARNING);
      end;
    end;

  finally
    CloseServiceHandle(SCManager);
  end;
end;

function UninstallService: Boolean;
const
  STOP_TIMEOUT_MS = 30000;
  SERVICE_DELETE_ACCESS = $00010000; // WinAPI DELETE access right
var
  SCManager: SC_HANDLE;
  ServiceHandle: SC_HANDLE;
  Status: SERVICE_STATUS;
  LastErr: DWORD;
  StopStartedAt: DWORD;
  StatusMsg: string;
begin
  Result := False;
  ServiceHandle := 0;
  FillChar(Status, SizeOf(Status), 0);

  SCManager := OpenSCManager(nil, nil, SC_MANAGER_CONNECT);
  if SCManager = 0 then
  begin
    MessageBox(0, 'Cannot open Service Control Manager.'#13#10
      + 'Run as Administrator to uninstall the service.',
      'Error', MB_OK or MB_ICONERROR);
    Exit;
  end;

  try
    ServiceHandle := OpenService(SCManager, PChar(SERVICE_NAME),
      SERVICE_STOP or SERVICE_QUERY_STATUS or SERVICE_DELETE_ACCESS);
    if ServiceHandle = 0 then
    begin
      MessageBox(0, 'Service is not installed.',
        'Information', MB_OK or MB_ICONINFORMATION);
      Result := True;
      Exit;
    end;

    try
      if not QueryServiceStatus(ServiceHandle, Status) then
      begin
        LastErr := GetLastError;
        MessageBox(0, PChar('Cannot query service status. Error: ' +
          SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'),
          'Error', MB_OK or MB_ICONERROR);
        Exit;
      end;

      if Status.dwCurrentState <> SERVICE_STOPPED then
      begin
        if Status.dwCurrentState <> SERVICE_STOP_PENDING then
        begin
          if not ControlService(ServiceHandle, SERVICE_CONTROL_STOP, Status) then
          begin
            LastErr := GetLastError;
            if LastErr <> ERROR_SERVICE_NOT_ACTIVE then
            begin
              MessageBox(0, PChar('Cannot stop ImageWriter Pro Service. Error: ' +
                SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'),
                'Error', MB_OK or MB_ICONERROR);
              Exit;
            end;
          end;
        end;

        // Do not report successful removal while ImageWriterSvc.exe is alive.
        StopStartedAt := GetTickCount;
        repeat
          Sleep(250);
          if not QueryServiceStatus(ServiceHandle, Status) then
          begin
            LastErr := GetLastError;
            MessageBox(0, PChar('Lost service status while waiting for it to stop. Error: ' +
              SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'),
              'Error', MB_OK or MB_ICONERROR);
            Exit;
          end;
        until (Status.dwCurrentState = SERVICE_STOPPED) or
          (GetTickCount - StopStartedAt >= STOP_TIMEOUT_MS);

        if Status.dwCurrentState <> SERVICE_STOPPED then
        begin
          StatusMsg := 'ImageWriter Pro Service did not stop within 30 seconds.'#13#10 +
            'Current service state: ' + IntToStr(Status.dwCurrentState) + #13#10 +
            'The service was not removed. Check ImageWriterSvc.log and the Windows Event Viewer.';
          MessageBox(0, PChar(StatusMsg), 'Error', MB_OK or MB_ICONERROR);
          Exit;
        end;
      end;

      if DeleteService(ServiceHandle) then
      begin
        Result := True;
        MessageBox(0, 'ImageWriter Pro Service stopped and uninstalled successfully.',
          'Success', MB_OK or MB_ICONINFORMATION);
      end
      else
      begin
        LastErr := GetLastError;
        MessageBox(0, PChar('Failed to delete service. Error: ' +
          SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'),
          'Error', MB_OK or MB_ICONERROR);
      end;
    finally
      CloseServiceHandle(ServiceHandle);
    end;
  finally
    CloseServiceHandle(SCManager);
  end;
end;

function ServiceIsInstalled: Boolean;
var
  SCManager: SC_HANDLE;
  ServiceHandle: SC_HANDLE;
begin
  Result := False;

  SCManager := OpenSCManager(nil, nil, SC_MANAGER_CONNECT);
  if SCManager = 0 then
    Exit;

  try
    ServiceHandle := OpenService(SCManager, PChar(SERVICE_NAME), SERVICE_QUERY_STATUS);
    if ServiceHandle <> 0 then
    begin
      Result := True;
      CloseServiceHandle(ServiceHandle);
    end;
  finally
    CloseServiceHandle(SCManager);
  end;
end;

end.
