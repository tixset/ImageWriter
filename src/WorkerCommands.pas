{******************************************************************************}
{                                                                              }
{  ImageWriter - Worker Commands Unit                                         }
{                                                                              }
{  Copyright (c) 2024-2025 Anton Zelenov <tixset@gmail.com>                   }
{  GitHub: https://github.com/tixset/ImageWriter                              }
{  Based on dd for Windows by John Newbigin (http://chrysocome.net/dd)        }
{                                                                              }
{  This program is free software: you can redistribute it and/or modify       }
{  it under the terms of the GNU General Public License as published by       }
{  the Free Software Foundation, either version 3 of the License, or          }
{  (at your option) any later version.                                        }
{                                                                              }
{  Description:                                                                }
{    Command definitions and structures for worker process communication.     }
{                                                                              }
{******************************************************************************}

unit WorkerCommands;

interface

uses
  Windows, SysUtils, Classes, IPCPipe, ActiveX, ComObj, Variants;

// Process commands in persistent worker mode
procedure ProcessPersistentCommands(Pipe: TIPCPipeServer);

implementation

uses
  WinIOCTL, volume, BinFile, Native, PartitionAnalyzer, LogUtils, ElevationHelper;

type
  TGetDiskAttributes = packed record
    Version: DWORD;
    Reserved1: DWORD;
    Attributes: UInt64;
  end;

  // Groups per-connection handle state together.
  // Serves one connection at a time (nMaxInstances=1), so a single record is sufficient.
  TWorkerContext = record
    DeviceHandle: THandle; // Opened by OPENDEVICE/OPENDEVICEREAD, closed by CLOSEDEVICE
    TotalBytesWritten: Int64;
    WriteDiagnostics: string;
    PrivilegeStatus: string;
    // One lock handle per drive letter. A physical disk can expose several
    // mounted volumes and every lock must stay open until the write finishes.
    VolumeLockHandles: array[0..25] of THandle;
  end;

  TPartitionLogCollector = class
  private
    FLines: TStringList;
  public
    constructor Create;
    destructor Destroy; override;
    procedure HandleLog(S: string; Level: TLogLevel = llInfo);
    function Text: string;
  end;

var
  GWorkerCtx: TWorkerContext;

procedure InitializeWorkerContext;
var
  I: Integer;
begin
  GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
  GWorkerCtx.TotalBytesWritten := 0;
  GWorkerCtx.WriteDiagnostics := '';
  GWorkerCtx.PrivilegeStatus := 'not requested';
  for I := Low(GWorkerCtx.VolumeLockHandles) to High(GWorkerCtx.VolumeLockHandles) do
    GWorkerCtx.VolumeLockHandles[I] := INVALID_HANDLE_VALUE;
end;

procedure CloseWorkerContextHandles;
var
  BytesReturned: DWORD;
  I: Integer;
begin
  if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
  begin
    CloseHandle(GWorkerCtx.DeviceHandle);
    GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
  end;

  for I := Low(GWorkerCtx.VolumeLockHandles) to High(GWorkerCtx.VolumeLockHandles) do
    if GWorkerCtx.VolumeLockHandles[I] <> INVALID_HANDLE_VALUE then
    begin
      DeviceIoControl(GWorkerCtx.VolumeLockHandles[I], FSCTL_UNLOCK_VOLUME,
        nil, 0, nil, 0, BytesReturned, nil);
      CloseHandle(GWorkerCtx.VolumeLockHandles[I]);
      GWorkerCtx.VolumeLockHandles[I] := INVALID_HANDLE_VALUE;
    end;
end;

function IsDiskWritableWorker(DeviceHandle: THandle; out ErrorCode: DWORD): Boolean; forward;

function ServiceIdentityWorker: string;
var
  UserName: array[0..255] of Char;
  UserNameSize: DWORD;
begin
  UserNameSize := Length(UserName);
  if GetUserName(UserName, UserNameSize) then
    Result := UserName
  else
    Result := '<unknown: Win32 error ' + IntToStr(GetLastError) + '>';
  Result := Result + '; elevated=' + BoolToStr(IsProcessElevated, True);
end;

function EnablePrivilegeWorker(const PrivilegeName: string;
  out ErrorCode: DWORD): Boolean;
var
  Token: THandle;
  Privileges: TTokenPrivileges;
  PreviousPrivileges: TTokenPrivileges;
  ReturnLength: DWORD;
begin
  Result := False;
  ErrorCode := ERROR_SUCCESS;
  Token := 0;
  if not OpenProcessToken(GetCurrentProcess,
    TOKEN_QUERY or TOKEN_ADJUST_PRIVILEGES, Token) then
  begin
    ErrorCode := GetLastError;
    Exit;
  end;
  try
    FillChar(Privileges, SizeOf(Privileges), 0);
    Privileges.PrivilegeCount := 1;
    if not LookupPrivilegeValue(nil, PChar(PrivilegeName),
      Privileges.Privileges[0].Luid) then
    begin
      ErrorCode := GetLastError;
      Exit;
    end;
    Privileges.Privileges[0].Attributes := SE_PRIVILEGE_ENABLED;
    SetLastError(ERROR_SUCCESS);
    FillChar(PreviousPrivileges, SizeOf(PreviousPrivileges), 0);
    ReturnLength := 0;
    if not AdjustTokenPrivileges(Token, False, Privileges,
      SizeOf(PreviousPrivileges), PreviousPrivileges, ReturnLength) then
    begin
      ErrorCode := GetLastError;
      Exit;
    end;
    ErrorCode := GetLastError;
    Result := ErrorCode = ERROR_SUCCESS;
  finally
    CloseHandle(Token);
  end;
end;

function BuildWriteDiagnostics(DeviceHandle: THandle; const DiskPath: string): string;
const
  IOCTL_DISK_GET_DISK_ATTRIBUTES = $000700F0;
  DISK_ATTRIBUTE_OFFLINE = UInt64(1);
  DISK_ATTRIBUTE_READ_ONLY = UInt64(2);
var
  Attributes: TGetDiskAttributes;
  BytesReturned, ErrorCode: DWORD;
  Writable: Boolean;
  AttributeText: string;
begin
  Writable := IsDiskWritableWorker(DeviceHandle, ErrorCode);
  FillChar(Attributes, SizeOf(Attributes), 0);
  Attributes.Version := SizeOf(Attributes);
  BytesReturned := 0;
  SetLastError(ERROR_SUCCESS);
  if DeviceIoControl(DeviceHandle, IOCTL_DISK_GET_DISK_ATTRIBUTES,
    @Attributes, SizeOf(Attributes), @Attributes, SizeOf(Attributes),
    BytesReturned, nil) then
  begin
    AttributeText := 'attributes=0x' + IntToHex(Int64(Attributes.Attributes), 16)
      + '; readonly=' + BoolToStr((Attributes.Attributes and DISK_ATTRIBUTE_READ_ONLY) <> 0, True)
      + '; offline=' + BoolToStr((Attributes.Attributes and DISK_ATTRIBUTE_OFFLINE) <> 0, True);
  end
  else
    AttributeText := 'attributes-query=failed (Win32 error ' + IntToStr(GetLastError) + ')';

  Result := 'identity=' + ServiceIdentityWorker + '; path=' + DiskPath
    + '; handle=GENERIC_READ|GENERIC_WRITE,share=NONE,flags=FILE_ATTRIBUTE_NORMAL'
    + '; privileges=' + GWorkerCtx.PrivilegeStatus
    + '; IOCTL_DISK_IS_WRITABLE=' + BoolToStr(Writable, True);
  if not Writable then
    Result := Result + ' (Win32 error ' + IntToStr(ErrorCode) + ')';
  Result := Result + '; ' + AttributeText;
end;

constructor TPartitionLogCollector.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
end;

destructor TPartitionLogCollector.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

procedure TPartitionLogCollector.HandleLog(S: string; Level: TLogLevel = llInfo);
var
  I: Integer;
  LevelCode, Prefix: string;
  MessageLines: TStringList;
begin
  case Level of
    llDebug:   LevelCode := 'D';
    llWarning: LevelCode := 'W';
    llError:   LevelCode := 'E';
  else
    LevelCode := 'I';
  end;
  Prefix := 'IWLOG:' + LevelCode + '|';

  if S = '' then
  begin
    FLines.Add(Prefix);
    Exit;
  end;

  MessageLines := TStringList.Create;
  try
    MessageLines.Text := S;
    for I := 0 to MessageLines.Count - 1 do
      FLines.Add(Prefix + MessageLines[I]);
  finally
    MessageLines.Free;
  end;
end;

function TPartitionLogCollector.Text: string;
begin
  Result := FLines.Text;
end;

// Validate that a device path is a safe physical device path.
// Both \\.\PhysicalDriveN and \\?\PhysicalDriveN forms (N = 0..99) are accepted.
// The GUI uses GetDevicePath() which produces \\?\PhysicalDriveN; the two forms
// are functionally equivalent for physical device access on Windows.
// Prevents arbitrary file/device writes from unprivileged GUI clients.
function IsValidDevicePath(const Path: string): Boolean;
var
  Suffix: string;
  NumPart: string;
  i: Integer;
begin
  Result := False;
  // Accept both \\.\PhysicalDriveN and \\?\PhysicalDriveN
  if Length(Path) < 5 then
    Exit;
  // Check common prefix \\.\ or \\?\
  if (Path[1] <> '\') or (Path[2] <> '\') or (Path[4] <> '\') then
    Exit;
  if (Path[3] <> '.') and (Path[3] <> '?') then
    Exit;
  // Remainder after the 4-char prefix must be PhysicalDriveN
  Suffix := Copy(Path, 5, MaxInt);
  if CompareText(Copy(Suffix, 1, 13), 'PhysicalDrive') <> 0 then
    Exit;
  // The rest must be one or two decimal digits only (drive 0..99)
  NumPart := Copy(Suffix, 14, MaxInt);
  if (Length(NumPart) = 0) or (Length(NumPart) > 2) then
    Exit;
  for i := 1 to Length(NumPart) do
    if not (NumPart[i] in ['0'..'9']) then
      Exit;
  Result := True;
end;

function ExtractPhysicalDiskNumber(const Path: string; out DiskNumber: Integer): Boolean;
begin
  Result := IsValidDevicePath(Path);
  if not Result then
  begin
    DiskNumber := -1;
    Exit;
  end;
  DiskNumber := StrToIntDef(Copy(Path, 18, MaxInt), -1);
  Result := DiskNumber >= 0;
end;

function IsValidVolumePath(const Path: string): Boolean;
begin
  Result := (Length(Path) = 6) and
    (Copy(Path, 1, 4) = '\\.\') and
    (UpCase(Path[5]) in ['A'..'Z']) and (Path[6] = ':');
end;

function IsSystemVolumePath(const Path: string): Boolean;
var
  SystemDrive: string;
begin
  SystemDrive := GetEnvironmentVariable('SystemDrive');
  Result := IsValidVolumePath(Path) and (Length(SystemDrive) >= 2) and
    (UpCase(Path[5]) = UpCase(SystemDrive[1]));
end;

function GetSystemPhysicalDiskNumber(out DiskNumber: Integer): Boolean;
var
  SystemDrive, VolumePath, DeviceName: string;
  VolumeHandle: THandle;
  Offset, ExtentLength: Int64;
  MarkerPos, NumberStart: Integer;
  NumberText: string;
begin
  Result := False;
  DiskNumber := -1;
  SystemDrive := GetEnvironmentVariable('SystemDrive');
  if Length(SystemDrive) < 2 then
    Exit;
  VolumePath := '\\.\' + Copy(SystemDrive, 1, 2);
  VolumeHandle := CreateFile(PChar(VolumePath), 0,
    FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  if VolumeHandle = INVALID_HANDLE_VALUE then
    Exit;
  try
    DeviceName := '';
    Offset := 0;
    ExtentLength := 0;
    if not GetDiskExtents(VolumeHandle, DeviceName, Offset, ExtentLength) then
      Exit;
  finally
    CloseHandle(VolumeHandle);
  end;

  MarkerPos := Pos('HARDDISK', UpperCase(DeviceName));
  if MarkerPos = 0 then
    Exit;
  NumberStart := MarkerPos + Length('HARDDISK');
  NumberText := '';
  while (NumberStart <= Length(DeviceName)) and
    (DeviceName[NumberStart] in ['0'..'9']) do
  begin
    NumberText := NumberText + DeviceName[NumberStart];
    Inc(NumberStart);
  end;
  DiskNumber := StrToIntDef(NumberText, -1);
  Result := DiskNumber >= 0;
end;

function IsRemovablePhysicalDisk(DiskNumber: Integer): Boolean;
var
  Locator, WMIService, Disks, Disk: OleVariant;
  Enum: IEnumVariant;
  Value: OleVariant;
  Fetched: Cardinal;
  MediaType, InterfaceType: string;
  InitResult: HRESULT;
begin
  Result := False;
  InitResult := CoInitializeEx(nil, COINIT_APARTMENTTHREADED);
  if Failed(InitResult) and (InitResult <> RPC_E_CHANGED_MODE) then
    Exit;
  try
    Locator := CreateOleObject('WbemScripting.SWbemLocator');
    WMIService := Locator.ConnectServer('.', 'root\CIMV2', '', '');
    Disks := WMIService.ExecQuery(Format(
      'SELECT MediaType, InterfaceType FROM Win32_DiskDrive WHERE Index=%d',
      [DiskNumber]));
    Enum := IUnknown(Disks._NewEnum) as IEnumVariant;
    if Enum.Next(1, Value, Fetched) = S_OK then
    begin
      try
        Disk := Value;
        MediaType := UpperCase(VarToStr(Disk.MediaType));
        InterfaceType := UpperCase(VarToStr(Disk.InterfaceType));
        Result := (Pos('REMOVABLE', MediaType) > 0) or
          (InterfaceType = 'USB');
      finally
        VarClear(Value);
      end;
    end;
  except
    // Fail closed when WMI cannot prove the target is removable/USB media.
    Result := False;
  end;
  if (InitResult = S_OK) or (InitResult = S_FALSE) then
    CoUninitialize;
end;

function IsDiskWriteAllowed(const Path: string; out Reason: string): Boolean;
var
  DiskNumber, SystemDiskNumber: Integer;
begin
  Result := False;
  Reason := '';
  if not ExtractPhysicalDiskNumber(Path, DiskNumber) then
  begin
    Reason := 'Invalid device path. Only PhysicalDrive0..99 paths are accepted.';
    Exit;
  end;
  if not GetSystemPhysicalDiskNumber(SystemDiskNumber) then
  begin
    Reason := 'Cannot determine the Windows system disk; refusing write access.';
    Exit;
  end;
  if DiskNumber = SystemDiskNumber then
  begin
    Reason := 'Writing to the Windows system disk is prohibited.';
    Exit;
  end;
  if not IsRemovablePhysicalDisk(DiskNumber) then
  begin
    Reason := 'Target is not verified by Windows as removable or USB media.';
    Exit;
  end;
  Result := True;
end;

// Ask the storage stack whether the media currently accepts writes.  This is
// distinct from opening the handle: CreateFile can succeed even when an SD
// adapter, card reader, or filter driver will reject the first WriteFile.
function IsDiskWritableWorker(DeviceHandle: THandle; out ErrorCode: DWORD): Boolean;
var
  BytesReturned: DWORD;
begin
  BytesReturned := 0;
  SetLastError(ERROR_SUCCESS);
  Result := DeviceIoControl(DeviceHandle, IOCTL_DISK_IS_WRITABLE,
    nil, 0, nil, 0, BytesReturned, nil);
  if Result then
    ErrorCode := ERROR_SUCCESS
  else
    ErrorCode := GetLastError;
end;

// Lock volume with elevated privileges
// Each handle is kept open in GWorkerCtx.VolumeLockHandles because
// FSCTL_LOCK_VOLUME releases that volume's lock as soon as its handle is closed.
function LockVolumeWorker(const VolumePath: string): Boolean;
var
  LockIndex: Integer;
  VolumeHandle: THandle;
  BytesReturned: DWORD;
  Retries: Integer;
begin
  Result := False;
  if not IsValidVolumePath(VolumePath) then
    Exit;
  LockIndex := Ord(UpCase(VolumePath[5])) - Ord('A');

  // Replace only a stale lock for this same volume. Locks belonging to other
  // letters on the physical disk must remain open.
  if GWorkerCtx.VolumeLockHandles[LockIndex] <> INVALID_HANDLE_VALUE then
  begin
    DeviceIoControl(GWorkerCtx.VolumeLockHandles[LockIndex], FSCTL_UNLOCK_VOLUME,
      nil, 0, nil, 0, BytesReturned, nil);
    CloseHandle(GWorkerCtx.VolumeLockHandles[LockIndex]);
    GWorkerCtx.VolumeLockHandles[LockIndex] := INVALID_HANDLE_VALUE;
  end;

  // Open volume with admin rights
  VolumeHandle := CreateFile(PChar(VolumePath), GENERIC_READ or GENERIC_WRITE,
    FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);

  if VolumeHandle = INVALID_HANDLE_VALUE then
    Exit;

  // Try to lock volume (retry up to 10 times)
  Retries := 0;
  while Retries < 10 do
  begin
    if DeviceIoControl(VolumeHandle, FSCTL_LOCK_VOLUME, nil, 0, nil, 0, BytesReturned, nil) then
    begin
      GWorkerCtx.VolumeLockHandles[LockIndex] := VolumeHandle;
      Result := True;
      Exit;
    end;
    Inc(Retries);
    Sleep(500);
  end;

  // All retries exhausted — close the handle
  CloseHandle(VolumeHandle);
end;

// Unlock volume using the same handle that was used to lock it
function UnlockVolumeWorker(const VolumePath: string): Boolean;
var
  BytesReturned: DWORD;
  LockIndex: Integer;
begin
  Result := False;
  if not IsValidVolumePath(VolumePath) then
    Exit;
  LockIndex := Ord(UpCase(VolumePath[5])) - Ord('A');

  if GWorkerCtx.VolumeLockHandles[LockIndex] = INVALID_HANDLE_VALUE then
    Exit;

  try
    Result := DeviceIoControl(GWorkerCtx.VolumeLockHandles[LockIndex],
      FSCTL_UNLOCK_VOLUME, nil, 0, nil, 0, BytesReturned, nil);
  finally
    CloseHandle(GWorkerCtx.VolumeLockHandles[LockIndex]);
    GWorkerCtx.VolumeLockHandles[LockIndex] := INVALID_HANDLE_VALUE;
  end;
end;

// Dismount volume using the handle that is already locked.
// FSCTL_DISMOUNT_VOLUME must be sent on the same handle that holds
// FSCTL_LOCK_VOLUME; opening a second handle will fail on Windows 10+.
function DismountVolumeWorker(const VolumePath: string): Boolean;
var
  BytesReturned: DWORD;
  LockIndex: Integer;
begin
  Result := False;
  if not IsValidVolumePath(VolumePath) then
    Exit;
  LockIndex := Ord(UpCase(VolumePath[5])) - Ord('A');
  if GWorkerCtx.VolumeLockHandles[LockIndex] = INVALID_HANDLE_VALUE then
    Exit;
  Result := DeviceIoControl(GWorkerCtx.VolumeLockHandles[LockIndex],
    FSCTL_DISMOUNT_VOLUME, nil, 0, nil, 0, BytesReturned, nil);
end;

// Get disk size
function GetPhysicalDiskSizeWorker(const DevicePath: string): Int64;
var
  h: THandle;
begin
  Result := 0;
  h := CreateFile(PChar(DevicePath), GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  if h <> INVALID_HANDLE_VALUE then
  begin
    try
      Result := GetDiskSize(h);
    finally
      CloseHandle(h);
    end;
  end;
end;

// Get WMI disk information
function FormatDiskSize(Bytes: Int64): string;
begin
  if Bytes >= 1073741824 then
    Result := FormatFloat('0.## GB', Bytes / 1073741824)
  else if Bytes >= 1048576 then
    Result := FormatFloat('0.## MB', Bytes / 1048576)
  else
    Result := IntToStr(Bytes) + ' B';
end;

function GetDiskInfoWMIWorker(DiskNumber: Integer): string;
var
  Locator, WMIService, DiskDrive, Disks: OleVariant;
  Query: string;
  Enum: IEnumVariant;
  Value: OleVariant;
  Fetched: Cardinal;
  PNPDeviceID, VID, PID: string;
  PosVID, PosPID: Integer;
  Result_: TStringList;
begin
  Result := '';
  Result_ := TStringList.Create;
  try
    CoInitializeEx(nil, COINIT_APARTMENTTHREADED);
    try
      // Connect to WMI
      Locator := CreateOleObject('WbemScripting.SWbemLocator');
      WMIService := Locator.ConnectServer('.', 'root\CIMV2', '', '');
      if VarIsNull(WMIService) or VarIsEmpty(WMIService) then
        Exit;

      // Query Win32_DiskDrive by disk number
      Query := Format('SELECT * FROM Win32_DiskDrive WHERE DeviceID="\\\\.\\PHYSICALDRIVE%d"', [DiskNumber]);
      Disks := WMIService.ExecQuery(Query);
      
      if VarIsNull(Disks) or VarIsEmpty(Disks) then
        Exit;

      // Get enumerator
      Enum := IUnknown(Disks._NewEnum) as IEnumVariant;
      
      // Iterate results
      while Enum.Next(1, Value, Fetched) = S_OK do
      begin
        try
          DiskDrive := Value;
          
          Result_.Add('=== Device Information ===');
          Result_.Add('');
          
          // Hardware
          Result_.Add('Hardware:');
          if not VarIsNull(DiskDrive.Model) then
            Result_.Add('  Model: ' + Trim(VarToStr(DiskDrive.Model)));
          if not VarIsNull(DiskDrive.Manufacturer) then
            Result_.Add('  Manufacturer: ' + Trim(VarToStr(DiskDrive.Manufacturer)));
          if not VarIsNull(DiskDrive.SerialNumber) then
            Result_.Add('  Serial Number: ' + Trim(VarToStr(DiskDrive.SerialNumber)));
          if not VarIsNull(DiskDrive.FirmwareRevision) then
            Result_.Add('  Firmware: ' + Trim(VarToStr(DiskDrive.FirmwareRevision)));
          if not VarIsNull(DiskDrive.Size) then
            Result_.Add('  Capacity: ' + FormatDiskSize(StrToInt64Def(VarToStr(DiskDrive.Size), 0)));
          
          Result_.Add('');
          
          // Connection
          Result_.Add('Connection:');
          if not VarIsNull(DiskDrive.InterfaceType) then
            Result_.Add('  Interface: ' + VarToStr(DiskDrive.InterfaceType));
          if not VarIsNull(DiskDrive.MediaType) then
            Result_.Add('  Media Type: ' + VarToStr(DiskDrive.MediaType));
          
          if not VarIsNull(DiskDrive.PNPDeviceID) then
          begin
            PNPDeviceID := VarToStr(DiskDrive.PNPDeviceID);
            Result_.Add('  Device ID: ' + PNPDeviceID);
            
            // Parse VID&PID for USB devices
            PosVID := Pos('VID_', UpperCase(PNPDeviceID));
            PosPID := Pos('PID_', UpperCase(PNPDeviceID));
            if (PosVID > 0) and (PosPID > 0) then
            begin
              VID := Copy(PNPDeviceID, PosVID + 4, 4);
              PID := Copy(PNPDeviceID, PosPID + 4, 4);
              Result_.Add('  USB VID:PID: ' + VID + ':' + PID);
            end;
          end;
          
          Result_.Add('');
          
          // Geometry
          if not VarIsNull(DiskDrive.BytesPerSector) and not VarIsNull(DiskDrive.SectorsPerTrack) then
          begin
            Result_.Add('Geometry:');
            Result_.Add('  Bytes per sector: ' + VarToStr(DiskDrive.BytesPerSector));
            Result_.Add('  Sectors per track: ' + VarToStr(DiskDrive.SectorsPerTrack));
            if not VarIsNull(DiskDrive.TracksPerCylinder) then
              Result_.Add('  Tracks per cylinder: ' + VarToStr(DiskDrive.TracksPerCylinder));
            if not VarIsNull(DiskDrive.TotalCylinders) then
              Result_.Add('  Total cylinders: ' + VarToStr(DiskDrive.TotalCylinders));
            if not VarIsNull(DiskDrive.TotalHeads) then
              Result_.Add('  Total heads: ' + VarToStr(DiskDrive.TotalHeads));
            if not VarIsNull(DiskDrive.TotalSectors) then
              Result_.Add('  Total sectors: ' + VarToStr(DiskDrive.TotalSectors));
            if not VarIsNull(DiskDrive.TotalTracks) then
              Result_.Add('  Total tracks: ' + VarToStr(DiskDrive.TotalTracks));
          end;
          
          Result_.Add('');
          Result_.Add('===========================');
          
        finally
          VarClear(Value);
        end;
      end;
      
    finally
      CoUninitialize;
    end;
    
    Result := Result_.Text;
  finally
    Result_.Free;
  end;
end;

// Run the same MBR/GPT/filesystem-aware analyzer used by the standard GUI,
// while keeping physical-device access inside the privileged worker/service.
function GetPartitionsInfo(const DevicePath: string; DiskSize: Int64): string;
var
  Analyzer: TPartitionAnalyzer;
  Collector: TPartitionLogCollector;
begin
  Collector := TPartitionLogCollector.Create;
  try
    try
      Analyzer := TPartitionAnalyzer.Create(Collector.HandleLog);
      try
        Analyzer.ShowAllPartitions(DevicePath, DiskSize);
        Result := Collector.Text;
      finally
        Analyzer.Free;
      end;
    except
      on E: Exception do
        Result := 'ERROR: Partition analysis failed: ' + E.Message;
    end;
  finally
    Collector.Free;
  end;
end;

// Process commands in persistent mode
procedure ProcessPersistentCommands(Pipe: TIPCPipeServer);
var
  MsgType: TIPCMessageType;
  Data: string;
  Cmd: string;
  Params: TStringList;
  Response: string;
  DiskNum: Integer;
  DiskPath: string;
  DiskSize: Int64;
  BytesWritten: DWORD;
  DataBytes: DWORD;
  ExpectedDataBytes: DWORD;
  LastErrorCode: DWORD;
  BytesRead: DWORD;
  BlockSz: Int64;
  ReadBuf: Pointer;
  WriteBuf: Pointer;
  ReadData: string;
  SkipAutoResponse: Boolean;
begin
  Params := TStringList.Create;
  try
    while True do
    begin
      // Wait for command from GUI
      if not Pipe.ReceiveMessage(MsgType, Data, 1000) then
      begin
        // Check if pipe still connected
        if not Pipe.Connected then
          Break;
        Continue;
      end;
      
      case MsgType of
        ipcCommand:
          begin
            // Parse command: "COMMAND|param1|param2|..."
            Params.Clear;
            Params.Delimiter := '|';
            Params.DelimitedText := Data;
            
            if Params.Count = 0 then
              Continue;
            
            Cmd := UpperCase(Params[0]);
            Response := '';
            SkipAutoResponse := False;
            
            try
              if Cmd = 'GETDISKINFO' then
              begin
                // Get WMI disk information
                if Params.Count >= 2 then
                begin
                  DiskNum := StrToIntDef(Params[1], -1);
                  if DiskNum >= 0 then
                    Response := GetDiskInfoWMIWorker(DiskNum)
                  else
                    Response := 'ERROR: Invalid disk number';
                end
                else
                  Response := 'ERROR: Missing disk number parameter';
              end
              else if Cmd = 'GETPARTITIONS' then
              begin
                // Get partition table information
                if Params.Count >= 3 then
                begin
                  DiskPath := Params[1];
                  DiskSize := StrToInt64Def(Params[2], 0);
                  if not IsValidDevicePath(DiskPath) then
                    Response := 'ERROR: Invalid physical device path'
                  else if DiskSize > 0 then
                    Response := GetPartitionsInfo(DiskPath, DiskSize)
                  else
                    Response := 'ERROR: Invalid disk size';
                end
                else
                  Response := 'ERROR: Missing parameters';
              end
              else if Cmd = 'GETDISKSIZE' then
              begin
                // Get physical disk size
                if Params.Count >= 2 then
                begin
                  DiskPath := Params[1];
                  if not IsValidDevicePath(DiskPath) then
                    Response := 'ERROR: Invalid physical device path'
                  else
                  begin
                    DiskSize := GetPhysicalDiskSizeWorker(DiskPath);
                    Response := IntToStr(DiskSize);
                  end;
                end
                else
                  Response := 'ERROR: Missing device path';
              end
              else if Cmd = 'PING' then
              begin
                // Keep-alive ping
                Response := 'PONG';
              end
              else if Cmd = 'LOCKVOLUME' then
              begin
                // Lock volume with elevated privileges
                if Params.Count >= 2 then
                begin
                  if not IsValidVolumePath(Params[1]) then
                    Response := 'ERROR: Invalid volume path.'
                  else if IsSystemVolumePath(Params[1]) then
                    Response := 'ERROR: Locking the Windows system volume is prohibited.'
                  else if LockVolumeWorker(Params[1]) then
                    Response := 'OK'
                  else
                    Response := 'ERROR: Failed to lock volume';
                end
                else
                  Response := 'ERROR: Missing volume path';
              end
              else if Cmd = 'UNLOCKVOLUME' then
              begin
                // Unlock volume with elevated privileges
                if Params.Count >= 2 then
                begin
                  if UnlockVolumeWorker(Params[1]) then
                    Response := 'OK'
                  else
                    Response := 'ERROR: Failed to unlock volume';
                end
                else
                  Response := 'ERROR: Missing volume path';
              end
              else if Cmd = 'DISMOUNTVOLUME' then
              begin
                // Dismount volume with elevated privileges
                if Params.Count >= 2 then
                begin
                  if not IsValidVolumePath(Params[1]) then
                    Response := 'ERROR: Invalid volume path.'
                  else if IsSystemVolumePath(Params[1]) then
                    Response := 'ERROR: Dismounting the Windows system volume is prohibited.'
                  else if DismountVolumeWorker(Params[1]) then
                    Response := 'OK'
                  else
                    Response := 'ERROR: Failed to dismount volume';
                end
                else
                  Response := 'ERROR: Missing volume path';
              end
              else if Cmd = 'OPENDEVICE' then
              begin
                // Open physical device for writing (service runs as LOCAL SYSTEM)
                if Params.Count >= 2 then
                begin
                  // Enforce policy in the privileged process. Never trust the GUI
                  // to filter out the Windows system disk or fixed internal disks.
                  if not IsDiskWriteAllowed(Params[1], Response) then
                  begin
                    Response := 'ERROR: ' + Response;
                  end
                  else
                  begin
                    // Close previous handle if still open
                    if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                    begin
                      CloseHandle(GWorkerCtx.DeviceHandle);
                      GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
                    end;

                    // Preserve the caller's validated raw-device namespace. The
                    // direct writer successfully uses \\?\PhysicalDriveN; changing
                    // it only in the service can route the request through a
                    // different storage-filter path.
                    DiskPath := Params[1];

                    if EnablePrivilegeWorker('SeManageVolumePrivilege', LastErrorCode) then
                      GWorkerCtx.PrivilegeStatus := 'SeManageVolume=enabled'
                    else
                      GWorkerCtx.PrivilegeStatus := 'SeManageVolume=failed (Win32 error '
                        + IntToStr(LastErrorCode) + ')';
                    if EnablePrivilegeWorker('SeRestorePrivilege', LastErrorCode) then
                      GWorkerCtx.PrivilegeStatus := GWorkerCtx.PrivilegeStatus
                        + '; SeRestore=enabled'
                    else
                      GWorkerCtx.PrivilegeStatus := GWorkerCtx.PrivilegeStatus
                        + '; SeRestore=failed (Win32 error '
                        + IntToStr(LastErrorCode) + ')';

                    // Use the same raw-disk access requested by the direct
                    // writer. A write-only raw handle can be accepted by
                    // CreateFile and later rejected by a storage filter.
                    GWorkerCtx.DeviceHandle := CreateFile(
                      PChar(DiskPath),
                      GENERIC_READ or GENERIC_WRITE,
                      0,
                      nil,
                      OPEN_EXISTING,
                      FILE_ATTRIBUTE_NORMAL,
                      0
                    );

                    if GWorkerCtx.DeviceHandle = INVALID_HANDLE_VALUE then
                      Response := 'ERROR: Failed to open device. Error: '
                        + SysErrorMessage(GetLastError)
                    else if not IsDiskWritableWorker(GWorkerCtx.DeviceHandle,
                      LastErrorCode) then
                    begin
                      CloseHandle(GWorkerCtx.DeviceHandle);
                      GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
                      if LastErrorCode = ERROR_WRITE_PROTECT then
                        Response := 'ERROR: Target media is write-protected (Win32 error 19). '
                          + 'Check the SD-card adapter lock switch or replace the media.'
                      else if LastErrorCode = ERROR_ACCESS_DENIED then
                        Response := 'ERROR: The storage driver denied the writable-media probe '
                          + '(Win32 error 5). This is not a GUI or service-account permission issue.'
                      else if (LastErrorCode = ERROR_INVALID_FUNCTION) or
                              (LastErrorCode = ERROR_NOT_SUPPORTED) then
                      begin
                        // Some USB card readers do not implement this optional
                        // IOCTL. The actual WriteFile remains the authority.
                        GWorkerCtx.DeviceHandle := CreateFile(PChar(DiskPath),
                          GENERIC_READ or GENERIC_WRITE,
                          0, nil,
                          OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
                        if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                        begin
                          GWorkerCtx.TotalBytesWritten := 0;
                          GWorkerCtx.WriteDiagnostics := BuildWriteDiagnostics(
                            GWorkerCtx.DeviceHandle, DiskPath);
                          Response := 'OK: Raw-write diagnostics: '
                            + GWorkerCtx.WriteDiagnostics;
                        end
                        else
                          Response := 'ERROR: Failed to reopen device after writable-media probe. Error: '
                            + SysErrorMessage(GetLastError);
                      end
                      else
                        Response := 'ERROR: Writable-media probe failed (Win32 error '
                          + IntToStr(LastErrorCode) + '): ' + SysErrorMessage(LastErrorCode);
                    end
                    else
                    begin
                      GWorkerCtx.TotalBytesWritten := 0;
                      GWorkerCtx.WriteDiagnostics := BuildWriteDiagnostics(
                        GWorkerCtx.DeviceHandle, DiskPath);
                      Response := 'OK: Raw-write diagnostics: '
                        + GWorkerCtx.WriteDiagnostics;
                    end;
                  end;
                end
                else
                  Response := 'ERROR: Missing device path parameter';
              end
              else if Cmd = 'OPENDEVICEREAD' then
              begin
                // Open physical device for reading (service runs as LOCAL SYSTEM)
                if Params.Count >= 2 then
                begin
                  // Security: only allow \\.\ PhysicalDriveN paths
                  if not IsValidDevicePath(Params[1]) then
                  begin
                    Response := 'ERROR: Invalid device path. Only \\.\PhysicalDriveN paths are accepted.';
                  end
                  else
                  begin
                    if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                    begin
                      CloseHandle(GWorkerCtx.DeviceHandle);
                      GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
                    end;

                    GWorkerCtx.DeviceHandle := CreateFile(
                      PChar(Params[1]),
                      GENERIC_READ,
                      FILE_SHARE_READ,
                      nil,
                      OPEN_EXISTING,
                      FILE_ATTRIBUTE_NORMAL,
                      0
                    );

                    if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                      Response := 'OK'
                    else
                      Response := 'ERROR: Failed to open device for reading. Error: '
                        + SysErrorMessage(GetLastError);
                  end;
                end
                else
                  Response := 'ERROR: Missing device path parameter';
              end
              else if Cmd = 'READBLOCK' then
              begin
                // Read one block from the open device handle and send it as ipcData.
                // The caller must have called OPENDEVICEREAD first.
                // Response is sent directly via ipcData / ipcCompleted — no ipcResponse.
                SkipAutoResponse := True;
                if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                begin
                  if Params.Count >= 2 then
                    BlockSz := StrToInt64Def(Params[1], 512)
                  else
                    BlockSz := 512;

                  if (BlockSz < IPC_MIN_IO_BLOCK_SIZE) or
                    (BlockSz > IPC_MAX_IO_BLOCK_SIZE) then
                  begin
                    SkipAutoResponse := False;
                    Response := Format('ERROR: Block size must be between %d and %d bytes.',
                      [IPC_MIN_IO_BLOCK_SIZE, IPC_MAX_IO_BLOCK_SIZE]);
                  end
                  else
                  begin
                    GetMem(ReadBuf, Integer(BlockSz));
                    try
                      BytesRead := 0;
                      if ReadFile(GWorkerCtx.DeviceHandle, ReadBuf^, DWORD(BlockSz), BytesRead, nil) then
                      begin
                        if BytesRead > 0 then
                        begin
                          SetLength(ReadData, BytesRead);
                          Move(ReadBuf^, ReadData[1], BytesRead);
                          Pipe.SendMessage(ipcData, ReadData);
                        end
                        else
                          Pipe.SendMessage(ipcCompleted, 'EOF');
                      end
                      else
                      begin
                        // Send error as ipcResponse so caller's ReceiveMessage loop can detect it
                        Pipe.SendMessage(ipcResponse,
                          'ERROR: ReadFile failed: ' + SysErrorMessage(GetLastError));
                      end;
                    finally
                      FreeMem(ReadBuf);
                    end;
                  end;
                end
                else
                begin
                  SkipAutoResponse := False;
                  Response := 'ERROR: Device not opened. Send OPENDEVICEREAD first.';
                end;
              end
              else if Cmd = 'WRITEDATA' then
              begin
                // Write binary data block to device
                // After this command, the client sends ipcData message(s)
                // We need to read the next message from the pipe
                if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                begin
                  if Params.Count < 2 then
                  begin
                    Response := 'ERROR: Missing byte count for write block';
                    Pipe.SendMessage(ipcResponse, Response);
                    Continue;
                  end;
                  ExpectedDataBytes := StrToIntDef(Params[1], 0);
                  if (ExpectedDataBytes = 0) or
                     (ExpectedDataBytes > IPC_MAX_IO_BLOCK_SIZE) then
                  begin
                    Response := 'ERROR: Invalid write-block byte count: ' + Params[1];
                    Pipe.SendMessage(ipcResponse, Response);
                    Continue;
                  end;
                  // Send acknowledgment that we're ready for data
                  Pipe.SendMessage(ipcResponse, 'READY');
                  
                  // Read the next message which should be ipcData
                  if Pipe.ReceiveMessage(MsgType, Data, 60000) then
                  begin
                    if MsgType = ipcData then
                    begin
                      // Write binary data to device
                      if Length(Data) > 0 then
                      begin
                        // IPC transports raw bytes packed in a Unicode string.
                        // The command carries the original byte count: do not
                        // write Length(Data) * SizeOf(Char), which includes
                        // padding and used to double every 4 MiB block.
                        BytesWritten := 0;
                        DataBytes := ExpectedDataBytes;
                        if DataBytes > DWORD(Length(Data) * SizeOf(Char)) then
                        begin
                          Response := 'ERROR: Write payload is shorter than its declared byte count';
                          Pipe.SendMessage(ipcResponse, Response);
                          Continue;
                        end;
                        GetMem(WriteBuf, DataBytes);
                        try
                          Move(Data[1], WriteBuf^, DataBytes);
                          if WriteFile(GWorkerCtx.DeviceHandle, WriteBuf^, DataBytes, BytesWritten, nil) then
                          begin
                            GWorkerCtx.TotalBytesWritten := GWorkerCtx.TotalBytesWritten + BytesWritten;
                            if BytesWritten = DataBytes then
                              Response := 'OK:' + IntToStr(BytesWritten)
                            else
                              Response := 'ERROR: Partial write at offset '
                                + IntToStr(GWorkerCtx.TotalBytesWritten - BytesWritten)
                                + '. Written: ' + IntToStr(BytesWritten) + ' of '
                                + IntToStr(DataBytes);
                          end
                          else
                          begin
                            LastErrorCode := GetLastError;
                            Response := 'ERROR: WriteFile failed at offset '
                              + IntToStr(GWorkerCtx.TotalBytesWritten)
                              + ' (Win32 error '
                              + IntToStr(LastErrorCode) + '): '
                              + SysErrorMessage(LastErrorCode) + '. Diagnostics: '
                              + GWorkerCtx.WriteDiagnostics;
                          end;
                        finally
                          FreeMem(WriteBuf);
                        end;
                      end
                      else
                        Response := 'ERROR: Empty data block';
                    end
                    else if MsgType = ipcCompleted then
                    begin
                      // End of data stream signal
                      Response := 'COMPLETE';
                    end
                    else
                      Response := 'ERROR: Expected ipcData, got ' + IntToStr(Ord(MsgType));
                  end
                  else
                    Response := 'ERROR: Timeout waiting for data block';
                end
                else
                  Response := 'ERROR: Device not opened. Send OPENDEVICE first.';
              end
              else if Cmd = 'CLOSEDEVICE' then
              begin
                // Close device handle
                if GWorkerCtx.DeviceHandle <> INVALID_HANDLE_VALUE then
                begin
                  if FlushFileBuffers(GWorkerCtx.DeviceHandle) then
                    Response := 'OK: Raw disk handle flushed and closed.'
                  else
                  begin
                    LastErrorCode := GetLastError;
                    Response := 'ERROR: FlushFileBuffers failed (Win32 error ' +
                      IntToStr(LastErrorCode) + '): ' + SysErrorMessage(LastErrorCode);
                  end;
                  CloseHandle(GWorkerCtx.DeviceHandle);
                  GWorkerCtx.DeviceHandle := INVALID_HANDLE_VALUE;
                end
                else
                  Response := 'OK'; // Already closed
              end
              else
                Response := 'ERROR: Unknown command: ' + Cmd;
                
            except
              on E: Exception do
                Response := 'ERROR: ' + E.Message;
            end;

            // Send response (READBLOCK sends its own response via ipcData/ipcCompleted)
            if not SkipAutoResponse then
              Pipe.SendMessage(ipcResponse, Response);
          end;
          
        ipcShutdown:
          begin
            // Shutdown request from GUI
            Pipe.SendMessage(ipcResponse, 'OK');
            Break;
          end;
          
        ipcCancel:
          begin
            // Ignore cancel in command mode
          end;
      end;
    end;
  finally
    Params.Free;
    CloseWorkerContextHandles;
  end;
end;

initialization
  InitializeWorkerContext;

finalization
  CloseWorkerContextHandles;

end.
