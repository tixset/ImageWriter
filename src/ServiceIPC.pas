{******************************************************************************}
{                                                                              }
{  ImageWriter - Service IPC Client Unit                                      }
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
{    Client-side IPC communication with ImageWriter Pro Service.              }
{    Provides high-level functions for GUI to request privileged operations   }
{    without UAC prompts. Manages service lifecycle (start/stop).             }
{                                                                              }
{******************************************************************************}

unit ServiceIPC;

interface

uses
  Windows, SysUtils, Classes;

const
  // IMPORTANT: Service runs in Session 0 (isolated), GUI runs in Session 1.
  // Named Pipe MUST use Global\ prefix for cross-session communication.
  // This matches the pipe name used by ImageWriterSvc.exe.
  SERVICE_PIPE_NAME = '\\.\pipe\Global\ImageWriterPro_Service';

type
  TWriteProgressEvent = procedure(BytesWritten: Int64) of object;

  TServiceClient = class
  private
    FPipe: TObject;  // TIPCPipeClient, but declared as TObject to avoid IFDEF in interface
    FConnected: Boolean;
    FLastError: string;
    FOnProgress: TWriteProgressEvent;
    FCancelRequested: Boolean;
  public
    constructor Create;
    destructor Destroy; override;
    function Connect: Boolean;
    procedure Disconnect;
    property Connected: Boolean read FConnected;
    property LastError: string read FLastError;
    function SendCommand(const Command: string; out Response: string;
      TimeoutMS: DWORD = 30000): Boolean;
    function Ping: Boolean;
    class function EnsureServiceRunning: Boolean;
    class function EnsureServiceRunningElevated: Boolean; // UAC-elevated start fallback
    class function IsServiceAvailable: Boolean;
    class function StartServiceIfInstalled: Boolean;
    // Write data to physical device via service (no UAC required)
    // Opens device, streams data blocks via IPC, closes device
    function WriteToDevice(const DevicePath: string; Data: TStream; BlockSize: Int64): Boolean;
    // Read data from physical device via service (no UAC required)
    function ReadFromDevice(const DevicePath: string; Data: TStream; BlockSize: Int64;
      TotalSize: Int64): Boolean;
    // Signal the active WriteToDevice loop to abort at the next block boundary
    procedure RequestCancel;
    // Called after each block is written; use for progress updates
    property OnProgress: TWriteProgressEvent read FOnProgress write FOnProgress;
  end;

implementation

{$IFDEF IMAGEWRITER_PRO}
uses
  IPCPipe, WinSvc, ShellAPI, SecurityUtils;

// Redeclare StartService - Unicode variant (Delphi 12: Char = WideChar)
function ServiceStart(hService: SC_HANDLE; dwNumServiceArgs: DWORD;
  lpServiceArgVectors: Pointer): BOOL; stdcall; external 'advapi32.dll' name 'StartServiceW';

{ TServiceClient }

constructor TServiceClient.Create;
begin
  inherited Create;
  FPipe := TIPCPipeClient.Create(SERVICE_PIPE_NAME);
  FConnected := False;
  FLastError := '';
end;

destructor TServiceClient.Destroy;
begin
  Disconnect;
  if Assigned(FPipe) then
    FPipe.Free;
  inherited;
end;

function TServiceClient.Connect: Boolean;
var
  ActualExecutable: string;
  ExpectedExecutable: string;
begin
  FLastError := '';
  if FConnected then
  begin
    Result := Ping;
    if not Result then
      Disconnect;
    Exit;
  end;

  // Fail before opening the pipe when this portable copy can never pass the
  // service-side executable authentication. This also makes the diagnostic
  // deterministic: DisconnectNamedPipe may discard an unread rejection frame.
  ActualExecutable := ExpandFileName(ParamStr(0));
  ExpectedExecutable := ExpandFileName(GetProtectedInstallPath + 'ImageWriterPro.exe');
  if CompareText(ActualExecutable, ExpectedExecutable) <> 0 then
  begin
    FLastError := 'Access denied. Start ImageWriter Pro from the protected installation path: ' +
      ExpectedExecutable + '. Current executable: ' + ActualExecutable;
    Result := False;
    Exit;
  end;

  if not TIPCPipeClient(FPipe).Connect(3000) then
  begin
    FLastError := 'The service pipe is not available.';
    Result := False;
    Exit;
  end;

  FConnected := True;
  // A pipe handle alone does not mean that the service accepted this client.
  // PING completes service-side executable authentication and detects an
  // immediately rejected portable/unprotected GUI before startup reports success.
  Result := Ping;
  if not Result then
  begin
    if FLastError = '' then
      FLastError := 'The service rejected the connection or did not answer PING.';
    Disconnect;
  end;
end;

procedure TServiceClient.Disconnect;
begin
  if Assigned(FPipe) then
    TIPCPipeClient(FPipe).Disconnect;
  FConnected := False;
end;

procedure TServiceClient.RequestCancel;
begin
  FCancelRequested := True;
end;

function TServiceClient.SendCommand(const Command: string; out Response: string;
  TimeoutMS: DWORD): Boolean;
var
  MsgType: TIPCMessageType;
  Data: string;
  TimeoutStart: Cardinal;
begin
  Result := False;
  Response := '';
  FLastError := '';

  if not FConnected then
  begin
    FLastError := 'Service client is not connected.';
    Exit;
  end;

  if not TIPCPipeClient(FPipe).SendMessage(ipcCommand, Command) then
  begin
    FLastError := 'The service connection was closed while sending a command.';
    Disconnect;
    Exit;
  end;

  TimeoutStart := GetTickCount;
  while True do
  begin
    if TIPCPipeClient(FPipe).ReceiveMessage(MsgType, Data, 100) then
    begin
      case MsgType of
        ipcResponse:
          begin
            Response := Data;
            Result := True;
            Break;
          end;
        ipcError:
          begin
            Response := 'ERROR: ' + Data;
            FLastError := Data;
            Break;
          end;
        ipcLog:
          begin
            // Silently consume log messages
          end;
      end;
    end;

    if not TIPCPipeClient(FPipe).Connected then
    begin
      FConnected := False;
      if FLastError = '' then
        FLastError := 'The service closed the connection.';
      Break;
    end;

    if GetTickCount - TimeoutStart > TimeoutMS then
    begin
      Response := 'ERROR: Command timeout';
      FLastError := 'The service command timed out.';
      Break;
    end;
  end;
end;

function TServiceClient.Ping: Boolean;
var
  Response: string;
begin
  Result := SendCommand('PING', Response, 3000) and (Response = 'PONG');
end;

function TServiceClient.WriteToDevice(const DevicePath: string; Data: TStream;
  BlockSize: Int64): Boolean;
var
  CloseResponse, Response: string;
  Buffer: Pointer;
  BytesRead: DWORD;
  TotalProcessed: Int64;
  MsgType: TIPCMessageType;
  DataStr: string;
  ReachedEOF: Boolean;
  WriteError: string;
begin
  Result := False;
  FLastError := '';

  if not FConnected then
  begin
    FLastError := 'Service client is not connected.';
    Exit;
  end;

  if (BlockSize < IPC_MIN_IO_BLOCK_SIZE) or
     (BlockSize > IPC_MAX_IO_BLOCK_SIZE) then
  begin
    FLastError := Format('Invalid write block size: %d bytes.', [BlockSize]);
    Exit;
  end;

  // Step 1: Open device via service
  if not SendCommand('OPENDEVICE|' + DevicePath, Response) then
    Exit;

  if Copy(Response, 1, 2) <> 'OK' then
  begin
    FLastError := Response;
    Exit;
  end;

  FCancelRequested := False;

  // Step 2: stream until EOF. Decompressing streams such as XZ deliberately
  // report Size=-1 and do not support Position/Seek.
  GetMem(Buffer, BlockSize);
  try
    TotalProcessed := 0;
    ReachedEOF := False;
    while not FCancelRequested do
    begin
      // Read block from source stream
      try
        BytesRead := Data.Read(Buffer^, BlockSize);
      except
        on E: Exception do
        begin
          FLastError := 'Failed to read the decompressed stream: ' + E.Message;
          Break;
        end;
      end;
      if BytesRead = 0 then
      begin
        ReachedEOF := True;
        Break;
      end;

      // Send WRITEDATA command
      if not SendCommand('WRITEDATA', Response) then
        Break;

      // Wait for READY response
      if Response <> 'READY' then
      begin
        FLastError := 'Service rejected a write block: ' + Response;
        Break;
      end;

      // Send binary data block as ipcData
      SetLength(DataStr, BytesRead);
      Move(Buffer^, DataStr[1], BytesRead);

      if not TIPCPipeClient(FPipe).SendMessage(ipcData, DataStr) then
      begin
        FLastError := 'The service connection closed while sending a data block.';
        Break;
      end;

      // Wait for write confirmation
      if not TIPCPipeClient(FPipe).ReceiveMessage(MsgType, Response, 30000) then
      begin
        FLastError := 'Timed out waiting for the service to write a data block.';
        Break;
      end;

      if MsgType <> ipcResponse then
      begin
        FLastError := 'Unexpected service response while writing data.';
        Break;
      end;

      if Copy(Response, 1, 2) <> 'OK' then
      begin
        FLastError := Response;
        Break;
      end;

      Inc(TotalProcessed, BytesRead);

      // Notify progress (allows UI update); caller may set FCancelRequested via RequestCancel
      if Assigned(FOnProgress) then
        FOnProgress(TotalProcessed);

      if FCancelRequested then
        Break;
    end;
  finally
    FreeMem(Buffer);
  end;

  // Step 3: Close device
  // SendCommand clears FLastError, so preserve the actual streaming failure
  // while still making a best-effort attempt to flush and close the device.
  WriteError := FLastError;
  if not SendCommand('CLOSEDEVICE', CloseResponse) then
  begin
    if WriteError = '' then
      WriteError := FLastError;
  end
  else if (Copy(CloseResponse, 1, 2) <> 'OK') and (WriteError = '') then
    WriteError := CloseResponse;
  FLastError := WriteError;

  Result := (TotalProcessed > 0) and ReachedEOF and not FCancelRequested;
  if not Result and (FLastError = '') then
  begin
    if FCancelRequested then
      FLastError := 'Write cancelled by user.'
    else if TotalProcessed = 0 then
      FLastError := 'The decompressed stream produced no data.'
    else
      FLastError := 'The data stream ended without a clean EOF.';
  end;
end;

function TServiceClient.ReadFromDevice(const DevicePath: string; Data: TStream;
  BlockSize: Int64; TotalSize: Int64): Boolean;
var
  Response: string;
  MsgType: TIPCMessageType;
  DataStr: string;
  TotalRead: Int64;
begin
  Result := False;

  if not FConnected then
    Exit;

  FCancelRequested := False;

  // Step 1: Open device for reading via service
  if not SendCommand('OPENDEVICEREAD|' + DevicePath, Response) then
    Exit;

  if Copy(Response, 1, 2) <> 'OK' then
    Exit;

  // Step 2: Stream blocks from service to output stream
  TotalRead := 0;
  while (TotalSize <= 0) or (TotalRead < TotalSize) do
  begin
    // Request next block from service
    if not TIPCPipeClient(FPipe).SendMessage(ipcCommand,
        'READBLOCK|' + IntToStr(BlockSize)) then
      Break;

    // Service responds with ipcData (block), ipcCompleted (EOF), or ipcResponse (error)
    if not TIPCPipeClient(FPipe).ReceiveMessage(MsgType, DataStr, 30000) then
      Break;

    case MsgType of
      ipcData:
        begin
          if Length(DataStr) = 0 then
            Break;
          Data.Write(DataStr[1], Length(DataStr));
          Inc(TotalRead, Length(DataStr));

          if Assigned(FOnProgress) then
            FOnProgress(TotalRead);

          if FCancelRequested then
            Break;
        end;

      ipcCompleted:
        begin
          // EOF reached — only mark success if we read something and were not cancelled
          Result := (TotalRead > 0) and not FCancelRequested;
          Break;
        end;

      ipcResponse:
        begin
          // Error or unexpected response from service
          Break;
        end;
    end;
  end;

  // Step 3: Close device
  SendCommand('CLOSEDEVICE', Response);
  // Result was set in ipcCompleted handler; partial reads without clean EOF stay False
end;

class function TServiceClient.EnsureServiceRunning: Boolean;
var
  SCManager: SC_HANDLE;
  ServiceHandle: SC_HANDLE;
  Status: SERVICE_STATUS;
begin
  Result := False;

  SCManager := OpenSCManager(nil, nil, SC_MANAGER_CONNECT);
  if SCManager = 0 then
    Exit;

  try
    ServiceHandle := OpenService(SCManager, PChar('ImageWriterProSvc'),
      SERVICE_QUERY_STATUS);
    if ServiceHandle = 0 then
      Exit;

    try
      if QueryServiceStatus(ServiceHandle, Status) then
      begin
        Result := Status.dwCurrentState = SERVICE_RUNNING;
      end;
    finally
      CloseServiceHandle(ServiceHandle);
    end;
  finally
    CloseServiceHandle(SCManager);
  end;
end;

class function TServiceClient.IsServiceAvailable: Boolean;
var
  Client: TServiceClient;
begin
  Result := False;
  Client := TServiceClient.Create;
  try
    if Client.Connect then
    begin
      Result := Client.Ping;
      Client.Disconnect;
    end;
  finally
    Client.Free;
  end;
end;

class function TServiceClient.EnsureServiceRunningElevated: Boolean;
// Called when StartServiceIfInstalled hits ACCESS_DENIED (non-admin process).
// Launches ImageWriterPro.exe --install with runas (UAC prompt) which handles
// both "create service" and "start existing stopped service" cases.
var
  sei: TShellExecuteInfo;
  WaitResult: DWORD;
  WaitCount: Integer;
begin
  Result := False;

  FillChar(sei, SizeOf(sei), 0);
  sei.cbSize := SizeOf(sei);
  sei.fMask  := SEE_MASK_FLAG_DDEWAIT or SEE_MASK_FLAG_NO_UI or SEE_MASK_NOCLOSEPROCESS;
  sei.lpVerb := 'runas';
  sei.lpFile := PChar(ParamStr(0));     // ImageWriterPro.exe
  sei.lpParameters := '--install';
  sei.nShow  := SW_HIDE;

  if not ShellExecuteEx(@sei) then
    Exit; // User cancelled UAC or other error

  // Wait up to 30 s for the elevated install to complete
  WaitResult := WaitForSingleObject(sei.hProcess, 30000);
  CloseHandle(sei.hProcess);
  if WaitResult <> WAIT_OBJECT_0 then
    Exit;

  // Poll for service running (up to 10 seconds after elevation)
  WaitCount := 0;
  while WaitCount < 10 do
  begin
    if IsServiceAvailable then
    begin
      Result := True;
      Exit;
    end;
    Sleep(1000);
    Inc(WaitCount);
  end;
end;

class function TServiceClient.StartServiceIfInstalled: Boolean;
var
  SCManager: SC_HANDLE;
  ServiceHandle: SC_HANDLE;
  StartHandle: SC_HANDLE;
  Status: SERVICE_STATUS;
  WaitCount: Integer;
  LastErr: DWORD;
begin
  Result := False;

  // Open SCM with SC_MANAGER_CONNECT (minimal access, works from non-elevated process)
  SCManager := OpenSCManager(nil, nil, SC_MANAGER_CONNECT);
  if SCManager = 0 then
    Exit;

  try
    // Step 1: Open service with SERVICE_QUERY_STATUS only (works without admin rights)
    ServiceHandle := OpenService(SCManager, PChar('ImageWriterProSvc'),
      SERVICE_QUERY_STATUS);
    if ServiceHandle = 0 then
    begin
      // Service is not installed (or access denied even for query - unlikely)
      Exit;
    end;

    try
      // Check current service state
      if not QueryServiceStatus(ServiceHandle, Status) then
        Exit;

      // If already running, success (no need for SERVICE_START access)
      if Status.dwCurrentState = SERVICE_RUNNING then
      begin
        Result := True;
        Exit;
      end;

      // If service is stopped or stop-pending, try to start it
      if (Status.dwCurrentState = SERVICE_STOPPED) or
         (Status.dwCurrentState = SERVICE_STOP_PENDING) then
      begin
        // Step 2: Open service with SERVICE_START access (may fail without admin rights)
        StartHandle := OpenService(SCManager, PChar('ImageWriterProSvc'),
          SERVICE_START);
        if StartHandle = 0 then
        begin
          // Access denied — launch ourselves elevated to trigger the install/start path
          if GetLastError = ERROR_ACCESS_DENIED then
          begin
            CloseServiceHandle(ServiceHandle);
            CloseServiceHandle(SCManager);
            Result := TServiceClient.EnsureServiceRunningElevated;
            Exit;
          end;
          Exit;
        end;

        try
          // Try to start the service
          if not ServiceStart(StartHandle, 0, nil) then
          begin
            LastErr := GetLastError;
            // If already running (race condition), that's fine
            if LastErr <> ERROR_SERVICE_ALREADY_RUNNING then
              Exit;
          end;

          // Wait for service to reach RUNNING state (up to 30 seconds)
          WaitCount := 0;
          while WaitCount < 30 do
          begin
            Sleep(1000);
            Inc(WaitCount);
            if QueryServiceStatus(ServiceHandle, Status) then
            begin
              if Status.dwCurrentState = SERVICE_RUNNING then
              begin
                Result := True;
                Exit;
              end;
              if Status.dwCurrentState = SERVICE_STOPPED then
                Break; // Service failed to start
            end;
          end;
        finally
          CloseServiceHandle(StartHandle);
        end;
      end;
    finally
      CloseServiceHandle(ServiceHandle);
    end;
  finally
    CloseServiceHandle(SCManager);
  end;
end;

{$ELSE}

{ TServiceClient - stub implementation for non-Pro builds }

constructor TServiceClient.Create;
begin
  inherited Create;
  FPipe := nil;
  FConnected := False;
  FLastError := '';
end;

destructor TServiceClient.Destroy;
begin
  inherited;
end;

function TServiceClient.Connect: Boolean;
begin
  Result := False;
end;

procedure TServiceClient.Disconnect;
begin
end;

procedure TServiceClient.RequestCancel;
begin
end;

function TServiceClient.SendCommand(const Command: string; out Response: string;
  TimeoutMS: DWORD): Boolean;
begin
  Response := 'ERROR: Service not available in this version';
  Result := False;
end;

function TServiceClient.Ping: Boolean;
begin
  Result := False;
end;

class function TServiceClient.EnsureServiceRunning: Boolean;
begin
  Result := False;
end;

class function TServiceClient.EnsureServiceRunningElevated: Boolean;
begin
  Result := False;
end;

class function TServiceClient.IsServiceAvailable: Boolean;
begin
  Result := False;
end;

class function TServiceClient.StartServiceIfInstalled: Boolean;
begin
  Result := False;
end;

function TServiceClient.WriteToDevice(const DevicePath: string; Data: TStream;
  BlockSize: Int64): Boolean;
begin
  Result := False;
end;

function TServiceClient.ReadFromDevice(const DevicePath: string; Data: TStream;
  BlockSize: Int64; TotalSize: Int64): Boolean;
begin
  Result := False;
end;

{$ENDIF}

end.
