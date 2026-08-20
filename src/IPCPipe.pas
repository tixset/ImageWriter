{******************************************************************************}
{                                                                              }
{  ImageWriter - Inter-Process Communication Pipe Unit                        }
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
{    Provides named pipe communication between main GUI and elevated worker.  }
{    Handles command serialization and progress reporting.                    }
{                                                                              }
{******************************************************************************}

unit IPCPipe;

interface

uses
  Windows, SysUtils, Classes;

const
  IPC_MAX_PAYLOAD_SIZE = 8 * 1024 * 1024;
  IPC_MIN_IO_BLOCK_SIZE = 512;
  IPC_MAX_IO_BLOCK_SIZE = 4 * 1024 * 1024;

type
  // Message types for IPC communication
  TIPCMessageType = (
    ipcLog,           // Log message
    ipcProgress,      // Progress update
    ipcCompleted,     // Operation completed
    ipcError,         // Error occurred
    ipcCancel,        // Cancel request from GUI
    ipcData,          // Data block for write operation
    ipcReady,         // Worker ready to receive data
    ipcCommand,       // Command from GUI to worker
    ipcResponse,      // Response from worker to GUI
    ipcShutdown       // Shutdown worker
  );

  // IPC Message structure
  TIPCMessage = record
    MessageType: TIPCMessageType;
    DataSize: Integer;
    // Data follows after this header
  end;
  PIPCMessage = ^TIPCMessage;

  // Server side (Worker process)
  TIPCPipeServer = class
  private
    FPipeName: string;
    FPipeHandle: THandle;
    FConnected: Boolean;
  public
    constructor Create(const APipeName: string);
    destructor Destroy; override;
    function WaitForConnection(TimeoutMS: DWORD = INFINITE): Boolean;
    function AuthenticateClientExecutable(const ExpectedExecutable: string;
      out ErrorMessage: string): Boolean;
    function SendMessage(MsgType: TIPCMessageType; const Data: string): Boolean;
    function ReceiveMessage(out MsgType: TIPCMessageType; out Data: string; TimeoutMS: DWORD = 0): Boolean;
    procedure Disconnect;
    property Connected: Boolean read FConnected;
  end;

  // Client side (GUI process)
  TIPCPipeClient = class
  private
    FPipeName: string;
    FPipeHandle: THandle;
    FConnected: Boolean;
  public
    constructor Create(const APipeName: string);
    destructor Destroy; override;
    function Connect(TimeoutMS: DWORD = 5000): Boolean;
    function SendMessage(MsgType: TIPCMessageType; const Data: string): Boolean;
    function ReceiveMessage(out MsgType: TIPCMessageType; out Data: string; TimeoutMS: DWORD = 0): Boolean;
    procedure Disconnect;
    property Connected: Boolean read FConnected;
  end;

implementation

const
  PIPE_BUFFER_SIZE = 65536;
  PROCESS_QUERY_LIMITED_INFORMATION = $1000;
  SDDL_REVISION_1 = 1;

function ConvertStringSecurityDescriptorToSecurityDescriptorA(
  StringSecurityDescriptor: PAnsiChar;
  StringSDRevision: DWORD;
  out SecurityDescriptor: PSECURITY_DESCRIPTOR;
  SecurityDescriptorSize: PDWORD
): BOOL; stdcall; external 'advapi32.dll';

function LocalFree(hMem: HLOCAL): HLOCAL; stdcall; external 'kernel32.dll';
function GetNamedPipeClientProcessId(Pipe: THandle; var ClientProcessId: ULONG): BOOL;
  stdcall; external 'kernel32.dll';
function QueryFullProcessImageNameW(Process: THandle; Flags: DWORD;
  ExeName: PWideChar; var Size: DWORD): BOOL; stdcall; external 'kernel32.dll';

function IsValidHeader(const Header: TIPCMessage): Boolean;
begin
  Result := (Ord(Header.MessageType) >= Ord(Low(TIPCMessageType))) and
    (Ord(Header.MessageType) <= Ord(High(TIPCMessageType))) and
    (Header.DataSize >= 0) and
    (Header.DataSize <= IPC_MAX_PAYLOAD_SIZE) and
    ((Header.DataSize mod SizeOf(Char)) = 0);
end;

{ TIPCPipeServer }

constructor TIPCPipeServer.Create(const APipeName: string);
begin
  inherited Create;
  FPipeName := APipeName;
  FPipeHandle := INVALID_HANDLE_VALUE;
  FConnected := False;
end;

destructor TIPCPipeServer.Destroy;
begin
  Disconnect;
  inherited;
end;

function TIPCPipeServer.WaitForConnection(TimeoutMS: DWORD = INFINITE): Boolean;
var
  sa: SECURITY_ATTRIBUTES;
  pSD: PSECURITY_DESCRIPTOR;
  LastErr: DWORD;
  StartTick: DWORD;
  PipeMode: DWORD;
  sddl: string;
begin
  Result := False;
  
  if FConnected then
    Exit;

  // Close previous pipe handle if any (from a previous failed WaitForConnection call)
  if FPipeHandle <> INVALID_HANDLE_VALUE then
  begin
    CloseHandle(FPipeHandle);
    FPipeHandle := INVALID_HANDLE_VALUE;
  end;

  // Create security descriptor using SDDL (Security Descriptor Definition Language).
  // SYSTEM and administrators retain full control. Authenticated medium-integrity
  // users may exchange messages, but the connected process is authenticated before
  // any privileged command is accepted.
  sddl := 'D:(A;;GA;;;SY)(A;;GA;;;BA)(A;;GRGW;;;AU)S:(ML;;NW;;;ME)';
  pSD := nil;
  if not ConvertStringSecurityDescriptorToSecurityDescriptorA(
    PAnsiChar(AnsiString(sddl)), SDDL_REVISION_1, pSD, nil) then
  begin
    OutputDebugString('[IPCPipe] Refusing to create pipe: invalid security descriptor');
    Exit;
  end;

  if pSD <> nil then
  begin
    sa.nLength := SizeOf(SECURITY_ATTRIBUTES);
    sa.lpSecurityDescriptor := pSD;
    sa.bInheritHandle := False;
  end
  else
  begin
    // No security attributes - pipe inherits default security from process
    sa.nLength := SizeOf(SECURITY_ATTRIBUTES);
    sa.lpSecurityDescriptor := nil;
    sa.bInheritHandle := False;
  end;

  FPipeHandle := CreateNamedPipe(
    PChar(FPipeName),
    PIPE_ACCESS_DUPLEX,
    // PIPE_NOWAIT keeps ConnectNamedPipe interruptible without requiring all
    // subsequent reads/writes to use OVERLAPPED structures.
    PIPE_TYPE_MESSAGE or PIPE_READMODE_MESSAGE or PIPE_NOWAIT,
    1, // Only one instance
    PIPE_BUFFER_SIZE,
    PIPE_BUFFER_SIZE,
    0,
    @sa
  );

  if FPipeHandle = INVALID_HANDLE_VALUE then
  begin
    LastErr := GetLastError;
    OutputDebugString(PChar('[IPCPipe] CreateNamedPipe failed: ' + SysErrorMessage(LastErr)
      + ' (' + IntToStr(LastErr) + ')'));
    if pSD <> nil then
      LocalFree(HLOCAL(pSD));
    Exit;
  end;

  if pSD <> nil then
    LocalFree(HLOCAL(pSD));

  StartTick := GetTickCount;
  repeat
    Result := ConnectNamedPipe(FPipeHandle, nil);
    if Result then
      Break;

    LastErr := GetLastError;
    if LastErr = ERROR_PIPE_CONNECTED then
    begin
      Result := True;
      Break;
    end;

    if LastErr <> ERROR_PIPE_LISTENING then
    begin
      OutputDebugString(PChar('[IPCPipe] ConnectNamedPipe failed: ' +
        SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'));
      Exit;
    end;

    if (TimeoutMS <> INFINITE) and
      (GetTickCount - StartTick >= TimeoutMS) then
      Exit;

    Sleep(10);
  until False;

  // Return to blocking message mode for the existing synchronous protocol.
  PipeMode := PIPE_READMODE_MESSAGE or PIPE_WAIT;
  if not SetNamedPipeHandleState(FPipeHandle, PipeMode, nil, nil) then
  begin
    LastErr := GetLastError;
    OutputDebugString(PChar('[IPCPipe] SetNamedPipeHandleState failed: ' +
      SysErrorMessage(LastErr) + ' (' + IntToStr(LastErr) + ')'));
    Disconnect;
    Result := False;
    Exit;
  end;

  FConnected := Result;
end;

function TIPCPipeServer.AuthenticateClientExecutable(
  const ExpectedExecutable: string; out ErrorMessage: string): Boolean;
var
  ClientPID: ULONG;
  ProcessHandle: THandle;
  Buffer: array[0..32767] of WideChar;
  BufferSize: DWORD;
  ActualPath, ExpectedPath: string;
begin
  Result := False;
  ErrorMessage := '';
  if not FConnected then
  begin
    ErrorMessage := 'Pipe is not connected';
    Exit;
  end;

  ClientPID := 0;
  if not GetNamedPipeClientProcessId(FPipeHandle, ClientPID) then
  begin
    ErrorMessage := 'Cannot determine pipe client process: ' +
      SysErrorMessage(GetLastError);
    Exit;
  end;

  ProcessHandle := OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, False, ClientPID);
  if ProcessHandle = 0 then
  begin
    ErrorMessage := 'Cannot inspect pipe client process: ' +
      SysErrorMessage(GetLastError);
    Exit;
  end;
  try
    BufferSize := Length(Buffer);
    if not QueryFullProcessImageNameW(ProcessHandle, 0, @Buffer[0], BufferSize) then
    begin
      ErrorMessage := 'Cannot resolve pipe client executable: ' +
        SysErrorMessage(GetLastError);
      Exit;
    end;
    SetString(ActualPath, PWideChar(@Buffer[0]), BufferSize);
    ExpectedPath := ExpandFileName(ExpectedExecutable);
    if CompareText(ExpandFileName(ActualPath), ExpectedPath) <> 0 then
    begin
      ErrorMessage := 'Unauthorized pipe client executable: ' + ActualPath;
      Exit;
    end;
    Result := True;
  finally
    CloseHandle(ProcessHandle);
  end;
end;

function TIPCPipeServer.SendMessage(MsgType: TIPCMessageType; const Data: string): Boolean;
var
  Header: TIPCMessage;
  BytesWritten: DWORD;
  DataBytes: array of Byte;
  ByteLen: Integer;
begin
  Result := False;
  
  if not FConnected then
    Exit;

  if Length(Data) > (IPC_MAX_PAYLOAD_SIZE div SizeOf(Char)) then
    Exit;
  ByteLen := Length(Data) * SizeOf(Char);
  SetLength(DataBytes, ByteLen);
  if ByteLen > 0 then
    Move(Data[1], DataBytes[0], ByteLen);

  Header.MessageType := MsgType;
  Header.DataSize := ByteLen;

  // Write header
  if not WriteFile(FPipeHandle, Header, SizeOf(Header), BytesWritten, nil) or
    (BytesWritten <> SizeOf(Header)) then
  begin
    FConnected := False;
    Exit;
  end;

  // Write data if any
  if Header.DataSize > 0 then
  begin
    if not WriteFile(FPipeHandle, DataBytes[0], Header.DataSize, BytesWritten, nil) or
      (BytesWritten <> DWORD(Header.DataSize)) then
    begin
      FConnected := False;
      Exit;
    end;
  end;

  // WriteFile is sufficient for message-mode pipes. FlushFileBuffers would wait
  // until the peer consumes the message and can deadlock during authentication
  // when both sides send before reading.
  Result := True;
end;

function TIPCPipeServer.ReceiveMessage(out MsgType: TIPCMessageType; out Data: string; TimeoutMS: DWORD = 0): Boolean;
var
  Header: TIPCMessage;
  BytesRead: DWORD;
  DataBytes: array of Byte;
  Available: DWORD;
  StartTick: Cardinal;
begin
  Result := False;
  Data := '';
  
  if not FConnected then
    Exit;

  if TimeoutMS = 0 then
  begin
    // Non-blocking: return immediately if no data
    if not PeekNamedPipe(FPipeHandle, nil, 0, nil, @Available, nil) then
    begin
      FConnected := False; // Client disconnected (broken pipe)
      Exit;
    end;
    if Available = 0 then
      Exit;
  end
  else
  begin
    // Blocking with timeout: poll until data available or deadline reached
    StartTick := GetTickCount;
    repeat
      if not PeekNamedPipe(FPipeHandle, nil, 0, nil, @Available, nil) then
      begin
        FConnected := False; // Client disconnected (broken pipe)
        Exit;
      end;
      if Available > 0 then
        Break;
      if GetTickCount - StartTick >= TimeoutMS then
        Exit; // timed out - NOT a disconnect
      Sleep(10);
    until False;
  end;

  // Read header
  if not ReadFile(FPipeHandle, Header, SizeOf(Header), BytesRead, nil) then
  begin
    FConnected := False; // Client disconnected mid-read
    Exit;
  end;

  if BytesRead <> SizeOf(Header) then
  begin
    FConnected := False;
    Exit;
  end;

  if not IsValidHeader(Header) then
  begin
    FConnected := False;
    Exit;
  end;
  MsgType := Header.MessageType;

  // Read data if any (DataSize is in bytes; each Char is SizeOf(Char) bytes)
  if Header.DataSize > 0 then
  begin
    SetLength(DataBytes, Header.DataSize);
    if not ReadFile(FPipeHandle, DataBytes[0], Header.DataSize, BytesRead, nil) then
    begin
      FConnected := False; // Client disconnected mid-read
      Exit;
    end;
      
    if BytesRead <> DWORD(Header.DataSize) then
    begin
      FConnected := False;
      Exit;
    end;
      
    SetLength(Data, Header.DataSize div SizeOf(Char));
    Move(DataBytes[0], Data[1], Header.DataSize);
  end;

  Result := True;
end;

procedure TIPCPipeServer.Disconnect;
begin
  if FPipeHandle <> INVALID_HANDLE_VALUE then
  begin
    if FConnected then
      DisconnectNamedPipe(FPipeHandle);
    CloseHandle(FPipeHandle);
    FPipeHandle := INVALID_HANDLE_VALUE;
  end;
  FConnected := False;
end;

{ TIPCPipeClient }

constructor TIPCPipeClient.Create(const APipeName: string);
begin
  inherited Create;
  FPipeName := APipeName;
  FPipeHandle := INVALID_HANDLE_VALUE;
  FConnected := False;
end;

destructor TIPCPipeClient.Destroy;
begin
  Disconnect;
  inherited;
end;

function TIPCPipeClient.Connect(TimeoutMS: DWORD = 5000): Boolean;
var
  StartTime: DWORD;
  LastErr: DWORD;
begin
  Result := False;
  
  if FConnected then
    Exit;

  StartTime := GetTickCount;
  
  // Try to connect within timeout period
  repeat
    FPipeHandle := CreateFile(
      PChar(FPipeName),
      GENERIC_READ or GENERIC_WRITE,
      0,
      nil,
      OPEN_EXISTING,
      0,
      0
    );

    if FPipeHandle <> INVALID_HANDLE_VALUE then
    begin
      FConnected := True;
      Result := True;
      Exit;
    end;

    LastErr := GetLastError;
    
    // Log every distinct error for diagnostics
    OutputDebugString(PChar('[IPCPipe] CreateFile failed: ' + SysErrorMessage(LastErr)
      + ' (' + IntToStr(LastErr) + ') for pipe ' + FPipeName));

    // If pipe doesn't exist yet, wait a bit and retry
    if LastErr = ERROR_FILE_NOT_FOUND then
      Sleep(100)
    else if LastErr = ERROR_PIPE_BUSY then
    begin
      // Pipe is busy (another client connected), wait and retry
      Sleep(100);
    end
    else if LastErr = ERROR_ACCESS_DENIED then
    begin
      // May occur transiently during service startup or when the caller does not
      // satisfy the pipe ACL/integrity policy; retry only until the deadline.
      Sleep(200);
    end
    else
      Exit; // Unexpected error, give up immediately

  until (GetTickCount - StartTime) >= TimeoutMS;
end;

function TIPCPipeClient.SendMessage(MsgType: TIPCMessageType; const Data: string): Boolean;
var
  Header: TIPCMessage;
  BytesWritten: DWORD;
  DataBytes: array of Byte;
  ByteLen: Integer;
begin
  Result := False;
  
  if not FConnected then
    Exit;

  if Length(Data) > (IPC_MAX_PAYLOAD_SIZE div SizeOf(Char)) then
    Exit;
  ByteLen := Length(Data) * SizeOf(Char);
  SetLength(DataBytes, ByteLen);
  if ByteLen > 0 then
    Move(Data[1], DataBytes[0], ByteLen);

  Header.MessageType := MsgType;
  Header.DataSize := ByteLen;

  // Write header
  if not WriteFile(FPipeHandle, Header, SizeOf(Header), BytesWritten, nil) or
    (BytesWritten <> SizeOf(Header)) then
  begin
    FConnected := False;
    Exit;
  end;

  // Write data if any
  if Header.DataSize > 0 then
  begin
    if not WriteFile(FPipeHandle, DataBytes[0], Header.DataSize, BytesWritten, nil) or
      (BytesWritten <> DWORD(Header.DataSize)) then
    begin
      FConnected := False;
      Exit;
    end;
  end;

  // Do not call FlushFileBuffers here: it waits for the server to consume the
  // message and can deadlock against a simultaneous server-side error response.
  Result := True;
end;

function TIPCPipeClient.ReceiveMessage(out MsgType: TIPCMessageType; out Data: string; TimeoutMS: DWORD = 0): Boolean;
var
  Header: TIPCMessage;
  BytesRead: DWORD;
  DataBytes: array of Byte;
  Available: DWORD;
  StartTick: Cardinal;
begin
  Result := False;
  Data := '';
  
  if not FConnected then
    Exit;

  if TimeoutMS = 0 then
  begin
    // Non-blocking: return immediately if no data
    if not PeekNamedPipe(FPipeHandle, nil, 0, nil, @Available, nil) then
    begin
      FConnected := False;
      Exit;
    end;
    if Available = 0 then
      Exit;
  end
  else
  begin
    // Blocking with timeout: poll until data available or deadline reached
    StartTick := GetTickCount;
    repeat
      if not PeekNamedPipe(FPipeHandle, nil, 0, nil, @Available, nil) then
      begin
        FConnected := False;
        Exit; // pipe error
      end;
      if Available > 0 then
        Break;
      if GetTickCount - StartTick >= TimeoutMS then
        Exit; // timed out
      Sleep(10);
    until False;
  end;

  // Read header
  if not ReadFile(FPipeHandle, Header, SizeOf(Header), BytesRead, nil) then
  begin
    FConnected := False;
    Exit;
  end;

  if BytesRead <> SizeOf(Header) then
  begin
    FConnected := False;
    Exit;
  end;

  if not IsValidHeader(Header) then
  begin
    FConnected := False;
    Exit;
  end;
  MsgType := Header.MessageType;

  // Read data if any (DataSize is in bytes; each Char is SizeOf(Char) bytes)
  if Header.DataSize > 0 then
  begin
    SetLength(DataBytes, Header.DataSize);
    if not ReadFile(FPipeHandle, DataBytes[0], Header.DataSize, BytesRead, nil) then
    begin
      FConnected := False;
      Exit;
    end;
      
    if BytesRead <> DWORD(Header.DataSize) then
    begin
      FConnected := False;
      Exit;
    end;
      
    SetLength(Data, Header.DataSize div SizeOf(Char));
    Move(DataBytes[0], Data[1], Header.DataSize);
  end;

  Result := True;
end;

procedure TIPCPipeClient.Disconnect;
begin
  if FPipeHandle <> INVALID_HANDLE_VALUE then
  begin
    CloseHandle(FPipeHandle);
    FPipeHandle := INVALID_HANDLE_VALUE;
  end;
  FConnected := False;
end;

end.
