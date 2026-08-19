{******************************************************************************}
{                                                                              }
{  ImageWriter - Service IPC Tests                                            }
{                                                                              }
{  Copyright (c) 2024-2025 Anton Zelenov <tixset@gmail.com>                   }
{  GitHub: https://github.com/tixset/ImageWriter                              }
{                                                                              }
{  Description:                                                                }
{    Tests for the service-side IPC command processor                        }
{    (ProcessPersistentCommands in WorkerCommands.pas).                      }
{    A background thread plays the service role; tests drive the client side. }
{                                                                              }
{    Tests that require a real physical disk are marked with comments and     }
{    are NOT executed automatically; run them manually against                }
{    ImageWriterSvc.exe /debug with a USB test device.                       }
{                                                                              }
{******************************************************************************}

unit ServiceIPCTests;

interface

uses
  TestFramework,
  SysUtils,
  Classes,
  Windows,
  IPCPipe,
  WorkerCommands;

type
  // Runs WaitForConnection + ProcessPersistentCommands in a background thread,
  // simulating the Windows Service without needing ImageWriterSvc.exe.
  TServiceThread = class(TThread)
  private
    FServer: TIPCPipeServer;
  public
    constructor Create(Server: TIPCPipeServer);
    procedure Execute; override;
  end;

  TServiceIPCTest = class(TTestCase)
  private
    FPipeName: string;
    FServerPipe: TIPCPipeServer;
    FClientPipe: TIPCPipeClient;
    FServiceThread: TServiceThread;

    function GetUniquePipeName: string;
    // Starts mock service and connects client. Returns True on success.
    function SetupServiceSession: Boolean;
    // Sends ipcShutdown, waits for service thread to exit, frees all.
    procedure TeardownServiceSession;
    // Sends one service-protocol command and returns the ipcResponse string.
    // Returns False on timeout or pipe error.
    function SendServiceCommand(const Cmd: string; out Response: string): Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPingCommand;
    procedure TestUnknownCommandReturnsError;
    procedure TestOpenDeviceInvalidPathReturnsError;
    procedure TestOpenDeviceMissingParamReturnsError;
    procedure TestGetDiskSizeMissingParamReturnsError;
    procedure TestGetPartitionsMissingParamReturnsError;
    procedure TestCloseDeviceWhenNotOpenedIsOk;
    procedure TestMultipleSequentialCommands;
    procedure TestShutdownCommand;
  end;

implementation

uses
  LogUtils;

{ TServiceThread }

constructor TServiceThread.Create(Server: TIPCPipeServer);
begin
  inherited Create(True); // Suspended; caller calls Resume
  FServer := Server;
  FreeOnTerminate := False;
end;

procedure TServiceThread.Execute;
begin
  if FServer.WaitForConnection(5000) then
    ProcessPersistentCommands(FServer);
end;

{ TServiceIPCTest }

function TServiceIPCTest.GetUniquePipeName: string;
begin
  Result := Format('\\.\pipe\ImageWriterSvcTest_%d_%d',
    [GetCurrentProcessId, GetTickCount]);
end;

procedure TServiceIPCTest.SetUp;
begin
  inherited;
  FPipeName := GetUniquePipeName;
  FServerPipe := nil;
  FClientPipe := nil;
  FServiceThread := nil;
end;

procedure TServiceIPCTest.TearDown;
begin
  TeardownServiceSession;
  inherited;
end;

function TServiceIPCTest.SetupServiceSession: Boolean;
begin
  Result := False;
  FServerPipe := TIPCPipeServer.Create(FPipeName);
  FServiceThread := TServiceThread.Create(FServerPipe);
  FServiceThread.Resume; // Start WaitForConnection + ProcessPersistentCommands

  FClientPipe := TIPCPipeClient.Create(FPipeName);
  if not FClientPipe.Connect(3000) then
    Exit;

  // Give the service thread time to pass WaitForConnection and enter the command loop
  Sleep(50);
  Result := True;
end;

procedure TServiceIPCTest.TeardownServiceSession;
var
  MsgType: TIPCMessageType;
  Data: string;
begin
  if Assigned(FClientPipe) and FClientPipe.Connected then
  begin
    // Graceful shutdown: send ipcShutdown so the service loop exits cleanly
    // instead of spinning on a broken pipe.
    FClientPipe.SendMessage(ipcShutdown, '');
    FClientPipe.ReceiveMessage(MsgType, Data, 1000); // consume the OK response
    FClientPipe.Disconnect;
  end;

  if Assigned(FServiceThread) then
  begin
    FServiceThread.WaitFor;
    FreeAndNil(FServiceThread);
  end;

  FreeAndNil(FClientPipe);
  FreeAndNil(FServerPipe);
end;

function TServiceIPCTest.SendServiceCommand(const Cmd: string;
  out Response: string): Boolean;
var
  MsgType: TIPCMessageType;
  Data: string;
  TimeoutStart: Cardinal;
begin
  Result := False;
  Response := '';

  if not FClientPipe.SendMessage(ipcCommand, Cmd) then
    Exit;

  // Wait up to 3 s for the ipcResponse; consume and discard ipcLog messages
  TimeoutStart := GetTickCount;
  while (GetTickCount - TimeoutStart) < 3000 do
  begin
    if FClientPipe.ReceiveMessage(MsgType, Data, 500) then
    begin
      case MsgType of
        ipcResponse:
          begin
            Response := Data;
            Result := True;
            Exit;
          end;
        ipcLog:
          ; // silently skip log messages
        else
          Exit; // unexpected message type — treat as error
      end;
    end;
  end;
end;

{ Tests }

procedure TServiceIPCTest.TestPingCommand;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestPingCommand: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  CheckTrue(SendServiceCommand('PING', Response), 'PING should receive a response');
  CheckEquals('PONG', Response, 'PING must return PONG');

  TLogUtils.Info('ServiceIPCTest', 'TestPingCommand: PASSED');
end;

procedure TServiceIPCTest.TestUnknownCommandReturnsError;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestUnknownCommandReturnsError: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  CheckTrue(SendServiceCommand('NOTACOMMAND', Response),
    'Unknown command should still get a response');
  CheckEquals('ERROR', Copy(Response, 1, 5),
    'Unknown command response must start with ERROR');

  TLogUtils.Info('ServiceIPCTest', 'TestUnknownCommandReturnsError: PASSED — "' + Response + '"');
end;

procedure TServiceIPCTest.TestOpenDeviceInvalidPathReturnsError;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestOpenDeviceInvalidPathReturnsError: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  // Path does not match \\.\PhysicalDriveN — should be rejected by IsValidDevicePath
  CheckTrue(SendServiceCommand('OPENDEVICE|C:\notadisk.txt', Response),
    'OPENDEVICE with invalid path should get a response');
  CheckEquals('ERROR', Copy(Response, 1, 5),
    'Invalid device path must return ERROR: ...');

  TLogUtils.Info('ServiceIPCTest', 'TestOpenDeviceInvalidPathReturnsError: PASSED');
end;

procedure TServiceIPCTest.TestOpenDeviceMissingParamReturnsError;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestOpenDeviceMissingParamReturnsError: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  CheckTrue(SendServiceCommand('OPENDEVICE', Response),
    'OPENDEVICE with no param should get a response');
  CheckEquals('ERROR', Copy(Response, 1, 5),
    'Missing parameter must return ERROR: ...');

  TLogUtils.Info('ServiceIPCTest', 'TestOpenDeviceMissingParamReturnsError: PASSED');
end;

procedure TServiceIPCTest.TestGetDiskSizeMissingParamReturnsError;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestGetDiskSizeMissingParamReturnsError: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  CheckTrue(SendServiceCommand('GETDISKSIZE', Response),
    'GETDISKSIZE with no param should get a response');
  CheckEquals('ERROR', Copy(Response, 1, 5),
    'Missing parameter must return ERROR: ...');

  TLogUtils.Info('ServiceIPCTest', 'TestGetDiskSizeMissingParamReturnsError: PASSED');
end;

procedure TServiceIPCTest.TestGetPartitionsMissingParamReturnsError;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestGetPartitionsMissingParamReturnsError: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  CheckTrue(SendServiceCommand('GETPARTITIONS', Response),
    'GETPARTITIONS with no param should get a response');
  CheckEquals('ERROR', Copy(Response, 1, 5),
    'Missing parameter must return ERROR: ...');

  TLogUtils.Info('ServiceIPCTest', 'TestGetPartitionsMissingParamReturnsError: PASSED');
end;

procedure TServiceIPCTest.TestCloseDeviceWhenNotOpenedIsOk;
var
  Response: string;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestCloseDeviceWhenNotOpenedIsOk: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  // CLOSEDEVICE when no device is open should return OK (idempotent)
  CheckTrue(SendServiceCommand('CLOSEDEVICE', Response),
    'CLOSEDEVICE should always return a response');
  CheckEquals('OK', Response, 'CLOSEDEVICE with nothing open should return OK');

  TLogUtils.Info('ServiceIPCTest', 'TestCloseDeviceWhenNotOpenedIsOk: PASSED');
end;

procedure TServiceIPCTest.TestMultipleSequentialCommands;
var
  Response: string;
  I: Integer;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestMultipleSequentialCommands: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  // Send 5 PING commands in sequence and verify each response
  for I := 1 to 5 do
  begin
    CheckTrue(SendServiceCommand('PING', Response),
      Format('PING #%d should get a response', [I]));
    CheckEquals('PONG', Response,
      Format('PING #%d must return PONG', [I]));
  end;

  TLogUtils.Info('ServiceIPCTest', 'TestMultipleSequentialCommands: PASSED (5x PING/PONG)');
end;

procedure TServiceIPCTest.TestShutdownCommand;
var
  MsgType: TIPCMessageType;
  Data: string;
  ShutdownOK: Boolean;
begin
  TLogUtils.Info('ServiceIPCTest', 'TestShutdownCommand: Starting');

  if not SetupServiceSession then
    Fail('Could not set up service session');

  // Send ipcShutdown directly (not via SendServiceCommand)
  CheckTrue(FClientPipe.SendMessage(ipcShutdown, ''),
    'ipcShutdown message should send successfully');

  // Service should respond with ipcResponse 'OK' and then exit its loop
  ShutdownOK := FClientPipe.ReceiveMessage(MsgType, Data, 3000)
    and (MsgType = ipcResponse) and (Data = 'OK');
  CheckTrue(ShutdownOK, 'ipcShutdown should receive ipcResponse(OK)');

  FClientPipe.Disconnect;

  // Service thread should exit promptly after shutdown
  FServiceThread.WaitFor;

  // Prevent TearDown from sending another ipcShutdown
  FreeAndNil(FClientPipe);
  FreeAndNil(FServiceThread);
  FreeAndNil(FServerPipe);

  TLogUtils.Info('ServiceIPCTest', 'TestShutdownCommand: PASSED');
end;

initialization
  RegisterTest(TServiceIPCTest.Suite);

end.
