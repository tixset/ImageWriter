{******************************************************************************}
{                                                                              }
{  ImageWriter Service - Service Unit                                         }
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
{    Service worker thread and constants for ImageWriter Pro Service.         }
{    Does NOT use SvcMgr.TService - the service is managed directly           }
{    from ImageWriterSvc.dpr via StartServiceCtrlDispatcher.                  }
{                                                                              }
{******************************************************************************}

unit ImageWriterSvcUnit;

{$DEFINE IMAGEWRITER_PRO}

interface

uses
  Windows, SysUtils, Classes, IPCPipe, WorkerCommands;

const
  // IMPORTANT: Service runs in Session 0 (isolated), GUI runs in Session 1.
  // Named Pipe MUST use Global\ prefix for cross-session communication.
  PIPE_NAME = '\\.\pipe\Global\ImageWriterPro_Service';
  SERVICE_NAME = 'ImageWriterProSvc';
  SERVICE_DISPLAY_NAME = 'ImageWriter Pro Service';

var
  // Set to True when running in /debug mode (from ImageWriterSvc.dpr)
  // When True, ServiceLog also writes to console via WriteLn
  GDebugMode: Boolean = False;

type
  TServiceWorkerThread = class(TThread)
  private
    FPipe: TIPCPipeServer;
    procedure ProcessCommands;
  protected
    procedure Execute; override;
  public
    constructor Create(APipe: TIPCPipeServer);
  end;

implementation

uses
  SecurityUtils;

{ Debug logging helper }
procedure ServiceLog(const Msg: string);
begin
  OutputDebugString(PChar('[ImageWriterSvc] ' + Msg));
  if GDebugMode then
    WriteLn(Msg);
end;

{ TServiceWorkerThread }

constructor TServiceWorkerThread.Create(APipe: TIPCPipeServer);
begin
  FPipe := APipe;
  FreeOnTerminate := False;
  // Create(False) starts the thread immediately.
  // IMPORTANT: FPipe must be assigned BEFORE inherited Create,
  // because Execute() runs as soon as the thread is created.
  inherited Create(False);
end;

procedure TServiceWorkerThread.Execute;
var
  AuthError: string;
  ExpectedClient: string;
begin
  try
    while not Terminated do
    begin
      // Wake at least once per second so Terminate is observed even when STOP
      // races with creation of a new named-pipe instance.
      if not FPipe.WaitForConnection(1000) then
      begin
        if Terminated then
          Exit;
        Continue;
      end;

      ExpectedClient := GetProtectedInstallPath + 'ImageWriterPro.exe';
      if not FPipe.AuthenticateClientExecutable(ExpectedClient, AuthError) then
      begin
        ServiceLog('Rejected pipe client: ' + AuthError);
        FPipe.SendMessage(ipcError,
          'Access denied. Start ImageWriter Pro from the protected installation path: ' +
          ExpectedClient + '. Details: ' + AuthError);
        FPipe.Disconnect;
        Continue;
      end;

      ProcessCommands;

      FPipe.Disconnect;
    end;
  except
    on E: Exception do
    begin
      OutputDebugString(PChar('[ImageWriterSvc] Worker thread exception: ' + E.Message));
    end;
  end;
end;

procedure TServiceWorkerThread.ProcessCommands;
begin
  ProcessPersistentCommands(FPipe);
end;

end.
