{******************************************************************************}
{                                                                              }
{  ImageWriter Service - Main Program File                                     }
{                                                                              }
{  Copyright (c) 2024-2025 Anton Zelenov <tixset@gmail.com>                    }
{  GitHub: https://github.com/tixset/ImageWriter                               }
{  Based on dd for Windows by John Newbigin (http://chrysocome.net/dd)         }
{                                                                              }
{  This program is free software: you can redistribute it and/or modify        }
{  it under the terms of the GNU General Public License as published by        }
{  the Free Software Foundation, either version 3 of the License, or           }
{  (at your option) any later version.                                         }
{                                                                              }
{  Description:                                                                }
{    Windows Service executable for ImageWriter Pro.                           }
{    Runs as LOCAL SYSTEM, provides privileged disk operations                 }
{    to the GUI process via Named Pipes without UAC prompts.                   }
{                                                                              }
{    IMPORTANT: This service does NOT use SvcMgr.TServiceApplication.          }
{    Instead, it manually registers with SCM via StartServiceCtrlDispatcher    }
{    and RegisterServiceCtrlHandlerA, then creates the Named Pipe server       }
{    directly (same as /debug mode). This avoids Delphi 7 SvcMgr issues        }
{    with Session 0 isolation and modern Windows versions.                     }
{                                                                              }
{******************************************************************************}

program ImageWriterSvc;

{$APPTYPE GUI}
{$DEFINE IMAGEWRITER_PRO}

uses
  Windows, WinSvc, SysUtils, Classes,
  ImageWriterSvcUnit in 'src\ImageWriterSvcUnit.pas',
  IPCPipe in 'src\IPCPipe.pas',
  WorkerCommands in 'src\WorkerCommands.pas',
  WorkerMode in 'src\WorkerMode.pas',
  WinBinFile in 'src\WinBinFile.pas',
  BinFile in 'src\BinFile.pas',
  PartitionInfo in 'src\PartitionInfo.pas',
  WinIOCTL in 'src\WinIOCTL.pas',
  Volume in 'src\Volume.pas',
  Native in 'src\Native.pas',
  ElevationHelper in 'src\ElevationHelper.pas',
  NetShareAuth in 'src\NetShareAuth.pas',
  ConsoleMode in 'src\ConsoleMode.pas',
  DeviceManager in 'src\managers\DeviceManager.pas',
  DeviceInfoHelper in 'src\managers\DeviceInfoHelper.pas',
  DeviceBenchmark in 'src\managers\DeviceBenchmark.pas',
  ArchiveHandler in 'src\managers\ArchiveHandler.pas',
  ArchivePartitionReader in 'src\managers\ArchivePartitionReader.pas',
  HashUtils in 'src\managers\HashUtils.pas',
  FileOperations in 'src\managers\FileOperations.pas',
  ProgressManager in 'src\managers\ProgressManager.pas',
  LogUtils in 'src\managers\LogUtils.pas',
  ValidationHelper in 'src\managers\ValidationHelper.pas',
  PartitionAnalyzer in 'src\managers\PartitionAnalyzer.pas',
  BatchLogHelper in 'src\managers\BatchLogHelper.pas',
  OperationUIHelper in 'src\managers\OperationUIHelper.pas',
  SettingsManager in 'src\managers\SettingsManager.pas',
  UIHelper in 'src\managers\UIHelper.pas',
  studio_tools in 'src\studio\studio_tools.pas',
  md5 in 'src\studio\md5\md5.pas',
  sha256 in 'src\studio\sha256\sha256.pas',
  MT19937 in 'src\studio\random\MT19937.pas',
  debug in 'src\studio\debug.pas',
  persrc in 'src\studio\persrc.pas',
  ZLib in 'src\Zlib.pas',
  GZipStream in 'src\GZipStream.pas',
  BZip2Stream in 'src\BZip2Stream.pas',
  XZStream in 'src\XZStream.pas',
  SevenZipStream in 'src\SevenZipStream.pas',
  TarStream in 'src\TarStream.pas',
  ExtractZLib in 'src\ExtractZLib.pas';

//
// Global service state
//
var
  ServiceStatusHandle: SERVICE_STATUS_HANDLE = 0;
  ServiceStatus: SERVICE_STATUS;
  ServiceRunning: Boolean = False;
  ServicePipe: TIPCPipeServer = nil;
  ServiceWorker: TServiceWorkerThread = nil;

//
// Service control handler - called by SCM to send control codes
//
function ServiceCtrlHandler(dwControl: DWORD): DWORD; stdcall;
begin
  Result := NO_ERROR;

  case dwControl of
    SERVICE_CONTROL_STOP,
    SERVICE_CONTROL_SHUTDOWN:
      begin
        // Set flag FIRST, then report status to SCM
        ServiceRunning := False;

        // Terminate the worker thread to break out of ConnectNamedPipe
        if ServiceWorker <> nil then
          ServiceWorker.Terminate;

        // Close the pipe handle to interrupt any blocking ConnectNamedPipe call.
        // This is safe because ServiceCtrlHandler runs in a different thread context
        // (SCM notification thread) than the worker thread.
        if ServicePipe <> nil then
          ServicePipe.Disconnect;

        // Report STOP_PENDING with a reasonable wait hint
        ServiceStatus.dwCurrentState := SERVICE_STOP_PENDING;
        ServiceStatus.dwWaitHint := 10000; // 10 seconds max for cleanup
        ServiceStatus.dwCheckPoint := 1;
        SetServiceStatus(ServiceStatusHandle, ServiceStatus);
      end;
    SERVICE_CONTROL_INTERROGATE:
      begin
        SetServiceStatus(ServiceStatusHandle, ServiceStatus);
      end;
  end;
end;

// Diagnostic log file (since OutputDebugString may not work in Session 0)
var
  LogFile: TextFile;
  LogFileName: string;

procedure ServiceLog(const Msg: string);
begin
  // Always try OutputDebugString first
  OutputDebugString(PChar('[ImageWriterSvc] ' + Msg));
  // Also write to log file for persistence
  try
    AssignFile(LogFile, LogFileName);
    if FileExists(LogFileName) then
      Append(LogFile)
    else
      Rewrite(LogFile);
    WriteLn(LogFile, DateTimeToStr(Now) + ' ' + Msg);
    CloseFile(LogFile);
  except
    // Silently ignore file errors
  end;
end;

//
// ServiceMain - entry point called by SCM when service starts
//
procedure ServiceMain(dwArgc: DWORD; lpszArgv: PChar); stdcall;
begin
  LogFileName := ExtractFilePath(ParamStr(0)) + 'ImageWriterSvc.log';
  ServiceLog('ServiceMain entered');
  
  // Register service control handler immediately
  ServiceStatusHandle := RegisterServiceCtrlHandlerW(
    SERVICE_NAME, @ServiceCtrlHandler);

  if ServiceStatusHandle = 0 then
  begin
    ServiceLog('Failed to register service control handler. Error: ' + SysErrorMessage(GetLastError));
    Exit;
  end;
  ServiceLog('Service control handler registered successfully');

  // Report SERVICE_RUNNING to SCM
  ServiceStatus.dwServiceType := SERVICE_WIN32_OWN_PROCESS;
  ServiceStatus.dwCurrentState := SERVICE_RUNNING;
  ServiceStatus.dwControlsAccepted := SERVICE_ACCEPT_STOP or SERVICE_ACCEPT_SHUTDOWN;
  ServiceStatus.dwWin32ExitCode := 0;
  ServiceStatus.dwServiceSpecificExitCode := 0;
  ServiceStatus.dwCheckPoint := 0;
  ServiceStatus.dwWaitHint := 0;

  if not SetServiceStatus(ServiceStatusHandle, ServiceStatus) then
  begin
    ServiceLog('Failed to set service status to RUNNING. Error: ' + SysErrorMessage(GetLastError));
    Exit;
  end;
  ServiceLog('Service status set to RUNNING');

  // Create Named Pipe server and worker thread directly (no TService needed)
  ServiceRunning := True;
  try
    ServiceLog('Creating Named Pipe server with name: ' + PIPE_NAME);
    ServicePipe := TIPCPipeServer.Create(PIPE_NAME);
    try
      ServiceLog('Starting worker thread...');
      ServiceWorker := TServiceWorkerThread.Create(ServicePipe);
      try
        ServiceLog('Service is now fully initialized. Pipe: ' + PIPE_NAME);

        // Keep running until SCM tells us to stop
        while ServiceRunning do
          Sleep(250);

        ServiceLog('Stop requested, terminating worker thread...');
      finally
        ServiceWorker.Terminate;
        ServiceWorker.WaitFor;
        FreeAndNil(ServiceWorker);
      end;
    finally
      FreeAndNil(ServicePipe);
    end;
  except
    on E: Exception do
    begin
      ServiceLog('ServiceMain error: ' + E.Message);
    end;
  end;

  // Report SERVICE_STOPPED to SCM
  ServiceStatus.dwCurrentState := SERVICE_STOPPED;
  ServiceStatus.dwWaitHint := 0;
  ServiceStatus.dwCheckPoint := 0;
  SetServiceStatus(ServiceStatusHandle, ServiceStatus);
  ServiceLog('Service stopped.');
end;

//
// Debug mode: run service directly without SCM registration
//
procedure RunDebugMode;
begin
  AllocConsole;
  try
    WriteLn('ImageWriter Service - Debug Mode');
    WriteLn('================================');
    WriteLn('Initializing service...');
    try
      GDebugMode := True;

      WriteLn('Creating Named Pipe server...');
      ServicePipe := TIPCPipeServer.Create(PIPE_NAME);
      try
        WriteLn('Starting worker thread...');
        ServiceWorker := TServiceWorkerThread.Create(ServicePipe);
        try
          WriteLn('Service started. Pipe: ', PIPE_NAME);
          WriteLn('Press Ctrl+C to stop...');
          WriteLn;

          while True do
          begin
            Sleep(1000);
          end;
        finally
          ServiceWorker.Terminate;
          ServiceWorker.WaitFor;
          FreeAndNil(ServiceWorker);
        end;
      finally
        FreeAndNil(ServicePipe);
      end;
    except
      on E: Exception do
      begin
        WriteLn('Error: ', E.Message);
        ExitCode := 1;
      end;
    end;
  finally
    FreeConsole;
  end;
end;

//
// Main entry point
//
var
  ServiceTable: packed record
    Entry0: SERVICE_TABLE_ENTRYW;
    Entry1: SERVICE_TABLE_ENTRYW;
  end;
begin
  if FindCmdLineSwitch('debug', ['-', '/'], True) then
    RunDebugMode
  else
  begin
    // Register service with SCM
    ServiceTable.Entry0.lpServiceName := PChar(SERVICE_NAME);
    ServiceTable.Entry0.lpServiceProc := @ServiceMain;
    ServiceTable.Entry1.lpServiceName := nil;
    ServiceTable.Entry1.lpServiceProc := nil;

    if not StartServiceCtrlDispatcherW(ServiceTable.Entry0) then
    begin
      OutputDebugString(PChar('[ImageWriterSvc] StartServiceCtrlDispatcher failed: '
        + SysErrorMessage(GetLastError)));
      ExitCode := 1;
    end;
  end;
end.