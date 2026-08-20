{******************************************************************************}
{                                                                              }
{  ImageWriter Pro - Main Program File                                        }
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
{    Main entry point for ImageWriter Pro application.                        }
{    Enhanced version with network share support and Windows Service for      }
{    privileged disk operations without UAC prompts.                          }
{                                                                              }
{******************************************************************************}

program ImageWriterPro;
{$APPTYPE GUI}
{$DEFINE IMAGEWRITER_PRO}

// Include application resources (icon, manifest, zlib1.dll, version info)
{$R resources\resources_pro.res}

uses
  Windows,
  SysUtils,
  Forms,
  Dialogs,
  MainForm in 'src\MainForm.pas' {MainForm},
  ExtractZLib in 'src\ExtractZLib.pas',
  ElevationHelper in 'src\ElevationHelper.pas',
  IPCPipe in 'src\IPCPipe.pas',
  WorkerMode in 'src\WorkerMode.pas',
  WorkerCommands in 'src\WorkerCommands.pas',
  BinFile in 'src\BinFile.pas',
  DeviceManager in 'src\managers\DeviceManager.pas',
  HashUtils in 'src\managers\HashUtils.pas',
  FileOperations in 'src\managers\FileOperations.pas',
  LogUtils in 'src\managers\LogUtils.pas',
  ProgressManager in 'src\managers\ProgressManager.pas',
  PartitionAnalyzer in 'src\managers\PartitionAnalyzer.pas',
  UIHelper in 'src\managers\UIHelper.pas',
  DeviceInfoHelper in 'src\managers\DeviceInfoHelper.pas',
  ValidationHelper in 'src\managers\ValidationHelper.pas',
  SettingsManager in 'src\managers\SettingsManager.pas',
  OperationUIHelper in 'src\managers\OperationUIHelper.pas',
  ArchiveHandler in 'src\managers\ArchiveHandler.pas',
  ArchivePartitionReader in 'src\managers\ArchivePartitionReader.pas',
  DeviceBenchmark in 'src\managers\DeviceBenchmark.pas',
  DeviceHealthManager in 'src\managers\DeviceHealthManager.pas',
  BenchmarkForm in 'src\BenchmarkForm.pas' {BenchmarkForm},
  ImageWriterSvc in 'src\ImageWriterSvc.pas',
  ServiceIPC in 'src\ServiceIPC.pas',
  BatchLogHelper in 'src\managers\BatchLogHelper.pas',
  ConsoleMode in 'src\ConsoleMode.pas',
  LoaderForm in 'src\LoaderForm.pas',
  htmlview in 'lib\HtmlViewer\source\htmlview.pas';

type
  TExceptionLogger = class
    procedure LogException(Sender: TObject; E: Exception);
  end;

var
  GMutex: THandle;
  ExceptionLogger: TExceptionLogger;

procedure TExceptionLogger.LogException(Sender: TObject; E: Exception);
var
  LogMsg: string;
  LogFile: TextFile;
  LogFileName: string;
begin
  // Suppress default error dialog - log exception to file instead
  LogMsg := '[' + FormatDateTime('yyyy-mm-dd hh:nn:ss', Now) + '] EXCEPTION: ' +
            E.ClassName + ': ' + E.Message;
  
  try
    LogFileName := ExtractFilePath(ParamStr(0)) + 'log\ImageWriterPro_errors.log';
    if not DirectoryExists(ExtractFilePath(LogFileName)) then
      CreateDir(ExtractFilePath(LogFileName));
      
    AssignFile(LogFile, LogFileName);
    if FileExists(LogFileName) then
      Append(LogFile)
    else
      Rewrite(LogFile);
    WriteLn(LogFile, LogMsg);
    CloseFile(LogFile);
  except
    // Silent fail
  end;
  
  // Also log via form if available
  if Assigned(AppMainForm) then
  begin
    try
      TMainForm(AppMainForm).HandleLog(E.ClassName + ': ' + E.Message, llError);
    except
      // Ignore
    end;
  end;
end;

begin
  // === Install Service ===
  if (ParamCount > 0) and (ParamStr(1) = '--install') then
  begin
    if InstallService then
      ExitCode := 0
    else
      ExitCode := 1;
    Exit;
  end;

  // === Uninstall Service ===
  if (ParamCount > 0) and (ParamStr(1) = '--uninstall') then
  begin
    if UninstallService then
      ExitCode := 0
    else
      ExitCode := 1;
    Exit;
  end;

  // === Worker Mode (legacy, for backward compatibility) ===
  if (ParamCount > 0) and (ParamStr(1) = '--worker') then
  begin
    ExitCode := ExecuteWorkerMode;
    Exit;
  end;

  // === GUI Mode ===
  // Check for single instance
  GMutex := CreateMutex(nil, True, 'Global\ImageWriterPro_GUI_Mutex');
  if GetLastError = ERROR_ALREADY_EXISTS then
  begin
    MessageBox(0, 'ImageWriter Pro is already running.', 'ImageWriter Pro', MB_OK or MB_ICONINFORMATION);
    if GMutex <> 0 then
      CloseHandle(GMutex);
    Exit;
  end;

  try
    Application.Initialize;
    // Install global exception handler to log errors instead of showing MessageBox
    ExceptionLogger := TExceptionLogger.Create;
    Application.OnException := ExceptionLogger.LogException;
    Application.CreateForm(TMainForm, AppMainForm);
    Application.Run;
  finally
    if GMutex <> 0 then
    begin
      ReleaseMutex(GMutex);
      CloseHandle(GMutex);
    end;
  end;
end.
