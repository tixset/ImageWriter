{******************************************************************************}
{                                                                              }
{  ImageWriter - Main Form Unit                                               }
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
{    Main application window with GUI for disk image writing operations.      }
{    Handles device enumeration, image selection, and write/read operations.  }
{                                                                              }
{******************************************************************************}

unit MainForm;

interface

uses
  Windows, Messages, SysUtils, StrUtils, Variants, Classes, Graphics, Controls,
  Forms, Dialogs, StdCtrls, ComCtrls, ExtCtrls, ShellAPI, ComObj, ActiveX, Menus,
  Gauges, Buttons, studio_tools, debug, ExtractZLib, GZipStream, XZStream, BZip2Stream,
  TarStream, SevenZipStream, md5, sha256,
  ElevationHelper, IPCPipe, WorkerMode, NetShareAuth, Native, WinIOCTL, BinFile,
  Volume, ImgList, PartitionInfo, ServiceIPC,
  // Refactored modules
  DeviceManager, HashUtils, FileOperations, LogUtils, ProgressManager, PartitionAnalyzer,
  UIHelper, DeviceInfoHelper, ValidationHelper, SettingsManager, OperationUIHelper,
  ArchiveHandler, ArchivePartitionReader, DeviceBenchmark, BenchmarkForm,
  DeviceHealthManager, LoaderForm,
  // HTML log viewer
  htmlview,
  // Registry for system theme detection
  Registry,
  // VCL Styles for application-wide theming
  Vcl.Themes, Vcl.Styles, System.ImageList, HTMLUn2;

const
  CLSID_TaskbarList: TGUID = '{56FDF344-FD6D-11d0-958A-006097C9A090}';
  TBPF_NOPROGRESS = 0;
  TBPF_INDETERMINATE = 1;
  TBPF_NORMAL = 2;
  TBPF_ERROR = 4;
  TBPF_PAUSED = 8;
  ABOVE_NORMAL_PRIORITY_CLASS = $00008000;
  HANDLE_MARKER_WORKER_LOCKED = $80000000; // High bit set = worker locked volume
  WM_REFRESH_DEVICES = WM_USER + 100; // Custom message for delayed device refresh
  WM_SCAN_DONE       = WM_USER + 101; // Posted by scan thread after Execute returns (safe to free)
  WM_LOG_MESSAGE     = WM_USER + 102; // Background log line for HtmlLog

type
  ULONGLONG = Int64;

  TQueuedLogMessage = record
    Text: string;
    Level: TLogLevel;
  end;
  PQueuedLogMessage = ^TQueuedLogMessage;

  ITaskbarList3 = interface(IUnknown)
    ['{EA1AFB91-9E28-4B86-90E9-9E9F8A5EEFAF}']
    function HrInit: HRESULT; stdcall;
    function AddTab(hwnd: HWND): HRESULT; stdcall;
    function DeleteTab(hwnd: HWND): HRESULT; stdcall;
    function ActivateTab(hwnd: HWND): HRESULT; stdcall;
    function SetActiveAlt(hwnd: HWND): HRESULT; stdcall;
    function MarkFullscreenWindow(hwnd: HWND; fFullscreen: BOOL): HRESULT; stdcall;
    function SetProgressValue(hwnd: HWND; ullCompleted: ULONGLONG; ullTotal: ULONGLONG): HRESULT; stdcall;
    function SetProgressState(hwnd: HWND; tbpFlags: Integer): HRESULT; stdcall;
  end;

type
  TArchiveWriteFormat = (awfZip, awfGZip, awfXZ, awfBZip2, awfTarGz, awfTarXz, awf7Zip);

  TMainForm = class(TForm)
    PanelTop: TPanel;
    EditIn: TComboBox;
    LabelBS: TLabel;
    EditBS: TEdit;
    LabelCount: TLabel;
    EditCount: TEdit;
    LabelSeek: TLabel;
    EditSeek: TEdit;
    LabelSkip: TLabel;
    EditSkip: TEdit;
    CheckVerifyHash: TCheckBox;
    CheckAutoEject: TCheckBox;
    ButtonStart: TBitBtn;
    ButtonBenchmark: TBitBtn;
    ProgressBar: TGauge;
    HtmlLog: THtmlViewer;
    ButtonBrowse: TBitBtn;
    ComboDevice: TComboBox;
    RadioGroupMode: TRadioGroup;
    CheckAdvanced: TCheckBox;
    CheckShowFixed: TCheckBox;
    StatusBar: TStatusBar;
    ButtonRefresh: TBitBtn;
    ComboHashAlgo: TComboBox;
    PopupMenuLog: TPopupMenu;
    MenuItemSelectAll: TMenuItem;
    MenuItemCopy: TMenuItem;
    MenuItemSeparator: TMenuItem;
    MenuItemSaveAs: TMenuItem;
    SaveDialogLog: TSaveDialog;
    ButtonIcons: TImageList;
    ButtonQuietMode: TBitBtn;
    ButtonHealthReport: TBitBtn;
    MenuIcons: TImageList;
    MenuItemSeparator1: TMenuItem;
    MenuItemClearLog: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure ButtonStartClick(Sender: TObject);
    procedure ComboDeviceChange(Sender: TObject);
    procedure CheckShowFixedClick(Sender: TObject);
    procedure CheckAdvancedClick(Sender: TObject);
    procedure RadioGroupModeClick(Sender: TObject);
    procedure EditInChange(Sender: TObject);
    procedure ButtonBenchmarkClick(Sender: TObject);
    procedure WMDeviceChange(var Msg: TMessage); message WM_DEVICECHANGE;
    procedure WMRefreshDevices(var Msg: TMessage); message WM_REFRESH_DEVICES;
    procedure WMScanDone(var Msg: TMessage); message WM_SCAN_DONE;
    procedure WMLogMessage(var Msg: TMessage); message WM_LOG_MESSAGE;
    procedure FinishDeviceScan;
    procedure MenuItemSelectAllClick(Sender: TObject);
    procedure MenuItemCopyClick(Sender: TObject);
    procedure MenuItemSaveAsClick(Sender: TObject);
    procedure ButtonRefreshClick(Sender: TObject);
    procedure ButtonQuietModeClick(Sender: TObject);
    procedure CheckVerifyHashClick(Sender: TObject);
    procedure WMDropFiles(var Msg: TMessage); message WM_DROPFILES;
    procedure ButtonHealthReportClick(Sender: TObject);
    procedure ComboDeviceDrawItem(Control: TWinControl; Index: Integer; Rect: TRect; State: TOwnerDrawState);
    procedure ComboDeviceMeasureItem(Control: TWinControl; Index: Integer; var Height: Integer);
  private
    FThread: TThread;
    FLastLogProgress: Int64;
    FStartTime: TDateTime;
    FLastProgress: Int64;
    FLastUpdateTime: TDateTime;
    FDevicePath: string;
    FIsWriteMode: Boolean;
    FVolumeHandles: array of THandle;
    FLogFileName: string;
    FTaskbarList: ITaskbarList3;
    FTotalBytes: Int64;
    FProgressTotalIsEstimate: Boolean; // Compressed stream size is not known until EOF
    FOperationSuccess: Boolean;
    FDebugMode: Boolean; // Enable detailed debug logging with --debug argument
    {$IFNDEF IMAGEWRITER_PRO}
    FWorkerProcess: THandle; // Handle for elevated worker process
    FWorkerPipe: TIPCPipeClient; // IPC pipe for persistent worker
    FWorkerPipeName: string; // Pipe name for persistent worker
    {$ENDIF}
    FUseElevation: Boolean;   // Whether to use elevated worker process
    {$IFDEF IMAGEWRITER_PRO}
    FServiceClient: TServiceClient; // Service IPC client (Pro version)
    {$ENDIF}
    FOriginalPriority: DWORD; // Original process priority
    FQuietModeActive: Boolean; // Whether quiet mode is active
    FLastPartitionTableType: TPartitionTableType; // Last detected partition table type
    FLastPartitions: array[0..127] of TPartitionEntry; // Last parsed partitions
    FLastPartitionCount: Integer; // Number of partitions in last image
    FOperationInProgress: Boolean; // Flag for synchronous operations (archive extraction)
    FCancelRequested: Boolean; // Flag for cancelling synchronous operations
    FSettingsManager: TSettingsManager; // Settings and file history manager
    FHealthManager: TDeviceHealthManager; // Device health analysis manager
    FSpeedWarningThreshold: Double; // MB/s threshold for speed warning (default 5.0)
    FRefreshTimer: TTimer; // One-shot timer for deferred device list refresh (replaces Sleep(1000))
    FInitializing: Boolean; // True during FormCreate to suppress event-driven PopulateDevices calls
    // --- Background device scan ---
    FShowFixed: Boolean;        // Checkbox state captured before scan thread starts
    FScanning: Boolean;         // Re-entry guard: one scan at a time
    FLoaderForm: TLoaderForm;   // Loader overlay shown during background scan
    FScanThread: TThread;       // Background device scan thread
    FScanList: TStringList;     // Scan data: drive letter list
    FScanMapLetters: TStringList; // Scan data: disk# -> letters
    FScanMapSize: TStringList;  // Scan data: disk# -> size
    // --- HTML log ---
    FLogHTML: TStringList;      // One HTML fragment per log line (max 1000)
    FDarkMode: Boolean;         // True when system dark theme is active
    procedure RefreshTimerFired(Sender: TObject);
    procedure HandleLogFromUtils(const S: string; Level: TLogLevel);
    procedure UpdateProgress(Progress: Int64);
    procedure ThreadCompleted(Sender: TObject);
    procedure ButtonBrowseClick(Sender: TObject);
    procedure UpdateButtonCaption;
    procedure PopulateDevices;
    function BytesShort(Bytes: Int64): string;
    function BuildWriteConfirmationMessage(const ImageFile, DeviceName: string): string;
    function DriveTotalBytes(DriveLetter: Char): Int64;
    function GetDevicePath(ComboIndex: Integer): string;
    function ExtractDiskNumberFromCombo(ComboIndex: Integer): Integer;
    function ExtractDiskNumberFromPath(const DevicePath: string): Integer;
    // PrepareVolumeForWrite helpers
    function ExtractVolumeLetters(diskNum: Integer): string;
    procedure LockAndDismountVolume(const volDevice: string; volLetter: Char; UseWorker: Boolean);
    procedure UnlockVolumeHandle(VolumeHandle: THandle; UseWorker: Boolean);
    function GetPhysicalDiskSize(const DevicePath: string): Int64;
    function GetFileSize64(const FileName: string): Int64;
    function LockVolume(const VolumePath: string): THandle;
    function UnlockVolume(VolumeHandle: THandle): Boolean;
    function DismountVolume(VolumeHandle: THandle): Boolean;
    procedure PrepareVolumeForWrite(const DevicePath: string);
    procedure LoadFileHistory;
    procedure SaveFileHistory;
    procedure AddToFileHistory(const FilePath: string);
    function CalculateFileMD5(const FileName: string): string;
    function CalculateDeviceMD5(const DevicePath: string; Size: Int64): string;
    procedure SaveHashToFile(const ImageFile, Hash: string);
    procedure RestoreVolume(const DevicePath: string);
    procedure RecalculateBlockSizeAndCount;
    procedure LogForUIHelper(const Msg: string; Level: Integer);
    procedure AddFormattedLogMessage(const Msg: string; TextColor: TColor; IsBold: Boolean = True);
    procedure CleanupOldLogs(const LogDir: string);
    procedure ShowOperationResult;
    procedure UpdateAdvancedControls;
    procedure GetDiskInfoWMI(DiskNumber: Integer);
    procedure ShowAllPartitions(const DevicePath: string; DiskSize: Int64);
    procedure PartitionAnalyzerLog(S: string; Level: TLogLevel);
    procedure HandleDeviceHealthLog(S: string; Level: DeviceHealthManager.THealthLogLevel);
    procedure ShowHealthReport;
    function ValidateDeviceForWrite(DiskNumber: Integer): Boolean;
    function SendWorkerCommand(const Command: string): string;
    function ConnectToService: Boolean;
    procedure DisconnectFromService;
    procedure LoadSettings;
    procedure SaveSettings;
    procedure UpdateDeviceInfo;
    procedure SetQuietMode(Enabled: Boolean);
    // PopulateDevices helpers
    procedure ScanDriveLetters(List: TStringList);
    procedure MapDrivesToPhysicalDisks(List, mapLetters, mapSize: TStringList);
    procedure BuildDeviceComboItems(mapLetters, mapSize: TStringList);
    // EditInChange helpers
    procedure ProcessPartitions(const filePath: string; TableType: TPartitionTableType; var Partitions: array of TPartitionEntry; PartitionCount: Integer);
    // HandleLog helpers
    procedure GetLogLevelFormat(Level: TLogLevel; out levelStr: string; out color: TColor);
    procedure WriteLogToFile(const LogLine: string);
    procedure LogWriteFailureDiagnostics(ErrorCode: DWORD);
    procedure RebuildLogView;
    function HtmlEncode(const S: string): string;
    function FormatLogMessageHtml(const S: string): string;
    // ButtonStartClick helpers
    function HandleCancelRequest: Boolean;
    function CheckArchiveComment(const inFile: string; isZip, isGZip: Boolean): Boolean;
    function CheckDeviceSizeForWrite(const devicePath: string; fileSize: Int64): Boolean;
    function ValidateReadOperation(const devicePath, outFile: string): Boolean;
    procedure HandleRegularOperation(isWriteMode: Boolean; const inFile, outFile: string; blockSize: Int64);
    {$IFNDEF IMAGEWRITER_PRO}
    function LaunchElevatedWorker(isWriteMode: Boolean; const devicePath: string): Boolean;
    {$ENDIF}
{$IFNDEF IMAGEWRITER_PRO}
    procedure InitializeOperationUI(isWriteMode: Boolean);
{$ENDIF}
    function ValidateWriteOperation(const inFile, devicePath: string; blockSize: Int64): Boolean;
    procedure HandleArchiveWrite(const inFile, devicePath: string; blockSize: Int64; Format: TArchiveWriteFormat);
    procedure HandleZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
    procedure HandleGZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
    procedure HandleXZRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
    procedure HandleBZip2Read(const devicePath, outFile: string; blockSize, diskSize: Int64);
    procedure Handle7ZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
    procedure FinalizeArchiveOperation(const devicePath: string);
    {$IFDEF IMAGEWRITER_PRO}
    procedure HandleServiceProgress(BytesWritten: Int64);
    {$ENDIF}
    // ThreadCompleted helpers
    procedure VerifyHashAfterWrite;
    procedure VerifyHashAfterRead;
    procedure FinalizeOperation;
    procedure EjectDevice(const DevicePath: string);
    // FormCreate helpers
    procedure InitializeLogging;
    procedure InitializeUI;
    procedure InitializeEventHandlers;
    // Theme support
    procedure ApplyTheme(Dark: Boolean);
    function IsSystemDarkMode: Boolean;
    procedure WMSettingChange(var Msg: TMessage); message WM_SETTINGCHANGE;
  public
    procedure HandleLog(S: string; Level: TLogLevel = llInfo);
  end;

{$IFNDEF IMAGEWRITER_PRO}
  // Thread for IPC communication with elevated worker process
  TWorkerIPCThread = class(TThread)
  private
    FOwner: TMainForm;
    FPipe: TIPCPipeClient;
    FPipeName: string;
    FWorkerProcess: THandle;
    FSuccess: Boolean;
    FLogMessage: string;
    FProgress: Int64;
    FTotal: Int64;
    FIsWriteMode: Boolean;
    FFilePath: string;
    FBlockSize: Integer;
    procedure SyncLog;
    procedure SyncProgress;
    procedure DoCompleted;
    procedure SendFileData; // Send file data for WRITE mode
    procedure ReceiveFileData; // Receive file data for READ mode
  protected
    procedure Execute; override;
  public
    constructor Create(Owner: TMainForm; const PipeName: string; WorkerProcess: THandle; IsWriteMode: Boolean; const FilePath: string; BlockSize: Integer);
    destructor Destroy; override;
    procedure SendCancel;
  end;
{$ENDIF} // IMAGEWRITER_PRO

  TDDThread = class(TThread)
  private
    FInFile, FOutFile: string;
    FBlockSize, FCount, FSeek, FSkip: Int64;
    FNoTruncateOut, FStopType: Boolean;
    FProgress: Int64;
    FOwner: TMainForm;
    FError: DWORD;
    FFinished: Boolean;
    FSuccess: Boolean;
    FExceptionMessage: string;
    FBlocksProcessed: Int64;
    procedure SyncProgress;
    procedure SyncLog;
    procedure DoCompleted;
    function Callback(Progress: Int64; Error: DWORD): Boolean;
  protected
    procedure Execute; override;
  public
    constructor Create(Owner: TMainForm; const InFile, OutFile: string; BlockSize, Count, Skip, Seek: Int64; NoTruncateOut, StopType: Boolean);
  end;

var
  AppMainForm: TMainForm;

implementation

{===========================================================================
  Background device scan thread
  Declared in the implementation section so it can access private fields of
  TMainForm (same-unit rule in Delphi/FPC).
===========================================================================}
type
  TDeviceScanThread = class(TThread)
  private
    FOwner: TMainForm;
    procedure DoUIComplete; // runs on main thread via Synchronize
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TMainForm);
  end;

{$IFDEF IMAGEWRITER_PRO}
  // Runs a plain-image write to a physical device via the Windows Service
  // on a background thread so the UI remains responsive.
  TServiceWriteThread = class(TThread)
  private
    FOwner: TMainForm;
    FInFile, FOutFile: string;
    FBlockSize, FCount: Int64;
    FProgress: Int64;
    FSuccess: Boolean;
    FFailureMessage: string;
    FErrorCode: DWORD;
    FServiceFailureAlreadyLogged: Boolean;
    FSavedProgress: TWriteProgressEvent; // restored in finally
    procedure SyncProgress;
    procedure SyncFailure;
    procedure DoCompleted;
    procedure OnServiceProgress(BytesWritten: Int64);
  protected
    procedure Execute; override;
  public
    constructor Create(Owner: TMainForm; const InFile, OutFile: string;
      BlockSize, Count: Int64);
  end;
{$ENDIF}

constructor TDeviceScanThread.Create(AOwner: TMainForm);
begin
  inherited Create(True);   // start suspended
  FOwner           := AOwner;
  FreeOnTerminate  := False; // we free it manually in WMScanDone / FormDestroy
end;

procedure TDeviceScanThread.Execute;
begin
  // All WinAPI calls here are safe from a background thread.
  // HandleLog writes to file only (UI skipped - see thread-ID check in HandleLog).
  if not Terminated then
    FOwner.ScanDriveLetters(FOwner.FScanList);
  if not Terminated then
    FOwner.MapDrivesToPhysicalDisks(FOwner.FScanList,
                                    FOwner.FScanMapLetters,
                                    FOwner.FScanMapSize);
  if not Terminated then
    Synchronize(DoUIComplete);
  // After Execute returns the thread object is safe to free.
  // Post a message so the main-thread handler (WMScanDone) can call FreeAndNil.
  PostMessage(FOwner.Handle, WM_SCAN_DONE, 0, 0);
end;

procedure TDeviceScanThread.DoUIComplete;
begin
  // Running on the main thread (called by Synchronize).
  FOwner.FinishDeviceScan;
end;

function IsVistaOrLater: Boolean;
var
  VerInfo: TOSVersionInfo;
begin
  VerInfo.dwOSVersionInfoSize := SizeOf(VerInfo);
  if GetVersionEx(VerInfo) then
    Result := VerInfo.dwMajorVersion >= 6
  else
    Result := False;
end;

{$R *.dfm}

const
  CREATE_NO_WINDOW = $08000000;
  DETACHED_PROCESS = $00000008;
  // FSCTL_LOCK_VOLUME, FSCTL_UNLOCK_VOLUME, FSCTL_DISMOUNT_VOLUME are in WinIOCTL.pas
  STILL_ACTIVE = 259;

function IsGZipFile(const FileName: string): Boolean; forward;
function IsTarGZFile(const FileName: string): Boolean; forward;
function IsZipFile(const FileName: string): Boolean; forward;
function IsXZFile(const FileName: string): Boolean; forward;
function IsTarXZFile(const FileName: string): Boolean; forward;
function IsCompressedImage(const FileName: string): Boolean; forward;

function IsArchiveFile(const FileName: string): Boolean; forward;

function IsSpecialDevice(const Path: string): Boolean; forward;

function GetDriveTypeString(const FilePath: string): string; forward;

function StreamingCopyToDevice(InStream: TStream; OutFileName: string; BlockSize, TotalSize: Int64): Boolean; forward;

function StreamingCopyFromDevice(InFileName: string; OutStream: TStream; BlockSize, TotalSize: Int64): Boolean; forward;

// Global reference to service client for write operations
// Set by TMainForm when service is connected; used by StreamingCopyToDevice
var
  GServiceWriteClient: TServiceClient = nil;

{$IFDEF IMAGEWRITER_PRO}
function ExtractWin32ErrorCode(const Text: string): DWORD;
var
  MarkerPos, DigitStart, DigitEnd: Integer;
begin
  Result := ERROR_SUCCESS;
  MarkerPos := Pos('win32 error ', LowerCase(Text));
  if MarkerPos = 0 then
    Exit;
  DigitStart := MarkerPos + Length('win32 error ');
  DigitEnd := DigitStart;
  while (DigitEnd <= Length(Text)) and CharInSet(Text[DigitEnd], ['0'..'9']) do
    Inc(DigitEnd);
  if DigitEnd > DigitStart then
    Result := StrToIntDef(Copy(Text, DigitStart, DigitEnd - DigitStart),
      ERROR_SUCCESS);
end;

constructor TServiceWriteThread.Create(Owner: TMainForm;
  const InFile, OutFile: string; BlockSize, Count: Int64);
begin
  inherited Create(True);   // start suspended; caller calls .Start
  FreeOnTerminate := True;
  FOwner     := Owner;
  FInFile    := InFile;
  FOutFile   := OutFile;
  FBlockSize := BlockSize;
  FCount     := Count;
  FSuccess   := False;
  FProgress  := 0;
  FErrorCode := ERROR_SUCCESS;
  FServiceFailureAlreadyLogged := False;
end;

procedure TServiceWriteThread.SyncProgress;
begin
  if Assigned(FOwner) then
    FOwner.UpdateProgress(FProgress);
end;

procedure TServiceWriteThread.SyncFailure;
begin
  if Assigned(FOwner) and (FFailureMessage <> '') then
    FOwner.HandleLog(FFailureMessage, llError);
end;

procedure TServiceWriteThread.DoCompleted;
begin
  if Assigned(FOwner) then
  begin
    // A False result from StreamingCopyToDevice is not an exception.  Report it
    // before the volume is restored so the reason cannot be hidden by cleanup.
    if not FSuccess then
    begin
      if FFailureMessage = '' then
        FFailureMessage := 'Image write failed without an error description.';
      if not FServiceFailureAlreadyLogged then
        SyncFailure;
      if FErrorCode <> ERROR_SUCCESS then
        FOwner.LogWriteFailureDiagnostics(FErrorCode);
    end;
    FOwner.FOperationSuccess := FSuccess;
    FOwner.FOperationInProgress := False;
    FOwner.ThreadCompleted(Self);
  end;
end;

// Called by TServiceClient from the background thread after every written block.
// Must NOT call Application.ProcessMessages here — use Synchronize for UI access.
procedure TServiceWriteThread.OnServiceProgress(BytesWritten: Int64);
begin
  FProgress := BytesWritten;
  try
    Synchronize(SyncProgress);
  except
  end;
  // Propagate cancel request to the service immediately.
  if Terminated and Assigned(GServiceWriteClient) then
    GServiceWriteClient.RequestCancel;
end;

procedure TServiceWriteThread.Execute;
var
  fileStream: TFileStream;
  totalSize: Int64;
begin
  FSuccess := False;
  FFailureMessage := '';
  FErrorCode := ERROR_SUCCESS;
  FServiceFailureAlreadyLogged := False;

  // Override the service progress callback for the duration of this write.
  // Save the previous callback (used by archive writes) and restore it afterwards.
  if Assigned(GServiceWriteClient) then
  begin
    FSavedProgress := GServiceWriteClient.OnProgress;
    GServiceWriteClient.OnProgress := OnServiceProgress;
  end;

  try
    try
      fileStream := TFileStream.Create(FInFile, fmOpenRead or fmShareDenyWrite);
      try
        totalSize := fileStream.Size;
        if (FCount > 0) and (FCount * FBlockSize < totalSize) then
          totalSize := FCount * FBlockSize;
        FSuccess := StreamingCopyToDevice(fileStream, FOutFile, FBlockSize,
          totalSize) and not Terminated;
        if not FSuccess then
        begin
          if Terminated then
            FFailureMessage := 'Image write cancelled by user.'
          else if Assigned(GServiceWriteClient) and
                  (GServiceWriteClient.LastError <> '') then
          begin
            // The service response has already been logged verbatim. Retain
            // its error code for storage-stack diagnostics without repeating
            // a multi-line error as a second GUI event.
            FFailureMessage := 'Image write failed by the privileged service.';
            FErrorCode := ExtractWin32ErrorCode(GServiceWriteClient.LastError);
            FServiceFailureAlreadyLogged := True;
          end
          else
            FFailureMessage := 'Image write failed: the privileged service returned no error description.';
        end;
      finally
        fileStream.Free;
      end;
    except
      on E: Exception do
      begin
        FFailureMessage := 'Error during service write: ' + E.ClassName + ': ' + E.Message;
      end;
    end;
  finally
    // Restore the previous progress callback.
    if Assigned(GServiceWriteClient) then
      GServiceWriteClient.OnProgress := FSavedProgress;
  end;

  Synchronize(DoCompleted);
end;
{$ENDIF}

constructor TDDThread.Create(Owner: TMainForm; const InFile, OutFile: string; BlockSize, Count, Skip, Seek: Int64; NoTruncateOut, StopType: Boolean);
begin
  inherited Create(True);
  FreeOnTerminate := True;
  FOwner := Owner;
  FInFile := InFile;
  FOutFile := OutFile;
  FBlockSize := BlockSize;
  FCount := Count;
  FSkip := Skip;
  FSeek := Seek;
  FNoTruncateOut := NoTruncateOut;
  FStopType := StopType;
  FFinished := False;
  FSuccess := True;
  FError := ERROR_SUCCESS;
  FBlocksProcessed := 0;
  // NOTE: Do NOT call Start here. TThread.AfterConstruction is called
  // automatically after the constructor returns and would call InternalStart
  // again on an already-running thread, raising EThread. Instead, the caller
  // must call .Start (or we rely on AfterConstruction when Create(False) is used).
end;

procedure TDDThread.SyncProgress;
begin
  if Assigned(FOwner) then
    FOwner.UpdateProgress(FProgress);
end;

procedure TDDThread.DoCompleted;
begin
  if Assigned(FOwner) then
  begin
    if not FSuccess then
    begin
      if FExceptionMessage = '' then
        FExceptionMessage := 'Image operation failed.';
      FOwner.HandleLog(FExceptionMessage, llError);
      if FOwner.FIsWriteMode then
        FOwner.LogWriteFailureDiagnostics(FError);
    end;
    FOwner.FOperationSuccess := FSuccess;
    FOwner.ThreadCompleted(FOwner);
  end;
end;

function TDDThread.Callback(Progress: Int64; Error: DWORD): Boolean;
begin
  FProgress := Progress;
  if Error <> ERROR_SUCCESS then
  begin
    FError := Error;
    FSuccess := False;
    FExceptionMessage := 'Disk I/O failed: Win32 error ' + IntToStr(Error) +
      ': ' + SysErrorMessage(Error);
  end;
  
  // Calculate blocks from bytes
  if FBlockSize > 0 then
    FBlocksProcessed := Progress div FBlockSize;

  try
    Synchronize(SyncProgress);
  except
  end;
  Result := Terminated or (Error <> ERROR_SUCCESS);
end;

procedure TDDThread.Execute;
begin
  try
    try
      DoDD(FInFile, FOutFile, FBlockSize, FCount, FSkip, FSeek, FNoTruncateOut, FStopType, Callback);
    except
      on E: Exception do
      begin
        if Assigned(FOwner) then
        begin
          FSuccess := False;
          FExceptionMessage := 'Error: ' + E.ClassName + ': ' + E.Message;
          Synchronize(SyncLog);
        end;
      end;
    end;
  finally
    FFinished := True;
    Synchronize(DoCompleted);
  end;
end;

procedure TDDThread.SyncLog;
begin
  if Assigned(FOwner) then
    FOwner.HandleLog(FExceptionMessage, llError);
end;

{ TMainForm }

procedure TMainForm.InitializeLogging;
var
  LogDir: string;
begin
  // Logs are per-user writable data, not executable DLL payloads.
  LogDir := GetEnvironmentVariable('LOCALAPPDATA');
  if LogDir = '' then
    LogDir := GetEnvironmentVariable('APPDATA');
  if LogDir <> '' then
    LogDir := IncludeTrailingPathDelimiter(LogDir) + 'ImageWriter\Logs\'
  else
    LogDir := ExtractFilePath(ParamStr(0)) + 'log\';
  if not DirectoryExists(LogDir) then
    ForceDirectories(LogDir);
  FLogFileName := LogDir + 'ImageWriter_' + FormatDateTime('yyyymmdd', Now) + '.log';
  CleanupOldLogs(LogDir);
  
  if not Assigned(FLogHTML) then
    FLogHTML := TStringList.Create;
  FLogHTML.Clear;
  RebuildLogView;

  // Receive the original severity from LogUtils.  The old SetDebug adapter
  // only accepted text and converted every low-level error to INFO.
  TLogUtils.SetLogCallback(HandleLogFromUtils);
  HandleLog('Log file: ' + FLogFileName + #13#10, llDebug);
end;

procedure TMainForm.InitializeUI;
begin
  {$IFDEF IMAGEWRITER_PRO}
  Application.Title := 'ImageWriter Pro';
  Caption := 'ImageWriter Pro ' + AppVersion;
  {$ELSE}
  Application.Title := 'ImageWriter';
  Caption := 'ImageWriter ' + AppVersion;
  {$ENDIF}
  
  // Initialize Taskbar List for Windows 7+
  try
    FTaskbarList := CreateComObject(CLSID_TaskbarList) as ITaskbarList3;
    if Assigned(FTaskbarList) then
      FTaskbarList.HrInit;
  except
    FTaskbarList := nil;
  end;
  
  // Initialize edit fields
  try
    EditIn.Text := '';
    EditBS.Text := '0';
    EditCount.Text := '0';
    EditSeek.Text := '0';
    EditSkip.Text := '0';
  except
    on E: Exception do
      HandleLog('Error setting edit fields: ' + E.Message, llError);
  end;
  
  try
    ProgressBar.Progress := 0;
  except
    on E: Exception do
      HandleLog('Error setting progress bar: ' + E.Message, llError);
  end;
  
  try
    UpdateButtonCaption;
  except
    on E: Exception do
      HandleLog('Error updating button caption: ' + E.Message, llError);
  end;
  
  try
    StatusBar.Panels[0].Text := '';
    StatusBar.Panels[1].Text := '';
    StatusBar.Panels[2].Text := '';
    StatusBar.Panels[3].Text := 'Idle';
  except
    on E: Exception do
      HandleLog('Error setting status bar: ' + E.Message, llError);
  end;
  
  // Настроить tooltip для ComboDevice (будет обновляться при смене устройства)
  if Assigned(ComboDevice) then
  begin
    ComboDevice.ShowHint := True;
    ComboDevice.Hint := 'Select target device';
  end;
end;

procedure TMainForm.InitializeEventHandlers;
begin
  ButtonBrowse.OnClick := ButtonBrowseClick;
  RadioGroupMode.OnClick := RadioGroupModeClick;
  EditIn.OnChange := EditInChange;
  EditIn.OnSelect := EditInChange;
  CheckAdvanced.OnClick := CheckAdvancedClick;
end;

procedure TMainForm.FormCreate(Sender: TObject);
begin
  FInitializing := True;
  // Disable maximize button
  BorderIcons := BorderIcons - [biMaximize];

  // Create HTML log buffer before InitializeLogging (which calls HandleLog)
  FLogHTML := TStringList.Create;

  // Set above normal priority for better disk I/O performance
  SetPriorityClass(GetCurrentProcess, ABOVE_NORMAL_PRIORITY_CLASS);
  
  // Initialize logging system
  InitializeLogging;
  
  // Enable drag & drop for the form
  DragAcceptFiles(Handle, True);
  
  // Initialize UI components
  InitializeUI;

  // Log startup information
  HandleLog('=== ImageWriter Startup ===', llInfo);
  HandleLog('Program Info:', llInfo);
  HandleLog('  Program Path: ' + ParamStr(0), llInfo);
  HandleLog('  Version: ' + AppVersion, llInfo);
  {$IFDEF IMAGEWRITER_PRO}
  HandleLog('  Edition: ImageWriter Pro', llInfo);
  {$ELSE}
  HandleLog('  Edition: ImageWriter', llInfo);
  {$ENDIF}
  HandleLog('  Author: Anton Zelenov', llInfo);
  HandleLog('  Email: tixset@gmail.com', llInfo);
  HandleLog('  GitHub: https://github.com/tixset/ImageWriter', llInfo);
  HandleLog('Workspace:', llInfo);
  HandleLog('  Computer: ' + GetEnvironmentVariable('COMPUTERNAME'), llInfo);
  HandleLog('  User: ' + GetEnvironmentVariable('USERNAME'), llInfo);
  HandleLog('IsProcessElevated: ' + BoolToStr(IsProcessElevated, True), llInfo);
  HandleLog('IsVistaOrLater: ' + BoolToStr(IsVistaOrLater, True), llInfo);
  HandleLog('=================================' + #13#10, llInfo);
  
  // Create one-shot refresh timer (fires after USB device settles, replaces Sleep(1000))
  FRefreshTimer := TTimer.Create(Self);
  FRefreshTimer.Interval := 1000;
  FRefreshTimer.Enabled := False;
  FRefreshTimer.OnTimer := RefreshTimerFired;

  // Initialize state variables
  FLastLogProgress := 0;
  {$IFNDEF IMAGEWRITER_PRO}
  FWorkerProcess := 0;
  FWorkerPipe := nil;
  FWorkerPipeName := '';
  {$ENDIF}
  FUseElevation := False;
  {$IFDEF IMAGEWRITER_PRO}
  FServiceClient := nil;
  {$ENDIF}
  FOriginalPriority := NORMAL_PRIORITY_CLASS;
  FProgressTotalIsEstimate := False;
  FQuietModeActive := False;
  FLastPartitionTableType := pttUnknown;
  FLastPartitionCount := 0;
  SetLength(FVolumeHandles, 0);
  
  // Инициализация health tracking
  FSpeedWarningThreshold := 5.0; // MB/s для USB 3.0
  FHealthManager := TDeviceHealthManager.Create(HandleDeviceHealthLog);
  
  // Check for --debug command line argument
  FDebugMode := False;
  if (ParamCount > 0) and (LowerCase(ParamStr(1)) = '--debug') then
  begin
    FDebugMode := True;
    HandleLog('Debug mode enabled via --debug argument', llInfo);
  end;
  
  // Setup event handlers
  InitializeEventHandlers;
  
  // Create settings manager and load settings
  FSettingsManager := TSettingsManager.Create;
  LoadFileHistory;
  LoadSettings;
  
  // Initialize advanced controls visibility
  UpdateAdvancedControls;
  
  {$IFDEF IMAGEWRITER_PRO}
  // Connect to Windows Service (no UAC required)
  if IsProcessElevated then
    HandleLog('Process is elevated; privileged operations will use direct access.', llDebug)
  else
    ConnectToService;
  {$ENDIF}

  // Set ready state
  StatusBar.Panels[3].Text := 'Idle';
  HandleLog('Ready!' + #13#10, llInfo);

  // Apply system dark/light theme
  ApplyTheme(IsSystemDarkMode);

  // Defer initial device scan to after window appears (avoids blocking FormCreate)
  FInitializing := False;
  FRefreshTimer.Enabled := True;
end;

procedure TMainForm.FormDestroy(Sender: TObject);
begin
  // Disable drag & drop
  DragAcceptFiles(Handle, False);
  
  {$IFDEF IMAGEWRITER_PRO}
  // Disconnect from service (service keeps running for other instances)
  DisconnectFromService;
  {$ENDIF}
  
  // Terminate worker process if running
  {$IFNDEF IMAGEWRITER_PRO}
  if Assigned(FThread) and (FThread is TWorkerIPCThread) then
  begin
    TWorkerIPCThread(FThread).SendCancel;
    FThread.Terminate;
    FThread.WaitFor;
    FThread := nil;
  end;
  {$ENDIF}

  SaveFileHistory;
  SaveSettings;

  // If a scan thread is still running (e.g. user closes window early),
  // signal it to stop and wait for Execute to return before we destroy
  // the form's memory (scan data, handles, etc.).
  if Assigned(FScanThread) then
  begin
    FScanThread.Terminate;
    FScanThread.WaitFor;   // < 2 s with the REMOVABLE-skip fix
    FreeAndNil(FScanThread);
  end;
  FreeAndNil(FScanList);
  FreeAndNil(FScanMapLetters);
  FreeAndNil(FScanMapSize);
  if Assigned(FLoaderForm) then
  begin
    FLoaderForm.HideLoader;
    FreeAndNil(FLoaderForm);
  end;

  // Destroy managers
  FSettingsManager.Free;
  FHealthManager.Free;
  
  TLogUtils.SetLogCallback(nil);
  FreeAndNil(FLogHTML);
end;

{ ============================================================
  System theme detection and application
  ============================================================ }

function TMainForm.IsSystemDarkMode: Boolean;
var
  Reg: TRegistry;
begin
  Result := False;
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_CURRENT_USER;
    if Reg.OpenKeyReadOnly('\Software\Microsoft\Windows\CurrentVersion\Themes\Personalize') then
    begin
      if Reg.ValueExists('AppsUseLightTheme') then
        Result := Reg.ReadInteger('AppsUseLightTheme') = 0;
      Reg.CloseKey;
    end;
  finally
    Reg.Free;
  end;
end;

procedure TMainForm.ApplyTheme(Dark: Boolean);
var
  Reg: TRegistry;
  StylesDir, StyleFile: string;
  Handle: TStyleManager.TStyleServicesHandle;
begin
  FDarkMode := Dark;

  // Resolve Delphi VCL styles directory from registry
  StylesDir := '';
  Reg := TRegistry.Create(KEY_READ);
  try
    Reg.RootKey := HKEY_LOCAL_MACHINE;
    if Reg.OpenKeyReadOnly('SOFTWARE\WOW6432Node\Embarcadero\BDS\23.0') then
    begin
      if Reg.ValueExists('RootDir') then
        StylesDir := IncludeTrailingPathDelimiter(Reg.ReadString('RootDir'))
                     + 'Redist\styles\Vcl\';
      Reg.CloseKey;
    end;
  finally
    Reg.Free;
  end;

  if Dark then
    StyleFile := StylesDir + 'Windows10Dark.vsf'
  else
    StyleFile := StylesDir + 'Windows10.vsf';

  // Load style and apply directly via handle — avoids any name-lookup errors.
  // Fall back to built-in 'Windows' style if file is missing or load fails.
  if FileExists(StyleFile) then
  begin
    try
      Handle := TStyleManager.LoadFromFile(StyleFile);
      if Handle <> nil then
        TStyleManager.SetStyle(Handle)
      else
        TStyleManager.TrySetStyle('Windows');
    except
      TStyleManager.TrySetStyle('Windows');
    end;
  end
  else
    TStyleManager.TrySetStyle('Windows');

  // ProgressBar: TGauge — invert fore/back colors in dark mode
  if Dark then
  begin
    ProgressBar.ForeColor := clWhite;
    ProgressBar.BackColor := RGB(30, 30, 30);
  end
  else
  begin
    ProgressBar.ForeColor := clBlack;
    ProgressBar.BackColor := clWhite;
  end;

  // HtmlLog renders HTML content — update its CSS independently of VCL styles
  RebuildLogView;
end;

procedure TMainForm.WMSettingChange(var Msg: TMessage);
begin
  inherited;
  // lParam points to the changed setting name; "ImmersiveColorSet" means theme switch
  if (Msg.lParam <> 0) and (string(PChar(Msg.lParam)) = 'ImmersiveColorSet') then
    ApplyTheme(IsSystemDarkMode);
end;

procedure TMainForm.CleanupOldLogs(const LogDir: string);
var
  SR: TSearchRec;
  LogFiles: TStringList;
  TotalSize: Int64;
  i: Integer;
  FilePath: string;
const
  MAX_LOG_SIZE = 100 * 1024 * 1024; // 100 MB
begin
  TotalSize := 0;
  LogFiles := TStringList.Create;
  try
    // Collect all log files and their sizes
    if FindFirst(LogDir + 'ImageWriter_*.log', faAnyFile, SR) = 0 then
    begin
      repeat
        if (SR.Attr and faDirectory) = 0 then
        begin
          FilePath := LogDir + SR.Name;
          LogFiles.AddObject(FilePath, TObject(SR.Size));
          TotalSize := TotalSize + SR.Size;
        end;
      until FindNext(SR) <> 0;
      FindClose(SR);
    end;
    
    // If total size exceeds limit, delete old files
    if TotalSize > MAX_LOG_SIZE then
    begin
      // Sort by name (files named with date, so sorting by name = by date)
      LogFiles.Sort;
      
      // Delete old files until we reach acceptable size (50% of limit)
      i := 0;
      while (TotalSize > MAX_LOG_SIZE div 2) and (i < LogFiles.Count) do
      begin
        FilePath := LogFiles[i];
        // Do not delete current log file
        if FilePath <> FLogFileName then
        begin
          try
            DeleteFile(FilePath);
            TotalSize := TotalSize - Integer(LogFiles.Objects[i]);
          except
            // Ignore deletion errors
          end;
        end;
        Inc(i);
      end;
    end;
  finally
    LogFiles.Free;
  end;
end;

procedure TMainForm.GetDiskInfoWMI(DiskNumber: Integer);
var
  DevMgr: TDeviceManager;
  Info: TFullDiskInfo;
  BenchMgr: TDeviceBenchmark;
  SMARTData: TSMARTData;
  SMARTAvailable: Boolean;
  ActualDiskSize: Int64;
{$IFDEF IMAGEWRITER_PRO}
  Response: string;
  Lines: TStringList;
  i: Integer;
{$ENDIF}
begin
  {$IFDEF IMAGEWRITER_PRO}
  // A non-elevated Pro GUI delegates privileged queries to the service.
  if not IsProcessElevated then
  begin
    Response := SendWorkerCommand('GETDISKINFO|' + IntToStr(DiskNumber));
    if (Response <> '') and (Pos('ERROR:', Response) <> 1) then
    begin
      Lines := TStringList.Create;
      try
        Lines.Text := Response;
        for i := 0 to Lines.Count - 1 do
          HandleLog(Lines[i], llInfo);
      finally
        Lines.Free;
      end;
    end;
  end;
  // Fall through to run SMART / health analysis below.
  {$ENDIF}

  DevMgr := TDeviceManager.Create;
  try
    if DevMgr.GetFullDiskInfoWMI(DiskNumber, Info) then
    begin
      {$IFNDEF IMAGEWRITER_PRO}
      HandleLog('=== Device Information ===', llInfo);
      
      // Hardware
      HandleLog('Hardware:', llInfo);
      if Info.Model <> '' then
        HandleLog('  Model: ' + Info.Model, llInfo);
      if Info.Manufacturer <> '' then
        HandleLog('  Manufacturer: ' + Info.Manufacturer, llInfo);
      if Info.SerialNumber <> '' then
        HandleLog('  Serial Number: ' + Info.SerialNumber, llInfo);
      if Info.FirmwareRevision <> '' then
        HandleLog('  Firmware: ' + Info.FirmwareRevision, llInfo);
      if Info.Size > 0 then
        HandleLog('  Capacity: ' + TFileOperations.BytesToHuman(Info.Size), llInfo);
      
      // Connection
      HandleLog('Connection:', llInfo);
      if Info.InterfaceType <> '' then
        HandleLog('  Interface: ' + Info.InterfaceType, llInfo);
      if Info.MediaType <> '' then
        HandleLog('  Media Type: ' + Info.MediaType, llInfo);
      if (Info.USBVID <> '') and (Info.USBPID <> '') then
        HandleLog('  USB VID:PID: ' + Info.USBVID + ':' + Info.USBPID, llInfo);
      if Info.PNPDeviceID <> '' then
        HandleLog('  Device ID: ' + Info.PNPDeviceID, llDebug);
      
      // Geometry
      if (Info.BytesPerSector > 0) or (Info.SectorsPerTrack > 0) then
      begin
        HandleLog('Geometry:', llInfo);
        if Info.BytesPerSector > 0 then
          HandleLog('  Bytes per sector: ' + IntToStr(Info.BytesPerSector), llInfo);
        if Info.SectorsPerTrack > 0 then
          HandleLog('  Sectors per track: ' + IntToStr(Info.SectorsPerTrack), llInfo);
      end;

      HandleLog('=================================' + #13#10, llInfo);
      {$ENDIF} // IMAGEWRITER_PRO

      {$IFDEF IMAGEWRITER_PRO}
      if not IsProcessElevated then
      begin
        // WMI does not require elevation. Use it for the same basic health
        // classification as the standard build, while raw disk operations stay
        // inside the authenticated service. This also supplies ComboDevice's
        // health icon, colour and tooltip in the non-elevated Pro GUI.
        SMARTData := Default(TSMARTData);
        ActualDiskSize := GetPhysicalDiskSize('\\.\PhysicalDrive' + IntToStr(DiskNumber));
        FHealthManager.AnalyzeDiskHealth(DiskNumber, Info, False, SMARTData,
          ActualDiskSize, False);
        Exit;
      end;
      {$ENDIF}

      // Получить SMART данные и выполнить диагностику
      BenchMgr := TDeviceBenchmark.Create('\\.\PhysicalDrive' + IntToStr(DiskNumber));
      try
        SMARTAvailable := BenchMgr.GetSMARTData(SMARTData);
        ActualDiskSize := GetPhysicalDiskSize('\\.\PhysicalDrive' + IntToStr(DiskNumber));
        FHealthManager.AnalyzeDiskHealth(DiskNumber, Info, SMARTAvailable, SMARTData, ActualDiskSize);
      finally
        BenchMgr.Free;
      end;
    end
    else
    begin
      {$IFNDEF IMAGEWRITER_PRO}
      // WMI failed - perform basic health check without device info
      HandleLog('WMI: Unable to get disk information', llWarning);
      HandleLog('Performing basic health check without WMI data...' + #13#10, llInfo);
      {$ENDIF}
      
      {$IFDEF IMAGEWRITER_PRO}
      if not IsProcessElevated then
      begin
        HandleLog('Raw health checks skipped: the Pro GUI is not elevated.', llInfo);
        Exit;
      end;
      {$ENDIF}

      // Попробовать получить SMART данные и выполнить базовую диагностику
      BenchMgr := TDeviceBenchmark.Create('\\.\PhysicalDrive' + IntToStr(DiskNumber));
      try
        SMARTAvailable := BenchMgr.GetSMARTData(SMARTData);
        ActualDiskSize := GetPhysicalDiskSize('\\.\PhysicalDrive' + IntToStr(DiskNumber));
        FHealthManager.AnalyzeDiskHealth(DiskNumber, Info, SMARTAvailable, SMARTData, ActualDiskSize);
      finally
        BenchMgr.Free;
      end;
    end;
  finally
    DevMgr.Free;
  end;
end;

procedure TMainForm.PartitionAnalyzerLog(S: string; Level: TLogLevel);
begin
  HandleLog(S, Level);
end;

procedure TMainForm.HandleDeviceHealthLog(S: string; Level: DeviceHealthManager.THealthLogLevel);
begin
  case Level of
    DeviceHealthManager.hllWarning: HandleLog(S, llWarning);
    DeviceHealthManager.hllError:   HandleLog(S, llError);
    DeviceHealthManager.hllDebug:   HandleLog(S, llDebug);
  else
    HandleLog(S, llInfo);
  end;
end;

procedure TMainForm.ShowHealthReport;
var
  DiskNumber: Integer;
begin
  DiskNumber := ExtractDiskNumberFromCombo(ComboDevice.ItemIndex);
  if DiskNumber < 0 then
  begin
    ShowMessage('Please select a device first');
    Exit;
  end;
  if FHealthManager.GetStatus(DiskNumber) = dhsUnknown then
  begin
    HandleLog('Health Report requested: starting on-demand device diagnostics...', llInfo);
    GetDiskInfoWMI(DiskNumber);
  end;
  ShowMessage(FHealthManager.BuildHealthReport(DiskNumber));
end;

function TMainForm.ValidateDeviceForWrite(DiskNumber: Integer): Boolean;
var
  WarnCount, CritCount: Integer;
  Validation: THealthValidationResult;
begin
  Result := True;
  Validation := FHealthManager.GetValidation(DiskNumber, WarnCount, CritCount);
  case Validation of
    hvrBlock:
      begin
        ShowMessage('CRITICAL DEVICE ERROR!' + #13#10 + #13#10 +
                   'This device has critical health issues.' + #13#10 +
                   'Writing to this device is BLOCKED to prevent data loss.' + #13#10 + #13#10 +
                   'Issues: ' + IntToStr(CritCount) + ' critical' + #13#10 +
                   'Recommendation: Replace this device immediately.');
        Result := False;
      end;
    hvrWarn:
      begin
        if MessageDlg('Device Health Warning' + #13#10 + #13#10 +
                     'This device has ' + IntToStr(WarnCount) + ' health warning(s).' + #13#10 +
                     'Writing to this device may result in data loss or corruption.' + #13#10 + #13#10 +
                     'Do you want to continue anyway?',
                     mtWarning, [mbYes, mbNo], 0) = mrNo then
          Result := False;
      end;
  end;
end;

procedure TMainForm.ShowAllPartitions(const DevicePath: string; DiskSize: Int64);
{$IFDEF IMAGEWRITER_PRO}
var
  Response: string;
  Lines: TStringList;
  i: Integer;
  Line: string;
  Level: TLogLevel;
  Analyzer: TPartitionAnalyzer;
{$ELSE}
var
  Analyzer: TPartitionAnalyzer;
{$ENDIF}
begin
{$IFDEF IMAGEWRITER_PRO}
  if IsProcessElevated then
  begin
    Analyzer := TPartitionAnalyzer.Create(PartitionAnalyzerLog);
    try
      Analyzer.ShowAllPartitions(DevicePath, DiskSize);
    finally
      Analyzer.Free;
    end;
    Exit;
  end;

  // Non-elevated Pro process cannot open physical drives for reading;
  // delegate to the service which runs as LocalSystem.
  Response := SendWorkerCommand('GETPARTITIONS|' + DevicePath + '|' + IntToStr(DiskSize));
  if (Response <> '') and (Pos('ERROR:', Response) <> 1) then
  begin
    Lines := TStringList.Create;
    try
      Lines.Text := Response;
      for i := 0 to Lines.Count - 1 do
      begin
        Line := Lines[i];
        Level := llInfo;
        // Newer services preserve the analyzer's severity. Plain lines remain
        // supported for compatibility with an older installed service.
        if (Length(Line) >= 8) and (Copy(Line, 1, 6) = 'IWLOG:') and
           (Line[8] = '|') then
        begin
          case Line[7] of
            'D': Level := llDebug;
            'W': Level := llWarning;
            'E': Level := llError;
          end;
          Delete(Line, 1, 8);
        end;
        HandleLog(Line, Level);
      end;
    finally
      Lines.Free;
    end;
  end
  else if Response <> '' then
    HandleLog(Response, llError);
{$ELSE}
  Analyzer := TPartitionAnalyzer.Create(PartitionAnalyzerLog);
  try
    Analyzer.ShowAllPartitions(DevicePath, DiskSize);
  finally
    Analyzer.Free;
  end;
{$ENDIF}
end;

procedure TMainForm.CheckShowFixedClick(Sender: TObject);
begin
  if FInitializing then Exit;
  PopulateDevices;
end;

procedure TMainForm.CheckAdvancedClick(Sender: TObject);
begin
  UpdateAdvancedControls;
end;

procedure TMainForm.UpdateAdvancedControls;
var
  ShowAdvanced: Boolean;
begin
  ShowAdvanced := CheckAdvanced.Checked;
  
  // Show/hide labels
  LabelBS.Enabled := ShowAdvanced;
  LabelCount.Enabled := ShowAdvanced;
  LabelSeek.Enabled := ShowAdvanced;
  LabelSkip.Enabled := ShowAdvanced;
  
  // Show/hide edit controls
  EditBS.Enabled := ShowAdvanced;
  EditCount.Enabled := ShowAdvanced;
  EditSeek.Enabled := ShowAdvanced;
  EditSkip.Enabled := ShowAdvanced;
  
  // Show/hide checkboxes
  CheckShowFixed.Enabled := ShowAdvanced;
  CheckVerifyHash.Enabled := ShowAdvanced;

  if Assigned(ComboHashAlgo) then
    ComboHashAlgo.Enabled := ShowAdvanced;
end;

procedure TMainForm.UpdateDeviceInfo;
begin
  if ComboDevice.ItemIndex < 0 then
    Exit;
end;

procedure TMainForm.ButtonRefreshClick(Sender: TObject);
begin
  HandleLog('Refreshing device list...', llInfo);
  PopulateDevices;
  HandleLog('Device list refreshed', llInfo);
end;

procedure TMainForm.SetQuietMode(Enabled: Boolean);
var
  CurrentPriority: DWORD;
begin
  if Enabled then
  begin
    // Save current priority and lower it
    CurrentPriority := GetPriorityClass(GetCurrentProcess);
    if CurrentPriority <> 0 then
      FOriginalPriority := CurrentPriority;

    SetPriorityClass(GetCurrentProcess, IDLE_PRIORITY_CLASS);
    HandleLog('Process priority lowered to IDLE', llInfo);
    
    // Minimize window
    Application.Minimize;
    WindowState := wsMinimized;

    FQuietModeActive := True;
    ButtonQuietMode.Caption := 'Normal Mode';
  end
  else
  begin
    // Restore original priority
    if FOriginalPriority <> 0 then
    begin
      SetPriorityClass(GetCurrentProcess, FOriginalPriority);
      HandleLog('Process priority restored to ' + IntToStr(FOriginalPriority), llInfo);
    end;
    
    // Restore window
    Application.Restore;
    WindowState := wsNormal;

    FQuietModeActive := False;
    ButtonQuietMode.Caption := 'Quiet Mode';
  end;
end;

procedure TMainForm.ButtonQuietModeClick(Sender: TObject);
begin
  SetQuietMode(not FQuietModeActive);
end;

procedure TMainForm.WMDropFiles(var Msg: TMessage);
var
  hDrop: THandle;
  FileCount, i, FileNameLen: Integer;
  FileName: array[0..MAX_PATH] of Char;
begin
  hDrop := THandle(Msg.WParam);
  try
    FileCount := DragQueryFile(hDrop, $FFFFFFFF, nil, 0);
    if FileCount > 0 then
    begin
      // Use the first file
      FileNameLen := DragQueryFile(hDrop, 0, FileName, SizeOf(FileName));
      if FileNameLen > 0 then
      begin
        EditIn.Text := FileName;
        AddToFileHistory(FileName);
        HandleLog('File dropped: ' + FileName, llInfo);
        
        // Log additional files if multiple were dropped
        if FileCount > 1 then
        begin
          HandleLog(Format('Note: %d files dropped, using first file only', [FileCount]), llInfo);
          for i := 1 to FileCount - 1 do
          begin
            FileNameLen := DragQueryFile(hDrop, i, FileName, SizeOf(FileName));
            if FileNameLen > 0 then
              HandleLog('  Ignored: ' + FileName, llInfo);
          end;
        end;
      end;
    end;
  finally
    DragFinish(hDrop);
  end;
end;

procedure TMainForm.ProcessPartitions(const filePath: string; TableType: TPartitionTableType; var Partitions: array of TPartitionEntry; PartitionCount: Integer);
var
  I: Integer;
  PartitionInfo: string;
  SafePartitionCount: Integer;
  TableTypeName: string;
begin
  // TPartitionEntry contains managed strings. Copying it with Move bypasses
  // Delphi reference counting and leaves dangling string pointers after the
  // source array goes out of scope.
  SafePartitionCount := PartitionCount;
  if SafePartitionCount < 0 then
    SafePartitionCount := 0;
  if SafePartitionCount > Length(Partitions) then
    SafePartitionCount := Length(Partitions);
  if SafePartitionCount > Length(FLastPartitions) then
    SafePartitionCount := Length(FLastPartitions);

  FLastPartitionTableType := TableType;
  FLastPartitionCount := SafePartitionCount;

  for I := 0 to SafePartitionCount - 1 do
    FLastPartitions[I] := Partitions[I];
  for I := SafePartitionCount to High(FLastPartitions) do
    FLastPartitions[I] := Default(TPartitionEntry);
  
  // Determine table type name
  case TableType of
    pttMBR: TableTypeName := 'MBR';
    pttGPT: TableTypeName := 'GPT';
  else
    TableTypeName := 'Unknown';
  end;
  
  if SafePartitionCount > 0 then
  begin
    PartitionInfo := FormatPartitionInfo(Partitions, SafePartitionCount);
    HandleLog(PartitionInfo, llInfo);
    HandleLog(Format('Successfully read %d partition(s) from %s table', [SafePartitionCount, TableTypeName]), llInfo);
  end
  else
    HandleLog(Format('No %s partitions found', [TableTypeName]), llWarning);
end;

procedure TMainForm.RadioGroupModeClick(Sender: TObject);
begin
  try
    RecalculateBlockSizeAndCount;
    UpdateButtonCaption;
  except
    on E: Exception do
      HandleLog('Error in RadioGroupModeClick: ' + E.Message, llError);
  end;
end;

procedure TMainForm.EditInChange(Sender: TObject);
var
  filePath: string;
  PartitionTableType: TPartitionTableType;
  Partitions: array[0..127] of TPartitionEntry;
  PartitionCount: Integer;
  archiveType: TArchiveType;
begin
  filePath := Trim(EditIn.Text);
  
  // Check for special devices first
  if IsSpecialDevice(filePath) then
  begin
    HandleLog('Selected special device: ' + filePath, llInfo);
    if filePath = '/dev/zero' then
      HandleLog('Device type: Zero-filled data stream', llInfo)
    else if filePath = '/dev/random' then
      HandleLog('Device type: Random data stream (MT19937)', llInfo)
    else if filePath = '/dev/null' then
      HandleLog('Device type: Null device (discard)', llInfo)
    else if filePath = '-' then
      HandleLog('Device type: Standard input/output', llInfo);
    RecalculateBlockSizeAndCount;
    Exit;
  end;
  
  // If file path is not empty and file exists, log info and recalculate
  if (filePath <> '') and FileExists(filePath) then
  begin
    HandleLog('Selected file: ' + filePath, llInfo);
    HandleLog('Source-file drive type: ' + GetDriveTypeString(filePath), llInfo);
    
    // Detect archive type first
    archiveType := TArchiveHandler.DetectArchiveType(filePath);
    
    // Determine file type
    case archiveType of
      atTarGz: HandleLog('File type: Archive (TAR.GZ)', llInfo);
      atTarXz: HandleLog('File type: Archive (TAR.XZ)', llInfo);
      atXZ: HandleLog('File type: Archive (XZ)', llInfo);
      atZip: HandleLog('File type: Archive (ZIP)', llInfo);
      atGZip: HandleLog('File type: Archive (GZIP)', llInfo);
      atBZip2: HandleLog('File type: Archive (BZIP2)', llInfo);
      at7Zip: HandleLog('File type: Archive (7z)', llInfo);
    else
      HandleLog('File type: Disk image', llInfo);
    end;

    // Analyze partition table (only for Write mode)
    if (RadioGroupMode.ItemIndex = 0) then // Write mode
    begin
      try
        HandleLog('Analyzing partition table...', llDebug);
        
        // Check if it's an archive - analyze contents without extraction
        if archiveType <> atNone then
        begin
          HandleLog('Analyzing partition table inside archive (streaming first 64KB)...', llDebug);
          PartitionTableType := TArchivePartitionReader.DetectPartitionTableInArchive(filePath, archiveType);
        end
        else
        begin
          // Regular file - direct analysis
          PartitionTableType := DetectPartitionTableType(filePath);
        end;
        
        case PartitionTableType of
          pttMBR:
            begin
              HandleLog('Partition-table detector result: MBR', llInfo);
              
              if archiveType <> atNone then
                PartitionCount := TArchivePartitionReader.ParseMBRPartitionsFromArchive(filePath, archiveType, Partitions)
              else
                PartitionCount := ParseMBRPartitions(filePath, Partitions);
                
              ProcessPartitions(filePath, PartitionTableType, Partitions, PartitionCount);
            end;
          pttGPT:
            begin
              HandleLog('Partition-table detector result: GPT', llInfo);
              
              if archiveType <> atNone then
                PartitionCount := TArchivePartitionReader.ParseGPTPartitionsFromArchive(filePath, archiveType, Partitions)
              else
                PartitionCount := ParseGPTPartitions(filePath, Partitions);
                
              ProcessPartitions(filePath, PartitionTableType, Partitions, PartitionCount);
            end;
          pttUnknown:
            begin
              HandleLog('Partition-table detector result: no supported table found', llWarning);
              FLastPartitionTableType := pttUnknown;
              FLastPartitionCount := 0;
            end;
        end;
      except
        on E: Exception do
          HandleLog('Error analyzing partitions: ' + E.Message, llError);
      end;
    end;

    RecalculateBlockSizeAndCount;
  end
  else if filePath = '' then
  begin
    // File path cleared, recalculate with device only
    RecalculateBlockSizeAndCount;
  end;
end;

procedure TMainForm.WMDeviceChange(var Msg: TMessage);
const
  DBT_DEVICEARRIVAL = $8000;
  DBT_DEVICEREMOVECOMPLETE = $8004;
begin
  // Update device list on connect/disconnect
  if (Msg.wParam = DBT_DEVICEARRIVAL) or (Msg.wParam = DBT_DEVICEREMOVECOMPLETE) then
  begin
    HandleLog('Device change detected, refreshing device list...', llDebug);
    // Post message to refresh devices after Windows finishes processing device change
    // This avoids COM reentrancy error when calling WMI from within WM_DEVICECHANGE handler
    PostMessage(Handle, WM_REFRESH_DEVICES, 0, 0);
  end;
  inherited;
end;

procedure TMainForm.WMRefreshDevices(var Msg: TMessage);
begin
  // Start a one-shot 1-second timer so we don't block the UI thread with Sleep(1000).
  // The timer fires RefreshTimerFired which re-scans devices after USB has settled.
  FRefreshTimer.Enabled := True;
end;

procedure TMainForm.RefreshTimerFired(Sender: TObject);
begin
  FRefreshTimer.Enabled := False; // one-shot
  try
    PopulateDevices;
  except
    on E: Exception do
      HandleLog('Error populating devices: ' + E.Message, llError);
  end;
end;

procedure TMainForm.GetLogLevelFormat(Level: TLogLevel; out levelStr: string; out color: TColor);
begin
  // Default initialization
  levelStr := '[INFO]   ';
  color := clBlack;
  
  case Level of
    llDebug:
      begin
        levelStr := '[DEBUG]  ';
        color := clGray;
      end;
    llInfo:
      begin
        levelStr := '[INFO]   ';
        color := clBlack;
      end;
    llWarning:
      begin
        levelStr := '[WARNING]';
        color := clOlive;
      end;
    llError:
      begin
        levelStr := '[ERROR]  ';
        color := clRed;
      end;
  end;
end;

function TMainForm.HtmlEncode(const S: string): string;
begin
  Result := S;
  Result := StringReplace(Result, '&',  '&amp;',  [rfReplaceAll]);
  Result := StringReplace(Result, '<',  '&lt;',   [rfReplaceAll]);
  Result := StringReplace(Result, '>',  '&gt;',   [rfReplaceAll]);
  Result := StringReplace(Result, '"',  '&quot;', [rfReplaceAll]);

  // HtmlViewer may collapse CR/LF inside a generated span even when the parent
  // div requests preformatted whitespace. Convert every newline convention to
  // explicit HTML breaks after escaping the message text.
  Result := StringReplace(Result, #13#10, '<br>', [rfReplaceAll]);
  Result := StringReplace(Result, #13, '<br>', [rfReplaceAll]);
  Result := StringReplace(Result, #10, '<br>', [rfReplaceAll]);
end;

function TMainForm.FormatLogMessageHtml(const S: string): string;
var
  colonPos: Integer;
  lbl, val: string;
  isHeader: Boolean;
begin
  // === / --- / *** → styled header
  isHeader := (Length(S) >= 3) and
              ((Copy(S, 1, 3) = '===') or (Copy(S, 1, 3) = '---') or (Copy(S, 1, 3) = '***'));
  if isHeader then
  begin
    Result := '<span class="hdr">' + HtmlEncode(S) + '</span>';
    Exit;
  end;

  // Simple "Label: value" pattern — first colon within 60 chars, no path chars
  colonPos := Pos(':', S);
  if (colonPos > 1) and (colonPos <= 61) then
  begin
    lbl := Copy(S, 1, colonPos - 1);
    if (Pos('/', lbl) = 0) and (Pos('\', lbl) = 0) and
       (Pos('http', LowerCase(lbl)) = 0) then
    begin
      val := Copy(S, colonPos + 1, Length(S) - colonPos);
      Result := '<span class="lbl">' + HtmlEncode(lbl) + ':</span>' +
                '<span class="val">' + HtmlEncode(val) + '</span>';
      Exit;
    end;
  end;

  Result := HtmlEncode(S);
end;

procedure TMainForm.RebuildLogView;
var
  sb: TStringBuilder;
  i: Integer;
  CSS: string;
const
  CSS_DARK  = 'body{margin:0;padding:4px;background:#1a1a1a;color:#d4d4d4;' +
              'font-family:Consolas,"Courier New",monospace;font-size:12px;line-height:1.4}' +
              'div{padding:1px 2px;white-space:pre-wrap;word-break:break-word}' +
              '.ts{color:#555}.inf{color:#4ec9b0;font-weight:bold}' +
              '.dbg{color:#808080;font-weight:bold}.wrn{color:#ff8c00;font-weight:bold}' +
              '.err{color:#f44747;font-weight:bold}.hdr{color:#569cd6;font-weight:bold}' +
              '.lbl{color:#dcdcaa;font-weight:bold}.val{color:#ce9178}' +
              '.ln-ok{background:#1b3a1b}.ln-wrn{background:#3a2800}.ln-err{background:#3a0000}';
  CSS_LIGHT = 'body{margin:0;padding:4px;background:#fafafa;color:#1e1e1e;' +
              'font-family:Consolas,"Courier New",monospace;font-size:12px;line-height:1.4}' +
              'div{padding:1px 2px;white-space:pre-wrap;word-break:break-word}' +
              '.ts{color:#999}.inf{color:#007070;font-weight:bold}' +
              '.dbg{color:#505050;font-weight:bold}.wrn{color:#8a4000;font-weight:bold}' +
              '.err{color:#cc0000;font-weight:bold}.hdr{color:#0000af;font-weight:bold}' +
              '.lbl{color:#6b5a00;font-weight:bold}.val{color:#7a3030}' +
              '.ln-ok{background:#dff0df}.ln-wrn{background:#fff3d0}.ln-err{background:#ffe8e8}';
begin
  if not Assigned(HtmlLog) or not Assigned(FLogHTML) then Exit;
  if FDarkMode then CSS := CSS_DARK else CSS := CSS_LIGHT;
  sb := TStringBuilder.Create;
  try
    sb.Append('<!DOCTYPE html><html><head><meta charset="UTF-8"><style>');
    sb.Append(CSS);
    sb.Append('</style></head><body>');
    for i := 0 to FLogHTML.Count - 1 do
      sb.Append(FLogHTML[i]);
    sb.Append('</body></html>');
    HtmlLog.LoadFromString(sb.ToString);
    HtmlLog.VScrollBarPosition := HtmlLog.VScrollBarRange;
  finally
    sb.Free;
  end;
end;

procedure TMainForm.WriteLogToFile(const LogLine: string);
var
  LogStream: TFileStream;
  LineBytes: TBytes;
begin
  if FLogFileName = '' then
    Exit;
  try
    if FileExists(FLogFileName) then
      LogStream := TFileStream.Create(FLogFileName, fmOpenWrite or fmShareDenyWrite)
    else
      LogStream := TFileStream.Create(FLogFileName, fmCreate or fmShareDenyWrite);
    try
      LineBytes := TEncoding.UTF8.GetBytes(LogLine + sLineBreak);
      LogStream.Seek(0, soEnd);
      if Length(LineBytes) > 0 then
        LogStream.WriteBuffer(LineBytes[0], Length(LineBytes));
    finally
      LogStream.Free;
    end;
  except
    // Ignore file write errors
  end;
end;

procedure TMainForm.LogWriteFailureDiagnostics(ErrorCode: DWORD);
type
  TDiskAttributes = packed record
    Version: DWORD;
    Reserved1: DWORD;
    Attributes: UInt64;
  end;
const
  IOCTL_DISK_IS_WRITABLE = $00070024;
  IOCTL_DISK_GET_DISK_ATTRIBUTES = $000700F0;
  DISK_ATTRIBUTE_OFFLINE = UInt64(1);
  DISK_ATTRIBUTE_READ_ONLY = UInt64(2);
var
  Reg: TRegistry;
  DeviceHandle: THandle;
  BytesReturned, IoError, PolicyValue: DWORD;
  Attributes: TDiskAttributes;
  Writable, HasDwDevGuard, HasDwProt, HasSpiderG3: Boolean;
  RawProbeSkipped: Boolean;
  HasStoragePolicy, HasRemovablePolicy, HasUserRemovablePolicy,
    HasBitLockerPolicy: Boolean;
  FilterDrivers, StorageUpperFilters, StorageLowerFilters: string;
  ThirdPartyStackFilters: string;
  DrWebAttachedToStorageStack, AcronisAttachedToStorageStack: Boolean;

  function KeyExists(const KeyName: string): Boolean;
  begin
    Reg.RootKey := HKEY_LOCAL_MACHINE;
    Result := Reg.KeyExists(KeyName);
  end;

  function ReadPolicyDword(const KeyName, ValueName: string;
    out Value: DWORD): Boolean;
  begin
    Result := False;
    Value := 0;
    Reg.RootKey := HKEY_LOCAL_MACHINE;
    if Reg.OpenKeyReadOnly(KeyName) then
    try
      if Reg.ValueExists(ValueName) then
      begin
        Value := DWORD(Reg.ReadInteger(ValueName));
        Result := True;
      end;
    finally
      Reg.CloseKey;
    end;
  end;

  procedure AppendFilter(const ServiceName: string);
  begin
    if KeyExists('SYSTEM\CurrentControlSet\Services\' + ServiceName) then
    begin
      if FilterDrivers <> '' then
        FilterDrivers := FilterDrivers + ', ';
      FilterDrivers := FilterDrivers + ServiceName;
    end;
  end;

  function ReadRegistryMultiString(const RootKey: HKEY; const KeyName,
    ValueName: string): string;
  var
    Key: HKEY;
    Data: TBytes;
    DataSize, DataType: DWORD;
    CharCount, I: Integer;
  begin
    Result := '';
    Key := 0;
    if RegOpenKeyEx(RootKey, PChar(KeyName), 0, KEY_READ, Key) <> ERROR_SUCCESS then
      Exit;
    try
      // Disk UpperFilters/LowerFilters are REG_MULTI_SZ. The TRegistry
      // convenience readers reject this type, so query the raw UTF-16 data.
      DataType := 0;
      DataSize := 0;
      if RegQueryValueEx(Key, PChar(ValueName), nil, @DataType, nil,
        @DataSize) <> ERROR_SUCCESS then
        Exit;
      if DataType <> REG_MULTI_SZ then
      begin
        Result := '<unexpected registry type ' + IntToStr(DataType) + '>';
        Exit;
      end;
      if DataSize = 0 then
        Exit;
      SetLength(Data, DataSize);
      if RegQueryValueEx(Key, PChar(ValueName), nil, @DataType, @Data[0],
        @DataSize) <> ERROR_SUCCESS then
      begin
        Result := '<Win32 error ' + IntToStr(GetLastError) + '>';
        Exit;
      end;
      CharCount := DataSize div SizeOf(Char);
      SetString(Result, PChar(@Data[0]), CharCount);
      for I := 1 to Length(Result) do
        if Result[I] = #0 then
          Result[I] := ',';
      Result := Trim(Result);
      while (Result <> '') and (Result[Length(Result)] = ',') do
        Delete(Result, Length(Result), 1);
    finally
      RegCloseKey(Key);
    end;
  end;

  function IsMicrosoftStorageFilter(const ServiceName: string): Boolean;
  begin
    Result := SameText(ServiceName, 'partmgr') or
      SameText(ServiceName, 'EhStorClass') or
      SameText(ServiceName, 'disk') or
      SameText(ServiceName, 'mountmgr') or
      SameText(ServiceName, 'WdFilter');
  end;

  function FilterCategory(const ServiceName, DisplayName, ImagePath: string): string;
  var
    Metadata: string;
  begin
    Metadata := UpperCase(ServiceName + ' ' + DisplayName + ' ' + ImagePath);
    if Pos('ACRONIS', Metadata) > 0 then
      Result := 'backup/storage management (Acronis)'
    else if (Pos('DR.WEB', Metadata) > 0) or (Pos('DWDEVGUARD', Metadata) > 0) then
      Result := 'antivirus/device control (Dr.Web)'
    else if (Pos('KASPERSKY', Metadata) > 0) or (Pos('KLIF', Metadata) > 0) then
      Result := 'antivirus/device control (Kaspersky)'
    else if (Pos('DLP', Metadata) > 0) or (Pos('SYMANTEC', Metadata) > 0) or
      (Pos('MCAFEE', Metadata) > 0) then
      Result := 'endpoint security/DLP'
    else if (Pos('CRYPT', Metadata) > 0) or (Pos('ENCRYPT', Metadata) > 0) then
      Result := 'encryption'
    else
      Result := 'unclassified third-party storage filter';
  end;

  procedure AnalyzeStackFilters(const FilterList, StackLevel: string);
  var
    Names: TStringList;
    I, StartMode: Integer;
    ServiceName, DisplayName, ImagePath, Category: string;
  begin
    if FilterList = '' then
      Exit;
    if FilterList[1] = '<' then
      Exit;
    Names := TStringList.Create;
    try
      Names.StrictDelimiter := True;
      Names.Delimiter := ',';
      Names.DelimitedText := FilterList;
      for I := 0 to Names.Count - 1 do
      begin
        ServiceName := Trim(Names[I]);
        if ServiceName = '' then
          Continue;
        if IsMicrosoftStorageFilter(ServiceName) then
        begin
          HandleLog('Storage filter ' + ServiceName + ' (' + StackLevel +
            '): Windows component', llDebug);
          Continue;
        end;

        DisplayName := '';
        ImagePath := '';
        StartMode := -1;
        Reg.RootKey := HKEY_LOCAL_MACHINE;
        if Reg.OpenKeyReadOnly('SYSTEM\CurrentControlSet\Services\' + ServiceName) then
        try
          if Reg.ValueExists('DisplayName') then
            DisplayName := Reg.ReadString('DisplayName');
          if Reg.ValueExists('ImagePath') then
            ImagePath := Reg.ReadString('ImagePath');
          if Reg.ValueExists('Start') then
            StartMode := Reg.ReadInteger('Start');
        finally
          Reg.CloseKey;
        end;
        Category := FilterCategory(ServiceName, DisplayName, ImagePath);
        HandleLog('Third-party disk filter detected: service=' + ServiceName +
          '; stack=' + StackLevel + '; display name=' + IfThen(DisplayName <> '',
          DisplayName, '<not available>') + '; category=' + Category +
          '; Start=' + IntToStr(StartMode) + '; ImagePath=' + ImagePath, llWarning);
        if ThirdPartyStackFilters <> '' then
          ThirdPartyStackFilters := ThirdPartyStackFilters + '; ';
        ThirdPartyStackFilters := ThirdPartyStackFilters + ServiceName +
          ' (' + Category + ')';
        if Pos('ACRONIS', UpperCase(ServiceName + ' ' + DisplayName + ' ' + ImagePath)) > 0 then
          AcronisAttachedToStorageStack := True;
      end;
    finally
      Names.Free;
    end;
  end;
begin
  HandleLog('=== Raw disk write failure diagnostics ===', llError);
  HandleLog('Win32 error ' + IntToStr(ErrorCode) + ': ' +
    SysErrorMessage(ErrorCode), llError);
  HandleLog('Target: ' + FDevicePath + '; elevated=' +
    BoolToStr(IsProcessElevated, True), llDebug);

  RawProbeSkipped := False;
  {$IFDEF IMAGEWRITER_PRO}
  if not IsProcessElevated then
  begin
    // The Pro GUI is intentionally non-elevated. The service already supplied
    // its raw-handle diagnostics, so a second local open would only produce a
    // misleading access-denied warning.
    RawProbeSkipped := True;
    DeviceHandle := INVALID_HANDLE_VALUE;
    HandleLog('GUI raw-device probe skipped (non-elevated Pro client); ' +
      'service diagnostics above are authoritative.', llDebug);
  end
  else
  {$ENDIF}
    DeviceHandle := CreateFile(PChar(FDevicePath), GENERIC_READ,
      FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING,
      FILE_ATTRIBUTE_NORMAL, 0);
  if DeviceHandle <> INVALID_HANDLE_VALUE then
  try
    BytesReturned := 0;
    SetLastError(ERROR_SUCCESS);
    Writable := DeviceIoControl(DeviceHandle, IOCTL_DISK_IS_WRITABLE,
      nil, 0, nil, 0, BytesReturned, nil);
    IoError := GetLastError;
    HandleLog('IOCTL_DISK_IS_WRITABLE=' + BoolToStr(Writable, True) +
      IfThen(Writable, '', ' (Win32 error ' + IntToStr(IoError) + ')'), llDebug);

    FillChar(Attributes, SizeOf(Attributes), 0);
    Attributes.Version := SizeOf(Attributes);
    BytesReturned := 0;
    if DeviceIoControl(DeviceHandle, IOCTL_DISK_GET_DISK_ATTRIBUTES,
      @Attributes, SizeOf(Attributes), @Attributes, SizeOf(Attributes),
      BytesReturned, nil) then
      HandleLog('Disk attributes: 0x' + IntToHex(Int64(Attributes.Attributes), 16) +
        '; readonly=' + BoolToStr((Attributes.Attributes and DISK_ATTRIBUTE_READ_ONLY) <> 0, True) +
        '; offline=' + BoolToStr((Attributes.Attributes and DISK_ATTRIBUTE_OFFLINE) <> 0, True), llDebug)
    else
      HandleLog('Disk attributes query failed: Win32 error ' +
        IntToStr(GetLastError), llWarning);
  finally
    CloseHandle(DeviceHandle);
  end
  else if not RawProbeSkipped then
    HandleLog('Diagnostic device open failed: Win32 error ' +
      IntToStr(GetLastError), llWarning);

  HasDwDevGuard := False;
  HasDwProt := False;
  HasSpiderG3 := False;
  HasStoragePolicy := False;
  HasRemovablePolicy := False;
  HasUserRemovablePolicy := False;
  HasBitLockerPolicy := False;
  FilterDrivers := '';
  StorageUpperFilters := '';
  StorageLowerFilters := '';
  ThirdPartyStackFilters := '';
  DrWebAttachedToStorageStack := False;
  AcronisAttachedToStorageStack := False;
  Reg := TRegistry.Create(KEY_READ);
  try
    HasDwDevGuard := KeyExists('SYSTEM\CurrentControlSet\Services\DwDevGuard');
    HasDwProt := KeyExists('SYSTEM\CurrentControlSet\Services\DwProt');
    HasSpiderG3 := KeyExists('SYSTEM\CurrentControlSet\Services\SpiderG3');
    AppendFilter('DwDevGuard');
    AppendFilter('DwProt');
    AppendFilter('SpiderG3');
    AppendFilter('WdFilter');
    AppendFilter('edpa');
    AppendFilter('klif');
    AppendFilter('klflt');
    AppendFilter('SophosED');
    AppendFilter('cbfltfs4');

    // These class filters are attached directly to the disk stack. Unlike a
    // mere installed application, their presence is concrete evidence that
    // they can inspect or deny this raw PhysicalDrive request.
    StorageUpperFilters := ReadRegistryMultiString(HKEY_LOCAL_MACHINE,
      'SYSTEM\CurrentControlSet\Control\Class\' +
      '{4D36E967-E325-11CE-BFC1-08002BE10318}', 'UpperFilters');
    StorageLowerFilters := ReadRegistryMultiString(HKEY_LOCAL_MACHINE,
      'SYSTEM\CurrentControlSet\Control\Class\' +
      '{4D36E967-E325-11CE-BFC1-08002BE10318}', 'LowerFilters');
    DrWebAttachedToStorageStack :=
      (Pos('DWDEVGUARD', UpperCase(StorageUpperFilters)) > 0) or
      (Pos('DWDEVGUARD', UpperCase(StorageLowerFilters)) > 0);
    AnalyzeStackFilters(StorageUpperFilters, 'UpperFilters');
    AnalyzeStackFilters(StorageLowerFilters, 'LowerFilters');
    HasStoragePolicy := ReadPolicyDword(
      'SYSTEM\CurrentControlSet\Control\StorageDevicePolicies',
      'WriteProtect', PolicyValue) and (PolicyValue <> 0);
    HasRemovablePolicy := KeyExists(
      'SOFTWARE\Policies\Microsoft\Windows\RemovableStorageDevices');
    Reg.RootKey := HKEY_CURRENT_USER;
    HasUserRemovablePolicy := Reg.KeyExists(
      'SOFTWARE\Policies\Microsoft\Windows\RemovableStorageDevices');
    HasBitLockerPolicy := ReadPolicyDword(
      'SOFTWARE\Policies\Microsoft\FVE', 'RDVDenyWriteAccess',
      PolicyValue) and (PolicyValue <> 0);
  finally
    Reg.Free;
  end;

  HandleLog('StorageDevicePolicies WriteProtect=' +
    BoolToStr(HasStoragePolicy, True) +
    '; computer RemovableStorageDevices policy key=' +
    BoolToStr(HasRemovablePolicy, True) +
    '; user RemovableStorageDevices policy key=' +
    BoolToStr(HasUserRemovablePolicy, True) +
    '; BitLocker removable-write policy=' +
    BoolToStr(HasBitLockerPolicy, True), llDebug);
  if FilterDrivers <> '' then
    HandleLog('Registered endpoint/security services (not proof of interception): ' +
      FilterDrivers, llDebug);
  HandleLog('Disk-class UpperFilters: ' + IfThen(StorageUpperFilters <> '',
    StorageUpperFilters, '<none>'), llDebug);
  HandleLog('Disk-class LowerFilters: ' + IfThen(StorageLowerFilters <> '',
    StorageLowerFilters, '<none>'), llDebug);
  if DrWebAttachedToStorageStack and AcronisAttachedToStorageStack then
  begin
    HandleLog('DIAGNOSIS: multiple third-party disk filters are attached: ' +
      'Dr.Web Device Guard and Acronis Storage Filter Management. Windows ' +
      'does not identify which individual filter returned ERROR_ACCESS_DENIED.', llError);
    HandleLog('RESOLUTION: add ImageWriter to the Dr.Web allow list and the ' +
      'Acronis Active Protection whitelist. Test one protection component at ' +
      'a time; do not leave either protection disabled.', llWarning);
  end
  else if DrWebAttachedToStorageStack then
  begin
    HandleLog('DIAGNOSIS: DwDevGuard is attached to the disk storage stack ' +
      'and is the most likely component denying the raw write.', llError);
    HandleLog('Evidence: raw WriteFile failed while Windows read-only and ' +
      'removable-media policy checks above did not report a write lock.', llError);
    HandleLog('RESOLUTION: ask the Dr.Web administrator to add ImageWriter.exe ' +
      '(and ImageWriterPro.exe/ImageWriterSvc.exe when used) to the trusted ' +
      'applications or raw-removable-media allow list.', llWarning);
  end
  else if AcronisAttachedToStorageStack and (ErrorCode = ERROR_ACCESS_DENIED) then
  begin
    HandleLog('DIAGNOSIS: Acronis Storage Filter Management is attached to ' +
      'the disk stack and is a likely source of the raw-write denial.', llError);
    HandleLog('Evidence: no Windows write-protect policy was found, but a ' +
      'third-party boot storage filter is present when WriteFile is denied.', llError);
    HandleLog('RESOLUTION: add ImageWriter.exe (and ImageWriterPro.exe/' +
      'ImageWriterSvc.exe when used) to the Acronis Active Protection process ' +
      'whitelist or protection-plan exclusions, then apply the policy/restart.', llWarning);
    HandleLog('DIAGNOSTIC TEST ONLY: temporarily stop AcronisActiveProtectionService, ' +
      'retry one write, then start the service again. Do not leave ransomware ' +
      'protection disabled.', llWarning);
  end
  else if HasDwDevGuard then
  begin
    HandleLog('Detected registered Dr.Web device-control driver DwDevGuard. ' +
      'It can block low-level sector writes even for Administrator and SYSTEM.', llError);
    HandleLog('Ask the Dr.Web administrator to allow low-level disk access for ' +
      'ImageWriter.exe/ImageWriterPro.exe or for this USB device.', llWarning);
  end
  else if HasDwProt or HasSpiderG3 then
  begin
    HandleLog('Detected Dr.Web protection components. They may enforce the ' +
      'raw-disk write denial; check their central policy and event log.', llWarning);
    HandleLog('RESOLUTION: ask the Dr.Web administrator to add ImageWriter ' +
      'to trusted applications or allow raw removable-media writes.', llWarning);
  end
  else if (ThirdPartyStackFilters <> '') and (ErrorCode = ERROR_ACCESS_DENIED) then
  begin
    HandleLog('DIAGNOSIS: raw write was denied while third-party disk filters ' +
      'are attached: ' + ThirdPartyStackFilters, llWarning);
    HandleLog('RESOLUTION: use the security/backup product console to add ' +
      'ImageWriter to its application exclusions. If unavailable, ask its ' +
      'administrator or vendor support to allow raw removable-media writes.', llWarning);
  end
  else if ErrorCode = ERROR_ACCESS_DENIED then
  begin
    HandleLog('The storage stack denied a raw sector write. Check endpoint ' +
      'security/DLP filters, removable-media policy, and device firmware.', llWarning);
    HandleLog('RESOLUTION: add ImageWriter to the endpoint-security exclusion ' +
      'or allow list, then retry. Do not disable protection permanently.', llWarning);
  end;
end;

procedure TMainForm.HandleLog(S: string; Level: TLogLevel = llInfo);
var
  timestamp, levelStr, LogLine: string;
  color: TColor;
  lvlClass, lineClass, bodyHtml: string;
  QueuedLog: PQueuedLogMessage;
begin
  timestamp := FormatDateTime('yyyy-mm-dd hh:nn:ss', Now);
  GetLogLevelFormat(Level, levelStr, color);
  LogLine := '[' + timestamp + '] ' + levelStr + ' ' + S;

  // HtmlLog is not thread-safe. Post each worker message to the form instead
  // of using Synchronize: VCL dispatches this immediately while scanning,
  // whereas synchronized calls can remain queued until the scan finishes.
  if GetCurrentThreadId <> MainThreadID then
  begin
    New(QueuedLog);
    QueuedLog^.Text := S;
    QueuedLog^.Level := Level;
    if not PostMessage(Handle, WM_LOG_MESSAGE, WPARAM(QueuedLog), 0) then
    begin
      // The form may be closing. Preserve the diagnostic in the file even
      // when no UI message can be delivered.
      WriteLogToFile(LogLine);
      Dispose(QueuedLog);
    end;
    Exit;
  end;

  WriteLogToFile(LogLine);

  if not Assigned(FLogHTML) then Exit;

  // CSS class for the level badge
  case Level of
    llDebug:   lvlClass := 'dbg';
    llWarning: lvlClass := 'wrn';
    llError:   lvlClass := 'err';
  else
    lvlClass := 'inf';
  end;

  // Row background class
  if Level = llWarning then
    lineClass := ' class="ln-wrn"'
  else if Level = llError then
    lineClass := ' class="ln-err"'
  else if (Pos('successfully', LowerCase(S)) > 0) or
          (Pos('verification passed', LowerCase(S)) > 0) or
          (Pos('completed', LowerCase(S)) > 0) or
          (Trim(LowerCase(S)) = 'ready!') then
    lineClass := ' class="ln-ok"'
  else
    lineClass := '';

  bodyHtml := FormatLogMessageHtml(S);

  FLogHTML.Add(
    '<div' + lineClass + '>' +
    '<span class="ts">[' + timestamp + ']</span> ' +
    '<span class="' + lvlClass + '">' + HtmlEncode(levelStr) + '</span> ' +
    // HtmlViewer's SelectAll/CopyToClipboard path may omit the final text
    // character in a block. Keep a trailing collapsible space as a sentinel.
    bodyHtml + ' ' +
    '</div>'
  );

  while FLogHTML.Count > 1000 do
    FLogHTML.Delete(0);

  RebuildLogView;
end;


procedure TMainForm.HandleLogFromUtils(const S: string; Level: TLogLevel);
begin
  HandleLog(S, Level);
end;

procedure TMainForm.ButtonBrowseClick(Sender: TObject);
var
  ofd: TOpenDialog;
  sfd: TSaveDialog;
begin
  if RadioGroupMode.ItemIndex = 0 then
  begin
    // Write mode - select file to write to disk
    HandleLog('Opening file selection dialog (Write mode)...', llDebug);
    ofd := TOpenDialog.Create(nil);
    try
      ofd.Filter := 'All Images|*.img;*.iso;*.zip;*.gz;*.xz;*.img.gz;*.img.xz;*.iso.gz;*.iso.xz;*.tar.gz;*.tar.xz|' +
                    'Disk Images|*.img;*.iso|' +
                    'Archives|*.zip;*.gz;*.xz;*.img.gz;*.img.xz;*.iso.gz;*.iso.xz;*.tar.gz;*.tar.xz|' +
                    'All files|*.*';
      if ofd.Execute then
      begin
        EditIn.Text := ofd.FileName;
        // Trigger EditInChange manually to ensure partition analysis runs
        EditInChange(EditIn);
      end
      else
        HandleLog('File selection cancelled', llDebug);
    finally
      ofd.Free;
    end;
  end
  else
  begin
    // Read mode - select file to save disk image
    HandleLog('Opening file save dialog (Read mode)...', llDebug);
    sfd := TSaveDialog.Create(nil);
    try
      sfd.Filter := 'Disk Images|*.img;*.iso|' +
                    'Compressed Images|*.img.gz;*.img.xz;*.iso.gz;*.iso.xz;*.gz;*.xz;*.tar.gz;*.tar.xz|' +
                    'All files|*.*';
      sfd.DefaultExt := 'img';
      if sfd.Execute then
      begin
        EditIn.Text := sfd.FileName;
        // Trigger EditInChange manually
        EditInChange(EditIn);
      end
      else
        HandleLog('File save cancelled', llDebug);
    finally
      sfd.Free;
    end;
  end;
end;

procedure TMainForm.CheckVerifyHashClick(Sender: TObject);
begin
  // When verify hash is enabled, ensure SHA256 is selected (default)
  if CheckVerifyHash.Checked then
  begin
    if ComboHashAlgo.ItemIndex <> 0 then // 0 is SHA256 now
    begin
      ComboHashAlgo.ItemIndex := 0;
      HandleLog('Hash verification enabled, using SHA256', llDebug);
    end;
  end;
end;

procedure TMainForm.ComboDeviceChange(Sender: TObject);
var
  devPath, letters: string;
  idx, p1, p2: Integer;
begin
  if ComboDevice.ItemIndex < 0 then
    Exit;

  devPath := GetDevicePath(ComboDevice.ItemIndex);
  
  idx := ComboDevice.ItemIndex;
  
  // Extract letters from combo text like "#0 [E:2G]"
  if idx >= 0 then
  begin
    p1 := Pos('[', ComboDevice.Items[idx]);
    p2 := Pos(':', ComboDevice.Items[idx]);
    if (p1 > 0) and (p2 > p1) then
    begin
      letters := Copy(ComboDevice.Items[idx], p1 + 1, p2 - p1 - 1);
      HandleLog('Selected device: ' + letters + ': -> ' + devPath, llInfo);

      // These queries used to run on every selection. On systems with storage
      // filters they take 20+ seconds each; GetVolumeInformation can wait
      // indefinitely. Device selection must be immediate, so diagnostics are
      // now explicitly initiated by the Health Report command.
      UpdateDeviceInfo;
      HandleLog('Automatic WMI, SMART, partition and mounted-filesystem ' +
        'probing skipped; click Health Report to run diagnostics.', llDebug);
    end;
  end;

  RecalculateBlockSizeAndCount;
end;

function TMainForm.ExtractDiskNumberFromCombo(ComboIndex: Integer): Integer;
var
  numStr: string;
  p1, p2: Integer;
begin
  Result := -1;
  
  if (ComboIndex < 0) or (ComboIndex >= ComboDevice.Items.Count) then
    Exit;
    
  p1 := Pos('#', ComboDevice.Items[ComboIndex]);
  p2 := Pos('[', ComboDevice.Items[ComboIndex]);
  if (p1 > 0) and (p2 > p1) then
  begin
    numStr := Trim(Copy(ComboDevice.Items[ComboIndex], p1 + 1, p2 - p1 - 1));
    Result := StrToIntDef(numStr, -1);
  end;
end;

function TMainForm.ExtractDiskNumberFromPath(const DevicePath: string): Integer;
var
  i, j: Integer;
  numStr: string;
begin
  Result := -1;
  if DevicePath = '' then Exit;
  // Scan backwards to find the last digit
  j := 0;
  for i := Length(DevicePath) downto 1 do
  begin
    if CharInSet(DevicePath[i], ['0'..'9']) then
    begin
      j := i;
      Break;
    end;
  end;
  if j = 0 then Exit;
  // Walk backwards from j to find the start of the numeric run
  i := j;
  while (i > 1) and CharInSet(DevicePath[i - 1], ['0'..'9']) do
    Dec(i);
  // i..j is the numeric substring
  numStr := Copy(DevicePath, i, j - i + 1);
  try
    Result := StrToInt(numStr);
  except
    Result := -1;
  end;
end;

function TMainForm.GetDevicePath(ComboIndex: Integer): string;
var
  diskNum: Integer;
begin
  Result := '';
  
  diskNum := ExtractDiskNumberFromCombo(ComboIndex);
  if diskNum >= 0 then
    Result := '\\?\PhysicalDrive' + IntToStr(diskNum);
end;

function TMainForm.ExtractVolumeLetters(diskNum: Integer): string;
var
  i: Integer;
  volumePath: string;
begin
  Result := '';
  
  for i := 0 to ComboDevice.Items.Count - 1 do
  begin
    if Pos('#' + IntToStr(diskNum) + ' ', ComboDevice.Items[i]) = 1 then
    begin
      if Pos('[', ComboDevice.Items[i]) > 0 then
      begin
        volumePath := Copy(ComboDevice.Items[i], Pos('[', ComboDevice.Items[i]) + 1, 100);
        Result := Copy(volumePath, 1, Pos(':', volumePath) - 1);
      end;
      Break;
    end;
  end;
end;

procedure TMainForm.LockAndDismountVolume(const volDevice: string; volLetter: Char; UseWorker: Boolean);
var
  volumeHandle: THandle;
{$IFDEF IMAGEWRITER_PRO}
  Response: string;
{$ENDIF}
begin
  if UseWorker then
  begin
    {$IFDEF IMAGEWRITER_PRO}
    HandleLog('Locking volume via service: ' + volDevice, llDebug);
    Response := SendWorkerCommand('LOCKVOLUME|' + volDevice);
    if Pos('OK', Response) > 0 then
    begin
      HandleLog('Volume locked successfully via service', llDebug);
      Response := SendWorkerCommand('DISMOUNTVOLUME|' + volDevice);
      if Pos('OK', Response) > 0 then
        HandleLog('Volume dismounted successfully via service', llDebug)
      else
        HandleLog('Dismount failed via service: ' + Response, llWarning);
      
      SetLength(FVolumeHandles, Length(FVolumeHandles) + 1);
      FVolumeHandles[High(FVolumeHandles)] := THandle(Ord(volLetter) or HANDLE_MARKER_WORKER_LOCKED);
    end
    else
      HandleLog('Lock failed via service: ' + Response, llWarning);
    {$ELSE}
    volumeHandle := LockVolume(volDevice);
    if volumeHandle <> INVALID_HANDLE_VALUE then
    begin
      DismountVolume(volumeHandle);
      SetLength(FVolumeHandles, Length(FVolumeHandles) + 1);
      FVolumeHandles[High(FVolumeHandles)] := volumeHandle;
    end;
    {$ENDIF}
  end
  else
  begin
    volumeHandle := LockVolume(volDevice);
    if volumeHandle <> INVALID_HANDLE_VALUE then
    begin
      DismountVolume(volumeHandle);
      SetLength(FVolumeHandles, Length(FVolumeHandles) + 1);
      FVolumeHandles[High(FVolumeHandles)] := volumeHandle;
    end;
  end;
end;

procedure TMainForm.UnlockVolumeHandle(VolumeHandle: THandle; UseWorker: Boolean);
var
  volLetter: Char;
  volDevice: string;
{$IFDEF IMAGEWRITER_PRO}
  Response: string;
{$ENDIF}
begin
  if VolumeHandle = INVALID_HANDLE_VALUE then
    Exit;
    
  if UseWorker and ((VolumeHandle and HANDLE_MARKER_WORKER_LOCKED) <> 0) then
  begin
    volLetter := Chr(VolumeHandle and $FF);
    if not CharInSet(volLetter, ['A'..'Z']) then
    begin
      HandleLog('Invalid volume letter in handle: ' + IntToStr(Ord(volLetter)), llError);
      Exit;
    end;
    
    volDevice := '\\.\'  + volLetter + ':';
    
    {$IFDEF IMAGEWRITER_PRO}
    HandleLog('Unlocking volume via service: ' + volDevice, llDebug);
    Response := SendWorkerCommand('UNLOCKVOLUME|' + volDevice);
    if Pos('OK', Response) > 0 then
      HandleLog('Volume unlocked successfully via service', llDebug)
    else
      HandleLog('Unlock failed via service: ' + Response, llWarning);
    {$ELSE}
      HandleLog('Worker not available for volume unlock', llWarning);
    {$ENDIF}
  end
  else
    UnlockVolume(VolumeHandle);
end;

function TMainForm.GetPhysicalDiskSize(const DevicePath: string): Int64;
var
  h: THandle;
  Response: string;
begin
  Result := 0;
  
  {$IFDEF IMAGEWRITER_PRO}
  // Only a non-elevated Pro process needs the service for this query.
  if not IsProcessElevated then
  begin
    try
      Response := SendWorkerCommand('GETDISKSIZE|' + DevicePath);
      Result := StrToInt64Def(Response, 0);
      if Result > 0 then
      begin
        HandleLog('Disk size from service: ' + TFileOperations.BytesToHuman(Result) + ' (' + IntToStr(Result) + ' bytes)', llDebug);
        Exit;
      end;
      HandleLog('Service could not determine the size of ' + DevicePath +
        '; response: ' + Response, llWarning);
    except
      on E: Exception do
        HandleLog('Error getting disk size from service: ' + E.Message, llError);
    end;
  end;
  {$ENDIF}
  
  // Skip trying to open physical drives without admin rights
  if (Pos('PHYSICALDRIVE', UpperCase(DevicePath)) > 0) and not IsProcessElevated then
  begin
    // Will show size as "Admin rights required" in UI
    Exit;
  end;

  h := CreateFile(PChar(DevicePath), GENERIC_READ, FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);
  if h <> INVALID_HANDLE_VALUE then
  begin
    try
      Result := GetDiskSize(h);
      // Log moved to callers to avoid duplicate logs
    finally
      CloseHandle(h);
    end;
  end
  else
    HandleLog('Cannot open device ' + DevicePath + ' to get size (Error: ' + IntToStr(GetLastError) + ')', llError);
end;

function TMainForm.GetFileSize64(const FileName: string): Int64;
begin
  Result := TFileOperations.GetFileSize64(FileName);
end;

function TMainForm.LockVolume(const VolumePath: string): THandle;
var
  bytesReturned: DWORD;
  retries: Integer;
  VolumeHandle: THandle;
begin
  Result := INVALID_HANDLE_VALUE;
  HandleLog('Locking volume: ' + VolumePath, llDebug);

  VolumeHandle := CreateFile(PChar(VolumePath), GENERIC_READ or GENERIC_WRITE, FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0);

  if VolumeHandle = INVALID_HANDLE_VALUE then
  begin
    HandleLog('Cannot open volume ' + VolumePath + ' (Error: ' + IntToStr(GetLastError) + ')', llError);
    Exit;
  end;
  
  // Try to lock volume (retry up to 10 times)
  retries := 0;
  while retries < 10 do
  begin
    if DeviceIoControl(VolumeHandle, FSCTL_LOCK_VOLUME, nil, 0, nil, 0, bytesReturned, nil) then
    begin
      HandleLog('Volume locked successfully', llDebug);
      Result := VolumeHandle;
      Exit;
    end;
    Inc(retries);
    Sleep(500);
  end;

  HandleLog('Cannot lock volume (Error: ' + IntToStr(GetLastError) + ')', llError);
  CloseHandle(VolumeHandle);
  Result := INVALID_HANDLE_VALUE;
end;

function TMainForm.UnlockVolume(VolumeHandle: THandle): Boolean;
var
  bytesReturned: DWORD;
begin
  Result := False;
  if VolumeHandle = INVALID_HANDLE_VALUE then
    Exit;

  HandleLog('Unlocking volume...', llDebug);
  Result := DeviceIoControl(VolumeHandle, FSCTL_UNLOCK_VOLUME, nil, 0, nil, 0, bytesReturned, nil);

  if Result then
    HandleLog('Volume unlocked successfully', llDebug)
  else
    HandleLog('Cannot unlock volume (Error: ' + IntToStr(GetLastError) + ')', llError);

  CloseHandle(VolumeHandle);
end;

function TMainForm.DismountVolume(VolumeHandle: THandle): Boolean;
var
  bytesReturned: DWORD;
begin
  Result := False;
  if VolumeHandle = INVALID_HANDLE_VALUE then
    Exit;

  HandleLog('Dismounting volume...', llDebug);
  Result := DeviceIoControl(VolumeHandle, FSCTL_DISMOUNT_VOLUME, nil, 0, nil, 0, bytesReturned, nil);

  if Result then
    HandleLog('Volume dismounted successfully', llDebug)
  else
    HandleLog('Cannot dismount volume (Error: ' + IntToStr(GetLastError) + ')', llError);
end;

procedure TMainForm.PrepareVolumeForWrite(const DevicePath: string);
var
  diskNum, volIdx: Integer;
  volumeLetters: string;
  volLetter: Char;
  volDevice: string;
  UseWorkerForLock: Boolean;
begin
  HandleLog('=== Preparing volume for write ===', llInfo);
  
  // Always clean up previous volume handles first
  if Length(FVolumeHandles) > 0 then
  begin
    HandleLog('Cleaning up previous volume handles', llWarning);
    RestoreVolume(DevicePath);
  end;
  SetLength(FVolumeHandles, 0);
  
  // Check if we should use worker for volume operations
  UseWorkerForLock := FUseElevation and not IsProcessElevated;
  
  // Extract disk number from DevicePath
  diskNum := ExtractDiskNumberFromPath(DevicePath);
  if diskNum < 0 then
  begin
    HandleLog('Cannot extract disk number from path: ' + DevicePath, llWarning);
    Exit;
  end;

  HandleLog('Disk number: ' + IntToStr(diskNum), llDebug);
  
  // Extract volume letters for this disk
  volumeLetters := ExtractVolumeLetters(diskNum);
  if volumeLetters <> '' then
  begin
    HandleLog('Volume letters found: ' + volumeLetters, llDebug);
    
    // Lock and dismount each volume
    for volIdx := 1 to Length(volumeLetters) do
    begin
      if CharInSet(volumeLetters[volIdx], ['A'..'Z']) then
      begin
        volLetter := volumeLetters[volIdx];
        volDevice := '\\.\' + volLetter + ':';
        LockAndDismountVolume(volDevice, volLetter, UseWorkerForLock);
      end;
    end;
  end;

  HandleLog('=== Volume prepared ===', llInfo);
end;

procedure TMainForm.RestoreVolume(const DevicePath: string);
var
  i: Integer;
  UseWorkerForUnlock: Boolean;
begin
  UseWorkerForUnlock := FUseElevation and not IsProcessElevated;

  if Length(FVolumeHandles) > 0 then
  begin
    HandleLog('Unlocking ' + IntToStr(Length(FVolumeHandles)) + ' volume(s)...', llDebug);
    for i := 0 to High(FVolumeHandles) do
      UnlockVolumeHandle(FVolumeHandles[i], UseWorkerForUnlock);
    
    SetLength(FVolumeHandles, 0);
    HandleLog('All volumes unlocked', llDebug);
  end
  else
    HandleLog('No volume handles to unlock', llDebug);

  HandleLog('=== Volume restored ===', llInfo);
end;

procedure TMainForm.ShowOperationResult;
begin
  // Operation completion reset progress and show result
  if Assigned(FTaskbarList) then
  begin
    FTaskbarList.SetProgressState(Application.Handle, TBPF_NOPROGRESS);
    FlashWindow(Application.Handle, True);
  end;

  if FOperationSuccess then
    AddFormattedLogMessage('=== Operation completed successfully ===', clGreen)
  else
    HandleLog('=== Operation failed ===', llError);

  StatusBar.Panels[0].Text := '';
  StatusBar.Panels[1].Text := '';
  StatusBar.Panels[2].Text := '';
  StatusBar.Panels[3].Text := 'Idle';
  UpdateButtonCaption;
end;

procedure TMainForm.RecalculateBlockSizeAndCount;
var
  devicePath, inFile: string;
  diskSize: Int64;
  isWriteMode: Boolean;
  OldBlockSize, TotalBytes, NewCount: Int64;
  uiHelper: TUIHelper;
begin
  // Safety check for UI components
  if not Assigned(RadioGroupMode) or not Assigned(ComboDevice) or not Assigned(EditIn) or not Assigned(EditBS) or not Assigned(EditCount) then
    Exit;
    
  isWriteMode := (RadioGroupMode.ItemIndex = 0);
  
  // Get device path
  if ComboDevice.ItemIndex >= 0 then
    devicePath := GetDevicePath(ComboDevice.ItemIndex)
  else
    devicePath := '';
    
  // Get input file
  inFile := Trim(EditIn.Text);
  
  // Get disk size
  if (devicePath <> '') and not FScanning then
    diskSize := GetPhysicalDiskSize(devicePath)
  else
    diskSize := 0;

  // Use UIHelper to calculate
  uiHelper := TUIHelper.Create;
  try
    if isWriteMode then
      uiHelper.RecalculateBlockSizeAndCount(omWrite, EditBS, EditCount, inFile, diskSize, LogForUIHelper)
    else
      uiHelper.RecalculateBlockSizeAndCount(omRead, EditBS, EditCount, inFile, diskSize, LogForUIHelper);
  finally
    uiHelper.Free;
  end;

  {$IFDEF IMAGEWRITER_PRO}
  // The named-pipe protocol carries one complete Unicode string per block and
  // is deliberately capped at 4 MiB. Do not lower the direct elevated writer's
  // proven 8 MiB block size merely because a service happens to be available.
  if isWriteMode and Assigned(GServiceWriteClient) and
     GServiceWriteClient.Connected then
  begin
    OldBlockSize := TFileOperations.ParseSize(EditBS.Text, 512);
    if OldBlockSize > IPC_MAX_IO_BLOCK_SIZE then
    begin
      TotalBytes := OldBlockSize * StrToInt64Def(Trim(EditCount.Text), 0);
      EditBS.Text := IntToStr(IPC_MAX_IO_BLOCK_SIZE);
      if TotalBytes > 0 then
      begin
        NewCount := TotalBytes div IPC_MAX_IO_BLOCK_SIZE;
        if (TotalBytes mod IPC_MAX_IO_BLOCK_SIZE) <> 0 then
          Inc(NewCount);
        EditCount.Text := IntToStr(NewCount);
      end;
      HandleLog('Service IPC block size limited to ' +
        IntToStr(IPC_MAX_IO_BLOCK_SIZE) + ' bytes', llDebug);
    end;
  end;
  {$ENDIF}
end;

procedure TMainForm.LogForUIHelper(const Msg: string; Level: Integer);
begin
  HandleLog(Msg, TLogLevel(Level));
end;

procedure TMainForm.AddFormattedLogMessage(const Msg: string; TextColor: TColor; IsBold: Boolean = True);
begin
  // Colors and bold style are now expressed through HTML; delegate to HandleLog
  HandleLog(Msg, llInfo);
end;

// Helper: Scan drive letters A-Z and build list of drive|volLink|size
procedure TMainForm.ScanDriveLetters(List: TStringList);
var
  drive: Char;
  driveType: UINT;
  volLink, entry, devPath: string;
  sizeInt: Int64;
  foundCount: Integer;
  LogicalDrives, DriveBit, StartTick, Elapsed: DWORD;
  SystemDrive: string;
begin
  foundCount := 0;
  sizeInt := 0; // Initialize to avoid potential use of uninitialized variable
  LogicalDrives := GetLogicalDrives;
  SystemDrive := UpperCase(GetEnvironmentVariable('SystemDrive'));
  HandleLog('Enumerating drive letters A-Z...', llDebug);
  
  for drive := 'A' to 'Z' do
  begin
    DriveBit := DWORD(1) shl (Ord(drive) - Ord('A'));
    // Do not probe DOS letters that do not exist.
    if (LogicalDrives and DriveBit) = 0 then
      Continue;
    // The system volume is never a target while fixed disks are hidden. Do not
    // probe it at all; endpoint filters can make even GetDriveType expensive.
    if (not FShowFixed) and (Length(SystemDrive) >= 1) and
       (drive = SystemDrive[1]) then
      Continue;
    // QueryDosDevice only reads the object namespace. It is safe for mapped
    // network letters, whereas GetDriveType may wait for their reconnect.
    SetLength(devPath, 1024);
    volLink := drive + ':';
    if Windows.QueryDosDevice(PChar(volLink), PChar(devPath), 1024) <> 0 then
      volLink := StrPas(PChar(devPath))
    else
      volLink := '';

    // Network shares, CD-ROMs and other non-disk objects cannot be image
    // targets. Skip them before GetDriveType, eliminating their timeout.
    if Pos('\Device\Harddisk', volLink) <> 1 then
      Continue;

    StartTick := GetTickCount;
    driveType := GetDriveType(PChar(drive + ':\\'));
    Elapsed := GetTickCount - StartTick;
    if Elapsed >= 500 then
      HandleLog('GetDriveType(' + drive + ':) took ' +
        IntToStr(Elapsed) + ' ms', llWarning);
    if driveType in [DRIVE_FIXED, DRIVE_REMOVABLE] then
    begin
      // Skip FIXED drives if checkbox not checked (use captured FShowFixed, thread-safe)
      if (driveType = DRIVE_FIXED) and (not FShowFixed) then
        Continue;
        
      // Do not call GetDiskFreeSpace here. USB media can report DRIVE_FIXED,
      // and the call blocked this scan for 17 seconds on the Kingston drive.
      // Exact physical capacity is checked immediately before an operation.
      sizeInt := 0;

      entry := drive + '|' + volLink + '|' + IntToStr(sizeInt);
      List.Add(entry);
      // The drive letter has no trustworthy capacity by itself. The actual
      // mapped extent is logged after it is associated with PhysicalDriveN.
      HandleLog('Found mounted drive ' + drive + ': -> ' + volLink +
        '; capacity pending disk mapping', llDebug);
      Inc(foundCount);
    end;
  end;
  
  HandleLog('Total drives found: ' + IntToStr(foundCount), llDebug);
end;

// Helper: Map drive letters to physical disk numbers
procedure TMainForm.MapDrivesToPhysicalDisks(List, mapLetters, mapSize: TStringList);
var
  i, j, p1, p2, idx: Integer;
  entry, part2, driveStr, volLink, sizeStr, numStr, devPath: string;
  drive: Char;
  sizeInt, existingSize, off, ln: Int64;
  h: THandle;
begin
  HandleLog('Mapping drives to physical disks...', llDebug);
  
  for j := 0 to List.Count - 1 do
  begin
    entry := List[j];
    p1 := Pos('|', entry);
    if p1 = 0 then
      Continue;
      
    drive := entry[1];
    driveStr := drive;
    part2 := Copy(entry, p1 + 1, Length(entry));
    p2 := Pos('|', part2);
    
    if p2 > 0 then
    begin
      volLink := Copy(part2, 1, p2 - 1);
      sizeStr := Copy(part2, p2 + 1, Length(part2));
      sizeInt := StrToInt64Def(sizeStr, 0);
    end
    else
    begin
      volLink := part2;
      sizeInt := 0;
    end;

    // Fast path: extract disk# from QueryDosDevice path without opening a handle.
    // QueryDosDevice returns \Device\HarddiskX\PartitionY or \Device\HarddiskX\DRY.
    // CreateFile on empty removable drives (card readers) blocks for 7-15 seconds.
    numStr := '';
    p1 := Pos('Harddisk', volLink);
    if p1 > 0 then
    begin
      for i := p1 + 8 to Length(volLink) do
      begin
        if CharInSet(volLink[i], ['0'..'9']) then
          numStr := numStr + volLink[i]
        else
          Break;
      end;
    end;

    if numStr <> '' then
      HandleLog('Drive ' + drive + ': disk# from device path -> disk' + numStr, llDebug)
    else
    begin
      // REMOVABLE drives whose device path is HarddiskVolumeX (e.g. empty card reader)
      // do NOT expose a disk# in the path.  Opening \\.\E: with GENERIC_READ to call
      // IOCTL_VOLUME_GET_VOLUME_DISK_EXTENTS blocks 6-15 s when no media is present.
      // Fix: open REMOVABLE volumes with 0 access (no read rights needed).
      // 0-access CreateFile on an empty card reader returns INVALID_HANDLE_VALUE instantly.
      // 0-access CreateFile on a flash drive WITH media succeeds; GetDiskExtents works
      // because IOCTL_VOLUME_GET_VOLUME_DISK_EXTENTS is declared FILE_ANY_ACCESS.
      // FIXED drives with dynamic/RAID volumes still use GENERIC_READ (existing path).
      if GetDriveType(PChar(string(drive) + ':\\')) = DRIVE_REMOVABLE then
        h := CreateFile(PChar('\\.\' + drive + ':'), 0,
                        FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, 0, 0)
      else
        h := CreateFile(PChar('\\.\' + drive + ':'), GENERIC_READ,
                        FILE_SHARE_READ or FILE_SHARE_WRITE, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
      try
        devPath := '';
        off := 0;
        ln := 0;
        if (h <> INVALID_HANDLE_VALUE) and GetDiskExtents(h, devPath, off, ln) then
        begin
          if ln > 0 then
            // This is the end of the mapped range, not the physical-disk
            // capacity. It avoids presenting the largest single partition as
            // the size of a multi-partition device.
            sizeInt := off + ln;
          HandleLog('Drive ' + drive + ': GetDiskExtents -> ' + devPath + ' (offset: ' + IntToStr(off) + ', length: ' + IntToStr(ln) + ')', llDebug);
          p1 := Pos('Harddisk', devPath);
          if p1 > 0 then
            for i := p1 + 8 to Length(devPath) do
            begin
              if CharInSet(devPath[i], ['0'..'9']) then
                numStr := numStr + devPath[i]
              else
                Break;
            end;
        end
        else
          HandleLog('Drive ' + drive + ': GetDiskExtents failed, volume type unsupported', llDebug);
      finally
        if h <> INVALID_HANDLE_VALUE then
          CloseHandle(h);
      end;
    end;

    if numStr <> '' then
    begin
      idx := mapLetters.IndexOfName(numStr);
      if idx = -1 then
      begin
        mapLetters.Values[numStr] := driveStr;
        mapSize.Values[numStr] := IntToStr(sizeInt);
        HandleLog('Mapped drive ' + driveStr + ': to PhysicalDrive' + numStr +
          '; mapped range reaches: ' + TFileOperations.BytesToHuman(sizeInt), llDebug);
      end
      else
      begin
        if Pos(driveStr, mapLetters.Values[numStr]) = 0 then
          mapLetters.Values[numStr] := mapLetters.Values[numStr] + ',' + driveStr;
        existingSize := StrToInt64Def(mapSize.Values[numStr], 0);
        if sizeInt > existingSize then
          mapSize.Values[numStr] := IntToStr(sizeInt);
        HandleLog('Mapped additional drive ' + driveStr + ': to PhysicalDrive' +
          numStr + '; letters: ' + mapLetters.Values[numStr], llDebug);
      end;
    end;
  end;
end;

// Helper: Build ComboDevice items from physical disk mapping
procedure TMainForm.BuildDeviceComboItems(mapLetters, mapSize: TStringList);
var
  num, idx: Integer;
  numStr, letters: string;
  diskSize, mappedRange: Int64;
  StartTick, Elapsed: DWORD;
begin
  HandleLog('Building device list...', llDebug);

  for num := 0 to 64 do
  begin
    numStr := IntToStr(num);
    idx := mapLetters.IndexOfName(numStr);

    if idx >= 0 then
    begin
      letters := mapLetters.Values[numStr];

      // A mapped partition range is not the device capacity: unallocated
      // space and partitions without drive letters would be omitted. Query
      // the physical drive once so the selector always shows its true size.
      mappedRange := StrToInt64Def(mapSize.Values[numStr], 0);
      StartTick := GetTickCount;
      diskSize := GetPhysicalDiskSize('\\?\PhysicalDrive' + numStr);
      Elapsed := GetTickCount - StartTick;
      if Elapsed >= 500 then
        HandleLog('PhysicalDrive' + numStr + ' capacity query took ' +
          IntToStr(Elapsed) + ' ms', llWarning);

      if diskSize > 0 then
      begin
        ComboDevice.Items.Add('#' + numStr + ' [' + letters + ':' +
          BytesShort(diskSize) + ']');
        HandleLog('Device available: PhysicalDrive' + numStr + ' [' + letters +
          ':] — physical capacity ' + TFileOperations.BytesToHuman(diskSize), llDebug);
      end
      else
      begin
        ComboDevice.Items.Add('#' + numStr + ' [' + letters + ':>=' +
          BytesShort(mappedRange) + ']');
        HandleLog('PhysicalDrive' + numStr + ' capacity query failed; showing ' +
          'mapped range at least ' + TFileOperations.BytesToHuman(mappedRange), llWarning);
      end;
      // Health analysis deferred to ComboDeviceChange (lazy, per-selection)
    end;
  end;
end;

procedure TMainForm.PopulateDevices;
begin
  // Re-entry guard: only one scan at a time.
  if FScanning then Exit;
  FScanning := True;

  // Pre-load the volume API on the main thread; result is read-only in the thread.
  LoadVolume;

  // Capture UI state before handing off to the background thread.
  FShowFixed := CheckShowFixed.Checked;

  // Allocate data buckets for the scan thread.
  FreeAndNil(FScanList);
  FreeAndNil(FScanMapLetters);
  FreeAndNil(FScanMapSize);
  FScanList       := TStringList.Create;
  FScanMapLetters := TStringList.Create;
  FScanMapSize    := TStringList.Create;

  // Clear combo on the main thread while we are still here.
  ComboDevice.Items.Clear;

  // Show the loader overlay.
  if not Assigned(FLoaderForm) then
    FLoaderForm := TLoaderForm.Create(nil);
  FLoaderForm.ShowOver(Self);

  // Terminate any previous scan that is still somehow running.
  if Assigned(FScanThread) then
    FScanThread.Terminate;

  // Start the background scan thread.
  FScanThread := TDeviceScanThread.Create(Self);
  TDeviceScanThread(FScanThread).Start;
end;

{ Called from TDeviceScanThread.DoUIComplete via Synchronize – runs on main thread. }
procedure TMainForm.FinishDeviceScan;
begin
  ComboDevice.Items.BeginUpdate;
  try
    BuildDeviceComboItems(FScanMapLetters, FScanMapSize);
  finally
    ComboDevice.Items.EndUpdate;
  end;

  if ComboDevice.Items.Count > 0 then
  begin
    ComboDevice.ItemIndex := 0;
    HandleLog('Total physical disks available: ' + IntToStr(ComboDevice.Items.Count), llInfo);
    ComboDeviceChange(nil);
  end
  else
    HandleLog('No removable physical disks are currently available.', llInfo);

  // Hide and destroy the loader overlay.
  if Assigned(FLoaderForm) then
  begin
    FLoaderForm.HideLoader;
    FreeAndNil(FLoaderForm);
  end;

  FScanning := False;
end;

{ Posted by TDeviceScanThread.Execute after it returns – safe to free the thread object. }
procedure TMainForm.WMScanDone(var Msg: TMessage);
begin
  if Assigned(FScanThread) then
    FreeAndNil(FScanThread);
  // Free shared scan lists – no longer needed after FinishDeviceScan ran.
  FreeAndNil(FScanList);
  FreeAndNil(FScanMapLetters);
  FreeAndNil(FScanMapSize);
end;

procedure TMainForm.WMLogMessage(var Msg: TMessage);
var
  QueuedLog: PQueuedLogMessage;
begin
  QueuedLog := PQueuedLogMessage(Msg.WParam);
  if QueuedLog = nil then
    Exit;
  try
    HandleLog(QueuedLog^.Text, QueuedLog^.Level);
  finally
    Dispose(QueuedLog);
  end;
end;

function TMainForm.BuildWriteConfirmationMessage(const ImageFile, DeviceName: string): string;
begin
  Result := TValidationHelper.BuildWriteConfirmationMessage(
    ImageFile, DeviceName, FLastPartitionCount, FLastPartitionTableType, FLastPartitions);
end;

function TMainForm.BytesShort(Bytes: Int64): string;
begin
  Result := TFileOperations.BytesShort(Bytes);
end;

function TMainForm.DriveTotalBytes(DriveLetter: Char): Int64;
var
  SectorsPerCluster, BytesPerSector, NumberOfFreeClusters, TotalNumberOfClusters: DWORD;
  dir: string;
begin
  Result := 0;
  dir := DriveLetter + ':\';
  if GetDiskFreeSpace(PChar(dir), SectorsPerCluster, BytesPerSector, NumberOfFreeClusters, TotalNumberOfClusters) then
    Result := Int64(TotalNumberOfClusters) * Int64(SectorsPerCluster) * Int64(BytesPerSector);
end;

procedure TMainForm.UpdateProgress(Progress: Int64);
var
  cnt64, taskbarProgress, totalBytes: Int64;
  percent: Integer;
  blocks: Int64;
  blockSize: Int64;
  speed, speedMB: Double;
  eta: Double;
  percentStr, etaStr, statusStr: string;
  ProgMgr: TProgressManager;
  shouldLog: Boolean;
begin
  blockSize := TFileOperations.ParseSize(EditBS.Text, 512);
  if blockSize > 0 then
    blocks := Progress div blockSize
  else
    blocks := 0;
  
  // Create progress manager for calculations
  ProgMgr := TProgressManager.Create;
  try
    ProgMgr.Start(FTotalBytes);
    ProgMgr.StartTime := FStartTime; // Use existing start time
    
    // Throttle UI updates to once per 0.5 seconds
    if not ProgMgr.ShouldUpdate and (FLastProgress > 0) then
      Exit;
    
    // Log every 5 seconds for debugging
    shouldLog := FDebugMode and (ProgMgr.ShouldUpdate or (FLastProgress = 0));
    
    if shouldLog then
      HandleLog('UpdateProgress: Progress=' + TFileOperations.BytesToHuman(Progress) + ', FTotalBytes=' + TFileOperations.BytesToHuman(FTotalBytes) + ', blocks=' + IntToStr(blocks), llDebug);
      
    // Log progress every 10000 blocks
    if (blocks > 0) and ((blocks - FLastLogProgress) >= 10000) then
    begin
      FLastLogProgress := blocks;
      HandleLog('Progress: ' + IntToStr(blocks) + ' blocks (' + TFileOperations.BytesToHuman(Progress) + ')', llDebug);
    end;
    
    // Update progress bar
    if EditCount.Text <> '' then
    begin
      try
        cnt64 := StrToInt64(EditCount.Text);
        if cnt64 > 0 then
        begin
          totalBytes := cnt64 * blockSize;
          if shouldLog then
            HandleLog('Progress calculation: cnt64=' + IntToStr(cnt64) + ' blocks, totalBytes=' + TFileOperations.BytesToHuman(totalBytes) + ', Progress=' + TFileOperations.BytesToHuman(Progress), llDebug);
          
          ProgressBar.MaxValue := 1000;
          percent := ProgMgr.CalculatePercent(blocks, cnt64, ProgressBar.MaxValue);
          if FProgressTotalIsEstimate and (Progress >= totalBytes) then
            percent := 990;
          ProgressBar.Progress := percent;
          
          // Update Windows 7+ taskbar
          if Assigned(FTaskbarList) and (totalBytes > 0) then
          begin
            taskbarProgress := Progress;
            if FProgressTotalIsEstimate and (taskbarProgress >= totalBytes) then
              taskbarProgress := (totalBytes * 99) div 100;
            FTaskbarList.SetProgressValue(Application.Handle, taskbarProgress, totalBytes);
          end;
          
          // Calculate speed and ETA
          if FProgressTotalIsEstimate and (Progress >= totalBytes) then
          begin
            percentStr := '99%+';
            StatusBar.Panels[3].Text := 'Writing... (estimated size exceeded)';
          end
          else
            percentStr := IntToStr((percent * 100) div 1000) + '%';
          if ProgMgr.CalculateSpeed(Progress, speed) and (speed > 0) and (Progress < totalBytes) then
          begin
            eta := ProgMgr.CalculateETA(Progress, speed);
            etaStr := ProgMgr.FormatETA(eta);
            statusStr := ProgMgr.FormatSpeed(speed);
            
            // Проверка скорости - предупреждение при низкой скорости
            speedMB := speed / (1024 * 1024);
            if (speedMB > 0) and (speedMB < FSpeedWarningThreshold) and
               (Progress > 1048576) then // После 1 МБ
            begin
              if (blocks mod 10000) = 0 then // Каждые 10000 блоков
                HandleLog(Format('WARNING: Low write speed detected: %.2f MB/s (expected > %.1f MB/s)',
                  [speedMB, FSpeedWarningThreshold]), llWarning);
            end;
          end
          else
          begin
            etaStr := '';
            statusStr := '';
          end;

          StatusBar.Panels[0].Text := percentStr;
          StatusBar.Panels[1].Text := etaStr;
          StatusBar.Panels[2].Text := statusStr;
        end
        else
          ProgressBar.Progress := Integer(blocks mod 1000);
      except
        ProgressBar.Progress := Integer(blocks mod 1000);
      end;
    end
    else
      ProgressBar.Progress := Integer(blocks mod 1000);
  finally
    ProgMgr.Free;
  end;
end;

// Helper: Verify hash after write operation
procedure TMainForm.VerifyHashAfterWrite;
var
  Hash, DeviceHash: string;
  ImageSize: Int64;
begin
  HandleLog('Calculating hash of source file...', llInfo);
  Hash := CalculateFileMD5(EditIn.Text);

  if Hash <> '' then
  begin
    HandleLog('Source file MD5: ' + Hash, llInfo);
    
    // Calculate hash of written device data
    ImageSize := GetFileSize64(EditIn.Text);
    HandleLog('Calculating hash of written device data...', llInfo);
    DeviceHash := CalculateDeviceMD5(FDevicePath, ImageSize);

    if DeviceHash <> '' then
    begin
      HandleLog('Device data MD5: ' + DeviceHash, llInfo);

      if Hash = DeviceHash then
        HandleLog('Hash verification PASSED - data written correctly', llInfo)
      else
      begin
        HandleLog('Hash verification FAILED - data mismatch!', llError);
        FOperationSuccess := False;
      end;
    end
    else
      HandleLog('Failed to calculate device hash', llWarning);
  end
  else
    HandleLog('Failed to calculate source file hash', llWarning);
end;

// Helper: Verify hash after read operation
procedure TMainForm.VerifyHashAfterRead;
var
  Hash: string;
begin
  HandleLog('Calculating hash of output file...', llInfo);
  Hash := CalculateFileMD5(EditIn.Text);

  if Hash <> '' then
  begin
    HandleLog('Output file MD5: ' + Hash, llInfo);
    SaveHashToFile(EditIn.Text, Hash);
  end
  else
    HandleLog('Failed to calculate output file hash', llWarning);
end;

// Helper: Finalize operation (UI updates)
procedure TMainForm.FinalizeOperation;
begin
  // Complete taskbar progress
  if Assigned(FTaskbarList) then
  begin
    if FOperationSuccess then
      FTaskbarList.SetProgressState(Application.Handle, TBPF_NOPROGRESS)
    else
      FTaskbarList.SetProgressState(Application.Handle, TBPF_ERROR);
    FlashWindow(Application.Handle, True);
  end;

  FTotalBytes := 0;
  FProgressTotalIsEstimate := False;
  ProgressBar.Progress := 0;
  if FOperationSuccess then
  begin
    AddFormattedLogMessage('=== Operation completed successfully ===', clGreen);
    // Play success sound
    MessageBeep(MB_OK);
    
    // Auto-eject if enabled and write mode
    if FIsWriteMode and CheckAutoEject.Checked and (FDevicePath <> '') then
    begin
      HandleLog('Auto-eject enabled, attempting to eject device...', llInfo);
      Sleep(500); // Small delay to ensure write completion
      EjectDevice(FDevicePath);
    end;
  end
  else
  begin
    HandleLog('=== Operation failed ===', llError);
    // Play error sound
    MessageBeep(MB_ICONERROR);
  end;

  StatusBar.Panels[0].Text := '';
  StatusBar.Panels[1].Text := '';
  StatusBar.Panels[2].Text := '';
  StatusBar.Panels[3].Text := 'Idle';
  
  // Restore normal priority if quiet mode was active
  if FQuietModeActive then
    SetQuietMode(False);
end;

procedure TMainForm.ThreadCompleted(Sender: TObject);
begin
  // TDDThread has finished (including an I/O error path). Clear this before
  // any UI finalization so the Start button is never left as Cancel/Stop.
  FOperationInProgress := False;

  // Restore volume after write
  if FIsWriteMode and (FDevicePath <> '') then
    RestoreVolume(FDevicePath);
  
  // Hash verification after operation
  if FOperationSuccess and CheckVerifyHash.Checked then
  begin
    if FIsWriteMode then
      VerifyHashAfterWrite
    else
      VerifyHashAfterRead;
  end;
  
  // Finalize operation (UI updates, taskbar, etc.)
  FinalizeOperation;
  
  // Reset thread pointer at the very end, before updating button
  FThread := nil;
  UpdateButtonCaption;
end;

procedure TMainForm.EjectDevice(const DevicePath: string);
var
  DiskNumber: Integer;
  DeviceHandle: THandle;
  BytesReturned: DWORD;
begin
  HandleLog('Attempting to eject device: ' + DevicePath, llInfo);
  
  try
    // Extract disk number from path
    DiskNumber := ExtractDiskNumberFromPath(DevicePath);
    if DiskNumber < 0 then
    begin
      HandleLog('Cannot extract disk number from path', llWarning);
      Exit;
    end;
    
    // Open device handle
    DeviceHandle := CreateFile(
      PChar(DevicePath),
      GENERIC_READ or GENERIC_WRITE,
      FILE_SHARE_READ or FILE_SHARE_WRITE,
      nil,
      OPEN_EXISTING,
      0,
      0);
    
    if DeviceHandle = INVALID_HANDLE_VALUE then
    begin
      HandleLog('Cannot open device for eject: ' + SysErrorMessage(GetLastError), llWarning);
      Exit;
    end;
    
    try
      // Try to eject media
      if not DeviceIoControl(
        DeviceHandle,
        IOCTL_STORAGE_EJECT_MEDIA,
        nil, 0,
        nil, 0,
        BytesReturned,
        nil) then
      begin
        HandleLog('Eject failed: ' + SysErrorMessage(GetLastError), llWarning);
      end
      else
      begin
        HandleLog('Device ejected successfully', llInfo);
        MessageBeep(MB_ICONINFORMATION);
      end;
    finally
      CloseHandle(DeviceHandle);
    end;
  except
    on E: Exception do
      HandleLog('Exception during eject: ' + E.Message, llError);
  end;
end;

procedure TMainForm.UpdateButtonCaption;
begin
  // Safety check for critical UI components
  if not Assigned(RadioGroupMode) or not Assigned(ButtonStart) then
    Exit;
    
  if Assigned(FThread) or FOperationInProgress then
  begin
    ButtonStart.Caption := 'Cancel';
    ButtonStart.Hint := 'Cancel current operation (will stop safely)';
    if Assigned(ButtonIcons) and (ButtonIcons.Count >= 2) then
    begin
      ButtonStart.Glyph := nil;
      ButtonIcons.GetBitmap(0, ButtonStart.Glyph);
    end;
    if Assigned(ButtonQuietMode) then
      ButtonQuietMode.Enabled := True; // Show Quiet Mode button during operation
  end
  else
  begin
    case RadioGroupMode.ItemIndex of
      0: begin  // Write
        ButtonStart.Caption := 'Write';
        ButtonStart.Hint := 'Write image file to selected device';
      end;
      1: begin  // Read
        ButtonStart.Caption := 'Read';
        ButtonStart.Hint := 'Read from selected device to image file';
      end;
      2: begin  // Verify
        ButtonStart.Caption := 'Verify';
        ButtonStart.Hint := 'Verify device contents match image file';
      end;
    end;
    if Assigned(ButtonIcons) and (ButtonIcons.Count >= 2) then
    begin
      ButtonStart.Glyph := nil;
      ButtonIcons.GetBitmap(1, ButtonStart.Glyph);
    end;
    if Assigned(ButtonQuietMode) then
      ButtonQuietMode.Enabled := False; // Hide Quiet Mode button when idle
  end;
end;

// Helper: Handle cancel request for ongoing operations
function TMainForm.HandleCancelRequest: Boolean;
begin
  Result := False;
  
  // If Cancel pressed stop thread or synchronous operation
  if Assigned(FThread) then
  begin
    HandleLog('Cancelling operation...', llWarning);

    {$IFDEF IMAGEWRITER_PRO}
    // Service write thread: terminate the thread AND signal the pipe so the
    // blocking ReceiveMessage in WriteToDevice returns immediately.
    if FThread is TServiceWriteThread then
    begin
      FThread.Terminate;
      if Assigned(GServiceWriteClient) then
        GServiceWriteClient.RequestCancel;
      Result := True;
      Exit;
    end;
    {$ENDIF}

    // If using worker IPC thread, send cancel message
    {$IFNDEF IMAGEWRITER_PRO}
    if FThread is TWorkerIPCThread then
      TWorkerIPCThread(FThread).SendCancel
    else
    {$ENDIF}
      FThread.Terminate;
    Result := True;
    Exit;
  end;
  
  // If synchronous operation (archive extraction) is in progress, set cancel flag
  if FOperationInProgress then
  begin
    HandleLog('Cancel requested for synchronous operation', llWarning);
    FCancelRequested := True;
    Result := True;
  end;
end;

// Helper: Initialize UI for operation start
{$IFNDEF IMAGEWRITER_PRO}
procedure TMainForm.InitializeOperationUI(isWriteMode: Boolean);
begin
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  StatusBar.Panels[0].Text := '0%';
  StatusBar.Panels[1].Text := '';
  StatusBar.Panels[2].Text := '';

  if Assigned(FTaskbarList) then
    FTaskbarList.SetProgressState(Application.Handle, TBPF_NORMAL);

  ProgressBar.Progress := 0;
  
  if isWriteMode then
  begin
    StatusBar.Panels[3].Text := 'Writing...';
    HandleLog('DEBUG: StatusBar.Panels[3] set to: Writing...', llDebug);
  end
  else
  begin
    StatusBar.Panels[3].Text := 'Reading...';
    HandleLog('DEBUG: StatusBar.Panels[3] set to: Reading...', llDebug);
  end;
  HandleLog('DEBUG: Current Panels[3].Text = ' + StatusBar.Panels[3].Text, llDebug);
end;
{$ENDIF}

{$IFNDEF IMAGEWRITER_PRO}
// Helper: Launch elevated worker process
function TMainForm.LaunchElevatedWorker(isWriteMode: Boolean; const devicePath: string): Boolean;
var
  WorkerParams: TWorkerParams;
  PipeName, CmdLine: string;
  sei: TShellExecuteInfo;
  blockSize: Int64;
begin
  Result := False;
  
  HandleLog('Elevated privileges required for disk access', llInfo);
  HandleLog('Launching worker process...', llInfo);
  
  // Prepare worker parameters
  FillChar(WorkerParams, SizeOf(WorkerParams), 0);

  if isWriteMode then
    WorkerParams.Operation := woWrite
  else
    WorkerParams.Operation := woRead;

  WorkerParams.DevicePath := devicePath;
  WorkerParams.FilePath := EditIn.Text;
  blockSize := TFileOperations.ParseSize(EditBS.Text, 512);
  WorkerParams.BlockSize := blockSize;
  WorkerParams.Count := StrToInt64Def(Trim(EditCount.Text), 0);
  WorkerParams.Seek := StrToInt64Def(Trim(EditSeek.Text), 0);
  WorkerParams.Skip := StrToInt64Def(Trim(EditSkip.Text), 0);
  WorkerParams.CheckSize := False;
  WorkerParams.VerifyHash := CheckVerifyHash.Checked;
  
  // Create unique pipe name for IPC
  PipeName := CreatePipeName('ImageWriter');
  WorkerParams.PipeName := PipeName;
  
  // Build command line
  CmdLine := BuildWorkerCommandLine(WorkerParams);
  
  // Launch worker process with elevation
  FillChar(sei, SizeOf(sei), 0);
  sei.cbSize := SizeOf(sei);
  sei.Wnd := Handle;
  sei.fMask := SEE_MASK_FLAG_DDEWAIT or SEE_MASK_FLAG_NO_UI or SEE_MASK_NOCLOSEPROCESS;
  sei.lpVerb := 'runas';
  sei.lpFile := PChar(ParamStr(0));
  sei.lpParameters := PChar(CmdLine);
  sei.nShow := SW_HIDE;

  if not ShellExecuteEx(@sei) then
  begin
    HandleLog('Failed to launch worker process: ' + SysErrorMessage(GetLastError), llError);
    Exit;
  end;

  if sei.hProcess = 0 then
  begin
    HandleLog('Worker process handle is invalid', llError);
    Exit;
  end;

  FWorkerProcess := sei.hProcess;
  HandleLog('Worker process launched successfully', llInfo);
  
  // Initialize UI for operation
  InitializeOperationUI(isWriteMode);
  
  // Create IPC thread and start it (Start is no longer called inside the constructor).
  FThread := TWorkerIPCThread.Create(Self, PipeName, FWorkerProcess, isWriteMode, EditIn.Text, blockSize);
  FThread.Start;
  FWorkerProcess := 0;

  UpdateButtonCaption;
  Result := True;
end;
{$ENDIF} // IMAGEWRITER_PRO

// Helper: Validate write operation parameters
function TMainForm.ValidateWriteOperation(const inFile, devicePath: string; blockSize: Int64): Boolean;
begin
  Result := False;
  
  // Check for special devices or regular files
  if not IsSpecialDevice(inFile) then
  begin
    if (inFile = '') or (not FileExists(inFile)) then
    begin
      HandleLog('Input file not found: ' + inFile, llError);
      Exit;
    end;
  end
  else
  begin
    HandleLog('Using special device: ' + inFile, llInfo);
  end;

  if devicePath = '' then
  begin
    HandleLog('No device selected', llError);
    Exit;
  end;
  
  if blockSize <= 0 then
  begin
    HandleLog('Invalid block size', llError);
    Exit;
  end;

  // Service-backed writes transfer each block through the IPC pipe. Validate
  // its protocol limit before volumes are locked, including values entered
  // manually or retained in the application settings.
  if Assigned(GServiceWriteClient) and GServiceWriteClient.Connected and
     (blockSize > IPC_MAX_IO_BLOCK_SIZE) then
  begin
    HandleLog(Format('Block size exceeds the service limit of %d bytes',
      [IPC_MAX_IO_BLOCK_SIZE]), llError);
    Exit;
  end;
  
  Result := True;
end;

procedure TMainForm.FinalizeArchiveOperation(const devicePath: string);
begin
  // devicePath is empty for read operations
  if devicePath <> '' then
    RestoreVolume(devicePath);

  FOperationInProgress := False;

  if devicePath <> '' then
  begin
    // Write path: full completion UI (taskbar, FlashWindow, log, sound, auto-eject)
    FinalizeOperation;
    UpdateButtonCaption;
  end
  else
    // Read path: ShowOperationResult handles taskbar, log, statusbar, UpdateButtonCaption
    ShowOperationResult;
end;

{$IFDEF IMAGEWRITER_PRO}
// Called by TServiceClient after each block during archive writes (main-thread path).
// Must NOT be used from background threads — TServiceWriteThread uses its own
// OnServiceProgress callback instead.
procedure TMainForm.HandleServiceProgress(BytesWritten: Int64);
begin
  UpdateProgress(BytesWritten);
  Application.ProcessMessages;
  if FCancelRequested and Assigned(GServiceWriteClient) then
    GServiceWriteClient.RequestCancel;
end;
{$ENDIF}

procedure TMainForm.HandleArchiveWrite(const inFile, devicePath: string; blockSize: Int64; Format: TArchiveWriteFormat);
const
  FormatName: array[TArchiveWriteFormat] of string = (
    'ZIP', 'GZIP', 'XZ', 'BZIP2', 'tar.gz', 'tar.xz', '7z');
var
  fileStream: TFileStream;
  midStream: TStream;
  decompStream: TStream;
  zipStream: TZipInputStream;
  gzipStream: TGZipInputStream;
  xzStream: TXZInputStream;
  bzip2Stream: TBZip2InputStream;
  tarStream: TTarInputStream;
  sevenZipStream: TSevenZipInputStream;
  diskSize, deviceSize, count, partitionExtentSize: Int64;
  i: Integer;
begin
  if MessageDlg(BuildWriteConfirmationMessage(inFile, ComboDevice.Text),
                mtWarning, [mbYes, mbNo], 0) <> mrYes then
  begin
    HandleLog('Archive write cancelled by user', llWarning);
    Exit;
  end;

  HandleLog('Using streaming ' + FormatName[Format] + ' decompression...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;

  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Extracting & Writing...', 0, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  FProgressTotalIsEstimate := Format in [awfGZip, awfXZ, awfBZip2];
  UpdateButtonCaption;

  PrepareVolumeForWrite(devicePath);

  fileStream := nil;
  midStream := nil;
  decompStream := nil;
  diskSize := 0;

  try
    if not EnsureNetworkShareAccess(inFile) then
    begin
      HandleLog('Network folder access error: ' + inFile, llError);
      FOperationSuccess := False;
      Exit;
    end;

    case Format of
      awfZip:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          zipStream := TZipInputStream.Create(fileStream);
          decompStream := zipStream;
          diskSize := zipStream.UncompressedSize;
          if diskSize > 0 then
            HandleLog('Uncompressed size: ' + TFileOperations.BytesToHuman(diskSize), llInfo);
        end;
      awfGZip:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          gzipStream := TGZipInputStream.Create(fileStream);
          decompStream := gzipStream;
          diskSize := fileStream.Size * 3;
          HandleLog('Estimated uncompressed size (GZIP): ' + TFileOperations.BytesToHuman(diskSize) + ' (based on 3:1 ratio)', llInfo);
        end;
      awfXZ:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          xzStream := TXZInputStream.Create(fileStream);
          decompStream := xzStream;
          diskSize := fileStream.Size * 4;
          HandleLog('Estimated uncompressed size (XZ): ' + TFileOperations.BytesToHuman(diskSize) + ' (based on 4:1 ratio)', llInfo);
        end;
      awfBZip2:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          bzip2Stream := TBZip2InputStream.Create(fileStream);
          decompStream := bzip2Stream;
          diskSize := fileStream.Size * 3;
          HandleLog('Estimated uncompressed size (BZIP2): ' + TFileOperations.BytesToHuman(diskSize) + ' (based on 3:1 ratio)', llInfo);
        end;
      awfTarGz:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          gzipStream := TGZipInputStream.Create(fileStream);
          midStream := gzipStream;
          tarStream := TTarInputStream.Create(gzipStream);
          decompStream := tarStream;
          diskSize := tarStream.FileSize;
          HandleLog('TAR file size: ' + TFileOperations.BytesToHuman(diskSize), llInfo);
        end;
      awfTarXz:
        begin
          fileStream := TFileStream.Create(inFile, fmOpenRead or fmShareDenyWrite);
          xzStream := TXZInputStream.Create(fileStream);
          midStream := xzStream;
          tarStream := TTarInputStream.Create(xzStream);
          decompStream := tarStream;
          diskSize := tarStream.FileSize;
          HandleLog('TAR file size: ' + TFileOperations.BytesToHuman(diskSize), llInfo);
        end;
      awf7Zip:
        begin
          sevenZipStream := TSevenZipInputStream.Create(inFile);
          decompStream := sevenZipStream;
          diskSize := sevenZipStream.Size;
          HandleLog('7z file size: ' + TFileOperations.BytesToHuman(diskSize), llInfo);
        end;
    end;

    // Compression ratios are only rough estimates. The end of the last parsed
    // partition provides a much better lower bound for raw disk-image formats.
    if FProgressTotalIsEstimate and (FLastPartitionCount > 0) then
    begin
      partitionExtentSize := 0;
      for i := 0 to FLastPartitionCount - 1 do
        if (FLastPartitions[i].StartLBA + FLastPartitions[i].SizeInSectors) * 512 >
           partitionExtentSize then
          partitionExtentSize :=
            (FLastPartitions[i].StartLBA + FLastPartitions[i].SizeInSectors) * 512;
      if partitionExtentSize > diskSize then
      begin
        diskSize := partitionExtentSize;
        HandleLog('Estimated uncompressed size adjusted from partition layout: ' +
          TFileOperations.BytesToHuman(diskSize), llInfo);
      end;
    end;

    // Clamp estimated/approximate sizes to device capacity (ZIP is exact, no clamp needed)
    if Format <> awfZip then
    begin
      deviceSize := GetPhysicalDiskSize(devicePath);
      if (deviceSize > 0) and (diskSize > deviceSize) then
      begin
        diskSize := deviceSize;
        HandleLog('Using device size instead: ' + TFileOperations.BytesToHuman(diskSize), llInfo);
      end;
    end;

    FTotalBytes := diskSize;
    if diskSize > 0 then
    begin
      count := diskSize div blockSize;
      if (diskSize mod blockSize) <> 0 then
        Inc(count);
      EditCount.Text := IntToStr(count);
      HandleLog('Auto-calculated block count: ' + IntToStr(count) + ' blocks', llDebug);
    end;

    if not StreamingCopyToDevice(decompStream, devicePath, blockSize, diskSize) then
    begin
      HandleLog('Streaming copy failed', llError);
      FOperationSuccess := False;
    end
    else if FCancelRequested then
    begin
      HandleLog('=== ' + FormatName[Format] + ' decompression cancelled ===', llWarning);
      FOperationSuccess := False;
    end
    else
    begin
      HandleLog('=== ' + FormatName[Format] + ' decompression completed successfully ===', llInfo);
      FOperationSuccess := True;
    end;
  except
    on E: Exception do
    begin
      HandleLog(E.Message, llError);
      FOperationSuccess := False;
    end;
  end;

  try decompStream.Free; except end;
  try midStream.Free; except end;
  try fileStream.Free; except end;

  FinalizeArchiveOperation(devicePath);
end;
procedure TMainForm.HandleZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
var
  fileStream: TFileStream;
  zipStream: TZipOutputStream;
begin
  HandleLog('Using streaming ZIP compression...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  FTotalBytes := diskSize;
  
  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Starting...', diskSize, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  UpdateButtonCaption;

  try
    fileStream := TFileStream.Create(outFile, fmCreate);
    try
      zipStream := TZipOutputStream.Create(fileStream, ChangeFileExt(ExtractFileName(outFile), '.img'));
      try
        if not StreamingCopyFromDevice(devicePath, zipStream, blockSize, diskSize) then
        begin
          HandleLog('Streaming copy failed', llError);
          FOperationSuccess := False;
        end
        else if FCancelRequested then
        begin
          HandleLog('=== ZIP compression cancelled ===', llWarning);
          FOperationSuccess := False;
        end
        else
        begin
          HandleLog('=== ZIP compression completed successfully ===', llInfo);
          FOperationSuccess := True;
        end;
      finally
        try
          zipStream.Free;
        except
          // Ignore errors when closing stream during cancel
        end;
      end;
    finally
      try
        fileStream.Free;
      except
        // Ignore errors when closing stream during cancel
      end;
    end;
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      FOperationSuccess := False;
    end;
  end;
  
  FinalizeArchiveOperation(devicePath);
end;

procedure TMainForm.HandleGZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
var
  fileStream: TFileStream;
  gzipStream: TGZipOutputStream;
begin
  HandleLog('Using streaming GZIP compression...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  FTotalBytes := diskSize;
  
  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Starting...', diskSize, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  UpdateButtonCaption;

  try
    fileStream := TFileStream.Create(outFile, fmCreate);
    try
      gzipStream := TGZipOutputStream.Create(fileStream);
      try
        if not StreamingCopyFromDevice(devicePath, gzipStream, blockSize, diskSize) then
        begin
          HandleLog('Streaming copy failed', llError);
          FOperationSuccess := False;
        end
        else if FCancelRequested then
        begin
          HandleLog('=== GZIP compression cancelled ===', llWarning);
          FOperationSuccess := False;
        end
        else
        begin
          HandleLog('=== GZIP compression completed successfully ===', llInfo);
          FOperationSuccess := True;
        end;
      finally
        try
          gzipStream.Free;
        except
          // Ignore errors when closing stream during cancel
        end;
      end;
    finally
      try
        fileStream.Free;
      except
        // Ignore errors when closing stream during cancel
      end;
    end;
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      FOperationSuccess := False;
    end;
  end;
  
  FinalizeArchiveOperation(devicePath);
end;

procedure TMainForm.HandleXZRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
var
  xzStream: TSevenZipOutputStream;
begin
  HandleLog('Using 7z.exe for XZ compression (stdin pipe)...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  FTotalBytes := diskSize;
  
  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Starting...', diskSize, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  UpdateButtonCaption;

  try
    xzStream := TSevenZipOutputStream.Create(outFile, 'txz');
    try
      if not StreamingCopyFromDevice(devicePath, xzStream, blockSize, diskSize) then
      begin
        HandleLog('Streaming copy failed', llError);
        FOperationSuccess := False;
      end
      else if FCancelRequested then
      begin
        HandleLog('=== XZ compression cancelled ===', llWarning);
        FOperationSuccess := False;
      end
      else
      begin
        HandleLog('=== XZ compression completed successfully ===', llInfo);
        FOperationSuccess := True;
      end;
    finally
      try
        xzStream.Free;
      except
        // Ignore errors when closing stream during cancel
      end;
    end;
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      FOperationSuccess := False;
    end;
  end;
  
  FinalizeArchiveOperation(devicePath);
end;

procedure TMainForm.HandleBZip2Read(const devicePath, outFile: string; blockSize, diskSize: Int64);
var
  bz2Stream: TSevenZipOutputStream;
begin
  HandleLog('Using 7z.exe for BZIP2 compression (stdin pipe)...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  FTotalBytes := diskSize;
  
  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Starting...', diskSize, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  UpdateButtonCaption;

  try
    bz2Stream := TSevenZipOutputStream.Create(outFile, 'tbz2');
    try
      if not StreamingCopyFromDevice(devicePath, bz2Stream, blockSize, diskSize) then
      begin
        HandleLog('Streaming copy failed', llError);
        FOperationSuccess := False;
      end
      else if FCancelRequested then
      begin
        HandleLog('=== BZIP2 compression cancelled ===', llWarning);
        FOperationSuccess := False;
      end
      else
      begin
        HandleLog('=== BZIP2 compression completed successfully ===', llInfo);
        FOperationSuccess := True;
      end;
    finally
      try
        bz2Stream.Free;
      except
        // Ignore errors when closing stream during cancel
      end;
    end;
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      FOperationSuccess := False;
    end;
  end;
  
  FinalizeArchiveOperation(devicePath);
end;

procedure TMainForm.Handle7ZipRead(const devicePath, outFile: string; blockSize, diskSize: Int64);
var
  sevenzStream: TSevenZipOutputStream;
begin
  HandleLog('Using 7z.exe for 7z compression (stdin pipe)...', llInfo);
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  FTotalBytes := diskSize;
  
  TOperationUIHelper.InitializeOperationUI(StatusBar, ProgressBar, 'Starting...', diskSize, FTaskbarList);
  FCancelRequested := False;
  FOperationInProgress := True;
  UpdateButtonCaption;

  try
    sevenzStream := TSevenZipOutputStream.Create(outFile, 't7z');
    try
      if not StreamingCopyFromDevice(devicePath, sevenzStream, blockSize, diskSize) then
      begin
        HandleLog('Streaming copy failed', llError);
        FOperationSuccess := False;
      end
      else if FCancelRequested then
      begin
        HandleLog('=== 7z compression cancelled ===', llWarning);
        FOperationSuccess := False;
      end
      else
      begin
        HandleLog('=== 7z compression completed successfully ===', llInfo);
        FOperationSuccess := True;
      end;
    finally
      try
        sevenzStream.Free;
      except
        // Ignore errors when closing stream during cancel
      end;
    end;
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      FOperationSuccess := False;
    end;
  end;
  
  FinalizeArchiveOperation(devicePath);
end;

procedure TMainForm.HandleRegularOperation(isWriteMode: Boolean; const inFile, outFile: string; blockSize: Int64);
var
  count, seek, skip, fileSize: Int64;
  noTrunc, stopType: Boolean;
  devicePath: string;
begin
  // Get devicePath from outFile (write mode) or inFile (read mode)
  if isWriteMode then
    devicePath := outFile
  else
    devicePath := inFile;

  count := StrToInt64Def(EditCount.Text, -1);
  HandleLog('Requested block count: ' + IntToStr(count), llDebug);
  
  // CRITICAL FIX: Recalculate count based on FILE size, not device size
  // This ensures progress bar shows correct percentage
  if isWriteMode and (inFile <> '') and FileExists(inFile) and not IsGZipFile(inFile) and not IsZipFile(inFile) then
  begin
    fileSize := GetFileSize64(inFile);
    if fileSize > 0 then
    begin
      count := fileSize div blockSize;
      if (fileSize mod blockSize) <> 0 then
        Inc(count);
      HandleLog('Block count recalculated from source-file size: ' +
        IntToStr(count) + ' blocks', llDebug);
    end;
  end;
  
  seek := StrToInt64Def(EditSeek.Text, 0);
  skip := StrToInt64Def(EditSkip.Text, 0);
  noTrunc := False;
  stopType := (count > 0); // Check size only if count is specified

  HandleLog('Block size: ' + IntToStr(blockSize) + ' bytes', llDebug);
  HandleLog('Block count: ' + IntToStr(count), llDebug);
  if count > 0 then
    HandleLog('Total data size: ' + TFileOperations.BytesToHuman(count * blockSize), llDebug);
  HandleLog('Seek: ' + IntToStr(seek) + ' blocks', llDebug);
  HandleLog('Skip: ' + IntToStr(skip) + ' blocks', llDebug);
  HandleLog('Check size: ' + BoolToStr(stopType, True), llDebug);
  
  // Show confirmation dialog before writing
  if isWriteMode then
  begin
    if MessageDlg(BuildWriteConfirmationMessage(inFile, ComboDevice.Text), 
                  mtWarning, [mbYes, mbNo], 0) <> mrYes then
    begin
      HandleLog('Operation cancelled by user', llWarning);
      Exit;
    end;
  end;
  
  // Prepare volume for write (lock and dismount)
  if isWriteMode then
    PrepareVolumeForWrite(devicePath);
    
  HandleLog('Starting copy operation...', llDebug);

  FOperationSuccess := True; // Assume success, will change on error
  FStartTime := Now;
  FLastProgress := 0;
  FLastUpdateTime := Now;
  StatusBar.Panels[0].Text := '0%';
  StatusBar.Panels[1].Text := '';
  StatusBar.Panels[2].Text := '';
  if isWriteMode then
    StatusBar.Panels[3].Text := 'Writing...'
  else
    StatusBar.Panels[3].Text := 'Reading...';
  
  // Set FTotalBytes for progress
  if count > 0 then
  begin
    FTotalBytes := count * blockSize;
    HandleLog('FTotalBytes set to: ' + TFileOperations.BytesToHuman(FTotalBytes) + ' (' + IntToStr(FTotalBytes) + ' bytes) = ' + IntToStr(count) + ' blocks * ' + IntToStr(blockSize) + ' bytes', llInfo);
  end
  else
  begin
    FTotalBytes := 0;
    HandleLog('FTotalBytes set to: 0 (count is 0 or negative)', llWarning);
  end;
  
  // Set taskbar progress
  if Assigned(FTaskbarList) then
    FTaskbarList.SetProgressState(Application.Handle, TBPF_NORMAL);

  ProgressBar.Progress := 0;

  {$IFDEF IMAGEWRITER_PRO}
  // When writing to a physical device and service is connected, hand off to a
  // background thread so the UI stays responsive during the IPC-based write.
  if isWriteMode and
     (Copy(outFile, 1, 4) = '\\?\') and
     Assigned(GServiceWriteClient) and GServiceWriteClient.Connected then
  begin
    if not EnsureNetworkShareAccess(inFile) then
    begin
      HandleLog('Network folder access error: ' + inFile, llError);
      Exit;
    end;
    FCancelRequested := False;
    FOperationInProgress := True;
    UpdateButtonCaption;
    FThread := TServiceWriteThread.Create(Self, inFile, outFile, blockSize, count);
    FThread.Start;
    Exit;
  end;
  {$ENDIF}

  // Create thread and start it (Start is no longer called inside the constructor
  // to avoid double-start via AfterConstruction).
  FCancelRequested := False;
  FOperationInProgress := True;
  FThread := TDDThread.Create(Self, inFile, outFile, blockSize, count, skip, seek, noTrunc, stopType);
  FThread.Start;
  
  // Update button caption after FThread is assigned
  UpdateButtonCaption;
end;

function TMainForm.CheckArchiveComment(const inFile: string; isZip, isGZip: Boolean): Boolean;
var
  archiveComment: string;
begin
  Result := True; // Proceed by default
  
  if isZip or isGZip then
  begin
    if isZip then
    begin
      archiveComment := GetZipComment(inFile);
      HandleLog('File type: Archive (ZIP)', llInfo);
    end
    else
    begin
      archiveComment := GetGZipComment(inFile);
      HandleLog('File type: Archive (GZIP)', llInfo);
    end;

    if archiveComment <> '' then
    begin
      if MessageDlg(archiveComment, mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
      begin
        HandleLog('Operation cancelled by user', llWarning);
        Result := False;
      end;
    end;
  end
end;

function TMainForm.CheckDeviceSizeForWrite(const devicePath: string; fileSize: Int64): Boolean;
var
  deviceSize: Int64;
begin
  Result := True; // Proceed by default
  
  deviceSize := GetPhysicalDiskSize(devicePath);
  if deviceSize > 0 then
    HandleLog('Verified physical target capacity: ' +
      TFileOperations.BytesToHuman(deviceSize) + ' (' + IntToStr(deviceSize) +
      ' bytes)', llDebug)
  else
    HandleLog('Could not verify physical target capacity before writing', llWarning);
  if (deviceSize > 0) and (fileSize > 0) and (fileSize > deviceSize) then
  begin
    HandleLog('Image file is larger than target device', llWarning);
    HandleLog('File: ' + TFileOperations.BytesToHuman(fileSize) + ', Device: ' + TFileOperations.BytesToHuman(deviceSize), llWarning);
    
    if MessageDlg('Warning: Image size (' + TFileOperations.BytesToHuman(fileSize) + ') exceeds device size (' + 
                  TFileOperations.BytesToHuman(deviceSize) + '). The image will be truncated. Continue?',
                  mtWarning, [mbYes, mbNo], 0) <> mrYes then
    begin
      HandleLog('Operation cancelled by user', llWarning);
      Result := False;
    end;
  end;
end;

function TMainForm.ValidateReadOperation(const devicePath, outFile: string): Boolean;
begin
  Result := False;
  
  if devicePath = '' then
  begin
    HandleLog('No device selected', llError);
    Exit;
  end;

  if outFile = '' then
  begin
    HandleLog('Output file not specified', llError);
    Exit;
  end;
  
  // Check if output file already exists
  if FileExists(outFile) then
  begin
    if MessageDlg('File "' + outFile + '" already exists. Do you want to overwrite it?', 
                  mtWarning, [mbYes, mbNo], 0) <> mrYes then
    begin
      HandleLog('Operation cancelled by user - file already exists', llWarning);
      Exit;
    end;
  end;
  
  Result := True;
end;

procedure TMainForm.ButtonStartClick(Sender: TObject);
var
  inFile, outFile, devicePath: string;
  blockSize, count, diskSize, fileSize: Int64;
  isWriteMode: Boolean;
  isGZip: Boolean;
  isZip: Boolean;
  archiveType: TArchiveType;
  DiskNum: Integer;
begin
  // Handle cancel request for ongoing operations
  if HandleCancelRequest then
    Exit;

  isWriteMode := (RadioGroupMode.ItemIndex = 0);

  HandleLog('=== Starting operation ===', llInfo);
  HandleLog('Mode: ' + RadioGroupMode.Items[RadioGroupMode.ItemIndex], llInfo);
  
  // Save file to history on operation start
  if Trim(EditIn.Text) <> '' then
    AddToFileHistory(EditIn.Text);
  
  // Determine if we need elevated privileges (working with physical disk)
  devicePath := GetDevicePath(ComboDevice.ItemIndex);
  FUseElevation := (Pos('PHYSICALDRIVE', UpperCase(devicePath)) > 0);

  HandleLog('Device path: ' + devicePath, llDebug);
  HandleLog('FUseElevation = ' + BoolToStr(FUseElevation, True), llDebug);
  HandleLog('IsProcessElevated = ' + BoolToStr(IsProcessElevated, True), llDebug);
  
  // If elevation is needed and we don't have admin rights
  if FUseElevation and not IsProcessElevated then
  begin
    {$IFDEF IMAGEWRITER_PRO}
    // Pro version: try to connect to Windows Service first (no UAC required)
    if ConnectToService then
    begin
      // Service will handle privileged operations via IPC
      // Continue execution - StreamingCopyToDevice will use service
    end
    else
    begin
      // Service not available - show error and abort
      HandleLog('ImageWriter Pro Service is not available.', llError);
      HandleLog('Please ensure the service is installed and running:', llError);
      HandleLog('  Run "ImageWriterPro.exe --install" as Administrator (one-time setup)', llError);
      HandleLog('  Then restart ImageWriterPro.exe', llError);
      Exit;
    end;
    {$ELSE}
    // Classic version: use elevated worker process (UAC prompt)
    if LaunchElevatedWorker(isWriteMode, devicePath) then
      Exit
    else
      Exit; // Failed to launch worker
    {$ENDIF}
  end;

  if isWriteMode then
  begin
    // Write mode: file -> device
    inFile := EditIn.Text;
    devicePath := GetDevicePath(ComboDevice.ItemIndex);
    outFile := devicePath;
    FDevicePath := devicePath;
    FIsWriteMode := True;
    
    // Проверить health status устройства перед записью
    DiskNum := ExtractDiskNumberFromPath(devicePath);
    if (DiskNum >= 0) and not ValidateDeviceForWrite(DiskNum) then
    begin
      HandleLog('Operation cancelled due to device health issues', llWarning);
      Exit;
    end;
    
    // Block size is already calculated in ComboDeviceChange
    blockSize := TFileOperations.ParseSize(EditBS.Text, 512);
    if blockSize <= 0 then
    begin
      HandleLog('Invalid block size: ' + EditBS.Text, llError);
      blockSize := 512;
      EditBS.Text := '512';
    end;

    // Validate write operation parameters
    if not ValidateWriteOperation(inFile, devicePath, blockSize) then
      Exit;

    
    // Check archive type using ArchiveHandler
    archiveType := TArchiveHandler.DetectArchiveType(inFile);
    isGZip := (archiveType = atGZip);
    isZip := (archiveType = atZip);
    
    // Check for archive comment and confirm
    if not CheckArchiveComment(inFile, isZip, isGZip) then
      Exit;

    HandleLog('Source file: ' + inFile, llInfo);
    HandleLog('Target device: ' + devicePath + ' (' + ComboDevice.Text + ')', llInfo);
    
    // Get file size and calculate block count
    fileSize := 0; // Initialize to avoid potential use of uninitialized variable
    try
      fileSize := GetFileSize64(inFile);
      if fileSize > 0 then
        HandleLog('File size: ' + TFileOperations.BytesToHuman(fileSize) + ' (' + IntToStr(fileSize) + ' bytes)', llInfo);
        
      // Auto-calculate count based on file size
      if (Trim(EditCount.Text) = '') and (blockSize > 0) then
      begin
        count := fileSize div blockSize;
        if (fileSize mod blockSize) <> 0 then
          Inc(count);
        EditCount.Text := IntToStr(count);
        HandleLog('Auto-calculated block count: ' + IntToStr(count) + ' blocks (based on file size)', llDebug);
      end;
    except
      on E: Exception do
        HandleLog('Cannot determine file size: ' + E.Message, llWarning);
    end;

    // Check if image fits on device
    if not CheckDeviceSizeForWrite(devicePath, fileSize) then
      Exit;

    HandleLog('Writing: ' + inFile + ' -> ' + devicePath, llInfo);
    
    // Handle archive formats
    case archiveType of
      atZip:   begin HandleArchiveWrite(inFile, devicePath, blockSize, awfZip);   Exit; end;
      atGZip:  begin HandleArchiveWrite(inFile, devicePath, blockSize, awfGZip);  Exit; end;
      atXZ:    begin HandleArchiveWrite(inFile, devicePath, blockSize, awfXZ);    Exit; end;
      atBZip2: begin HandleArchiveWrite(inFile, devicePath, blockSize, awfBZip2); Exit; end;
      atTarGz: begin HandleArchiveWrite(inFile, devicePath, blockSize, awfTarGz); Exit; end;
      atTarXz: begin HandleArchiveWrite(inFile, devicePath, blockSize, awfTarXz); Exit; end;
      at7Zip:  begin HandleArchiveWrite(inFile, devicePath, blockSize, awf7Zip);  Exit; end;
    end;
  end
  else
  begin
    // Read mode: device -> file
    devicePath := GetDevicePath(ComboDevice.ItemIndex);
    inFile := devicePath;
    outFile := EditIn.Text;

    FDevicePath := devicePath;
    FIsWriteMode := False;
    
    // Validate read operation parameters
    if not ValidateReadOperation(devicePath, outFile) then
      Exit;
    
    // Check if output should be GZIP or ZIP archive
    isGZip := IsGZipFile(outFile);
    isZip := IsZipFile(outFile);
    if isZip then
      HandleLog('File type: Archive (ZIP)', llInfo)
    else if isGZip then
      HandleLog('File type: Archive (GZIP)', llInfo)
    else
      HandleLog('File type: Regular file', llInfo);

    HandleLog('Source device: ' + devicePath + ' (' + ComboDevice.Text + ')', llInfo);
    HandleLog('Target file: ' + outFile, llInfo);
    
    // Block size is already calculated in ComboDeviceChange
    blockSize := TFileOperations.ParseSize(EditBS.Text, 512);
    if blockSize <= 0 then
    begin
      HandleLog('Invalid block size: ' + EditBS.Text, llError);
      blockSize := 512;
      EditBS.Text := '512';
    end;

    // Get disk size and calculate block count
    diskSize := GetPhysicalDiskSize(devicePath);
    // Auto-calculate count based on disk size
    if Trim(EditCount.Text) = '' then
    begin
      if diskSize > 0 then
      begin
        count := diskSize div blockSize;
        if (diskSize mod blockSize) <> 0 then
          Inc(count);
        EditCount.Text := IntToStr(count);
        HandleLog('Auto-calculated block count: ' + IntToStr(count) + ' blocks (based on disk size)', llDebug);
        HandleLog('Enabled size checking for device read', llDebug);
      end
      else
        HandleLog('Cannot determine disk size', llWarning);
    end;

    HandleLog('Reading: ' + devicePath + ' -> ' + outFile, llInfo);
    
    // Read count from EditCount (can be auto-calculated or specified manually)
    count := StrToInt64Def(EditCount.Text, -1);
    if count > 0 then
      diskSize := count * blockSize; // Use size from count (diskSize already retrieved above)
    
    // Detect archive type for compression
    archiveType := TArchiveHandler.DetectArchiveType(outFile);
    
    case archiveType of
      atZip:
        begin
          HandleZipRead(devicePath, outFile, blockSize, diskSize);
          Exit;
        end;
      atGZip:
        begin
          HandleGZipRead(devicePath, outFile, blockSize, diskSize);
          Exit;
        end;
      atXZ:
        begin
          HandleXZRead(devicePath, outFile, blockSize, diskSize);
          Exit;
        end;
      atBZip2:
        begin
          HandleBZip2Read(devicePath, outFile, blockSize, diskSize);
          Exit;
        end;
      at7Zip:
        begin
          Handle7ZipRead(devicePath, outFile, blockSize, diskSize);
          Exit;
        end;
    end;
  end;

  // Handle regular (non-archive) operations
  HandleRegularOperation(isWriteMode, inFile, outFile, blockSize);
end;

function IsZipFile(const FileName: string): Boolean;
var
  Ext: string;
begin
  Ext := LowerCase(ExtractFileExt(FileName));
  Result := (Ext = '.zip');
end;

function IsXZFile(const FileName: string): Boolean;
var
  Ext, BaseExt: string;
begin
  Ext := LowerCase(ExtractFileExt(FileName));
  Result := (Ext = '.xz');
  
  // Check double extensions: .img.xz, .iso.xz, .bin.xz
  if Result then
  begin
    BaseExt := LowerCase(ExtractFileExt(ChangeFileExt(FileName, '')));
    Result := (BaseExt = '.img') or (BaseExt = '.iso') or (BaseExt = '.bin') or (BaseExt = '');
  end;
end;

function IsTarXZFile(const FileName: string): Boolean;
var
  Ext: string;
  BaseName: string;
begin
  Result := False;
  Ext := LowerCase(ExtractFileExt(FileName));
  if (Ext = '.xz') then
  begin
    BaseName := ChangeFileExt(FileName, '');
    Ext := LowerCase(ExtractFileExt(BaseName));
    Result := (Ext = '.tar');
  end;
end;

function IsCompressedImage(const FileName: string): Boolean;
var
  Ext, BaseExt: string;
  archiveType: TArchiveType;
begin
  archiveType := TArchiveHandler.DetectArchiveType(FileName);
  Result := archiveType <> atNone;
  
  // For tar archives, they're not considered direct disk images
  if (archiveType = atTarGz) or (archiveType = atTarXz) then
    Result := False;
  
  // For compressed files, check if it's an image (double extension)
  if Result and (archiveType in [atGZip, atXZ, atBZip2]) then
  begin
    Ext := LowerCase(ExtractFileExt(FileName));
    if (Ext = '.gz') or (Ext = '.xz') or (Ext = '.bz2') then
    begin
      BaseExt := LowerCase(ExtractFileExt(ChangeFileExt(FileName, '')));
      // Accept .img, .iso, .bin or no extension
      Result := (BaseExt = '.img') or (BaseExt = '.iso') or (BaseExt = '.bin') or (BaseExt = '');
    end;
  end;
end;

function IsArchiveFile(const FileName: string): Boolean;
begin
  Result := TArchiveHandler.DetectArchiveType(FileName) <> atNone;
end;

function GetDriveTypeString(const FilePath: string): string;
var
  DriveType: UINT;
  RootPath: string;
begin
  Result := 'Unknown';
  
  // Check for UNC path (\\server\share or \\192.168.x.x\share)
  if (Length(FilePath) >= 2) and (FilePath[1] = '\') and (FilePath[2] = '\') then
  begin
    Result := 'Network (UNC)';
    Exit;
  end;
  
  // Get drive letter (C:, D:, etc.)
  if (Length(FilePath) >= 2) and (FilePath[2] = ':') then
  begin
    RootPath := Copy(FilePath, 1, 3); // "C:\"
    DriveType := GetDriveType(PChar(RootPath));

    case DriveType of
      DRIVE_REMOVABLE:
        Result := 'Removable';
      DRIVE_FIXED:
        Result := 'Fixed';
      DRIVE_REMOTE:
        Result := 'Network';
      DRIVE_CDROM:
        Result := 'CD-ROM';
      DRIVE_RAMDISK:
        Result := 'RAM Disk';
      DRIVE_NO_ROOT_DIR:
        Result := 'Invalid';
    else
      Result := 'Unknown';
    end;
  end;
end;

function IsGZipFile(const FileName: string): Boolean;
var
  Ext, BaseExt: string;
begin
  Ext := LowerCase(ExtractFileExt(FileName));
  Result := (Ext = '.gz') or (Ext = '.gzip');
  
  // Check double extensions: .img.gz, .iso.gz, .bin.gz
  if Result then
  begin
    BaseExt := LowerCase(ExtractFileExt(ChangeFileExt(FileName, '')));
    Result := (BaseExt = '.img') or (BaseExt = '.iso') or (BaseExt = '.bin') or (BaseExt = '');
  end;
end;

function IsTarGZFile(const FileName: string): Boolean;
var
  Ext: string;
  BaseName: string;
begin
  Result := False;
  Ext := LowerCase(ExtractFileExt(FileName));
  if (Ext = '.gz') or (Ext = '.gzip') then
  begin
    BaseName := ChangeFileExt(FileName, '');
    Ext := LowerCase(ExtractFileExt(BaseName));
    Result := (Ext = '.tar');
  end;
end;

function IsSpecialDevice(const Path: string): Boolean;
begin
  Result := (Path = '/dev/zero') or (Path = '/dev/random') or (Path = '/dev/null') or (Path = '-');
end;

function TMainForm.CalculateFileMD5(const FileName: string): string;
var
  HashAlgo: string;
  Algorithm: THashAlgorithm;
begin
  try
    HashAlgo := 'MD5';
    if Assigned(ComboHashAlgo) and (ComboHashAlgo.ItemIndex >= 0) then
      HashAlgo := ComboHashAlgo.Text;
    
    if HashAlgo = 'SHA256' then
      Algorithm := haSHA256
    else
      Algorithm := haMD5;
    
    Result := THashUtils.CalculateFileHash(FileName, Algorithm);
  except
    Result := '';
  end;
end;

function TMainForm.CalculateDeviceMD5(const DevicePath: string; Size: Int64): string;
var
  HashAlgo: string;
  Algorithm: THashAlgorithm;
begin
  try
    HashAlgo := 'MD5';
    if Assigned(ComboHashAlgo) and (ComboHashAlgo.ItemIndex >= 0) then
      HashAlgo := ComboHashAlgo.Text;
    
    if HashAlgo = 'SHA256' then
      Algorithm := haSHA256
    else
      Algorithm := haMD5;
    
    Result := THashUtils.CalculateDeviceHash(DevicePath, Size, Algorithm);
  except
    on E: Exception do
    begin
      HandleLog('' + E.Message, llError);
      Result := '';
    end;
  end;
end;

procedure TMainForm.SaveHashToFile(const ImageFile, Hash: string);
var
  HashAlgo: string;
  Algorithm: THashAlgorithm;
begin
  HashAlgo := 'MD5';
  if Assigned(ComboHashAlgo) and (ComboHashAlgo.ItemIndex >= 0) then
    HashAlgo := ComboHashAlgo.Text;
  
  if HashAlgo = 'SHA256' then
    Algorithm := haSHA256
  else
    Algorithm := haMD5;
  
  try
    THashUtils.SaveHashToFile(ImageFile, Hash, Algorithm);
    HandleLog('Hash saved to: ' + ChangeFileExt(ImageFile, THashUtils.GetHashExtension(Algorithm)), llInfo);
  except
    on E: Exception do
      HandleLog('Failed to save hash file: ' + E.Message, llError);
  end;
end;

procedure TMainForm.LoadFileHistory;
begin
  FSettingsManager.LoadFileHistory(EditIn);

  // Pseudo-devices are permanent choices, independent of saved file history.
  if EditIn.Items.IndexOf('/dev/random') < 0 then
    EditIn.Items.Add('/dev/random');
  if EditIn.Items.IndexOf('/dev/zero') < 0 then
    EditIn.Items.Add('/dev/zero');
end;

procedure TMainForm.SaveFileHistory;
begin
  FSettingsManager.SaveFileHistory(EditIn);
end;

procedure TMainForm.AddToFileHistory(const FilePath: string);
begin
  FSettingsManager.AddToFileHistory(EditIn, FilePath);

  // Adding a real path can trim the ComboBox to the history limit. Restore the
  // permanent pseudo-devices if they were the items removed from the tail.
  if EditIn.Items.IndexOf('/dev/random') < 0 then
    EditIn.Items.Add('/dev/random');
  if EditIn.Items.IndexOf('/dev/zero') < 0 then
    EditIn.Items.Add('/dev/zero');
end;

procedure TMainForm.LoadSettings;
begin
  FSettingsManager.LoadSettings(EditBS, EditCount, EditSeek, EditSkip,
    CheckAdvanced, CheckShowFixed, CheckVerifyHash, CheckAutoEject, ComboHashAlgo);
end;

procedure TMainForm.SaveSettings;
begin
  FSettingsManager.SaveSettings(EditBS, EditCount, EditSeek, EditSkip,
    CheckAdvanced, CheckShowFixed, CheckVerifyHash, CheckAutoEject, ComboHashAlgo);
end;

function StreamingCopyToDevice(InStream: TStream; OutFileName: string; BlockSize, TotalSize: Int64): Boolean;
var
  OutHandle: THandle;
  Buffer: Pointer;
  BytesRead, BytesWritten: DWORD;
  TotalProcessed: Int64;
  LastError: DWORD;
  ReachedEOF: Boolean;
  SummaryLevel: TLogLevel;
begin
  Result := False;

  // If service client is available, use service for write (no UAC required)
  if Assigned(GServiceWriteClient) and GServiceWriteClient.Connected then
  begin
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Using ImageWriter Pro Service for write operation', llInfo);
    Result := GServiceWriteClient.WriteToDevice(OutFileName, InStream, BlockSize);
    if Assigned(AppMainForm) then
    begin
      if Result then
        SummaryLevel := llInfo
      else
        SummaryLevel := llWarning;
      AppMainForm.HandleLog('Service copy summary: blocks=' +
        IntToStr(GServiceWriteClient.LastBlocksTransferred) +
        '; bytes=' + TFileOperations.BytesToHuman(
          GServiceWriteClient.LastBytesTransferred) +
        '; duration=' + IntToStr(GServiceWriteClient.LastDurationMS) + ' ms' +
        '; result=' + IfThen(Result, 'success', 'failed'),
        SummaryLevel);
    end;
    if not Result and Assigned(AppMainForm) then
      AppMainForm.HandleLog('Service write failed: ' + GServiceWriteClient.LastError, llError);
    Exit;
  end;

  if TotalSize = 0 then
  begin
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('TotalSize=0: unknown archive size, reading stream until EOF', llInfo);
  end;

  if Assigned(AppMainForm) then
    AppMainForm.HandleLog('Opening device for writing: ' + OutFileName, llDebug);
  // PhysicalDrive is a raw block device.  Request read/write access together:
  // several storage filters reject a write-only raw handle at WriteFile time,
  // although CreateFile itself succeeds.
  OutHandle := CreateFile(PChar(OutFileName), GENERIC_READ or GENERIC_WRITE,
    0, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if OutHandle = INVALID_HANDLE_VALUE then
  begin
    LastError := GetLastError;
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Failed to open device. Error code: ' + IntToStr(LastError), llError);
    Exit;
  end;

  if Assigned(AppMainForm) then
  begin
    AppMainForm.HandleLog('Device opened successfully (requested access: GENERIC_READ | GENERIC_WRITE)', llDebug);
    AppMainForm.HandleLog('Block size: ' + IntToStr(BlockSize) + ' bytes', llDebug);
    AppMainForm.HandleLog('Total size to write: ' + TFileOperations.BytesToHuman(TotalSize), llDebug);
  end;

  GetMem(Buffer, BlockSize);
  try
    TotalProcessed := 0;
    ReachedEOF := False;
    // TotalSize may only be an estimate for compressed formats. Always consume
    // the source through EOF so XZ/GZIP/BZIP2 images cannot be truncated when
    // their real expansion ratio differs from the estimate.
    while True do
    begin
      // Process UI messages first to handle cancel requests
      Application.ProcessMessages;
      
      // Check for cancel request
      if Assigned(AppMainForm) and AppMainForm.FCancelRequested then
      begin
        AppMainForm.HandleLog('Operation cancelled by user', llWarning);
        Break;
      end;
      
      BytesRead := InStream.Read(Buffer^, BlockSize);
      if BytesRead = 0 then
      begin
        ReachedEOF := True;
        if Assigned(AppMainForm) then
          AppMainForm.HandleLog('Stream ended, read 0 bytes', llDebug);
        Break;
      end;

      // Final check before writing to disk
      if Assigned(AppMainForm) and AppMainForm.FCancelRequested then
      begin
        AppMainForm.HandleLog('Operation cancelled before write', llWarning);
        Break;
      end;

      if not WriteFile(OutHandle, Buffer^, BytesRead, BytesWritten, nil) then
      begin
        LastError := GetLastError;
        if Assigned(AppMainForm) then
        begin
          AppMainForm.HandleLog('WriteFile failed. Win32 error ' +
            IntToStr(LastError) + ': ' + SysErrorMessage(LastError), llError);
          AppMainForm.HandleLog('Total written before error: ' + TFileOperations.BytesToHuman(TotalProcessed), llInfo);
        end;
        Break;
      end;

      if BytesWritten <> BytesRead then
      begin
        if Assigned(AppMainForm) then
        begin
          AppMainForm.HandleLog('Partial write! Read: ' + IntToStr(BytesRead) + ', Written: ' + IntToStr(BytesWritten), llError);
          AppMainForm.HandleLog('Disk may be full or hardware error occurred', llError);
        end;
        Result := False;
        Break;
      end;

      Inc(TotalProcessed, BytesWritten);
      
      // Update progress bar
      if Assigned(AppMainForm) then
        AppMainForm.UpdateProgress(TotalProcessed);
    end;

    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Total bytes written: ' + TFileOperations.BytesToHuman(TotalProcessed), llInfo);
    Result := (TotalProcessed > 0) and ReachedEOF;
  finally
    FreeMem(Buffer);
    if OutHandle <> INVALID_HANDLE_VALUE then
    begin
      // Flush write cache to disk
      if not FlushFileBuffers(OutHandle) then
      begin
        if Assigned(AppMainForm) then
          AppMainForm.HandleLog('Failed to flush buffers: ' + SysErrorMessage(GetLastError), llWarning);
      end;
      CloseHandle(OutHandle);
      if Assigned(AppMainForm) then
        AppMainForm.HandleLog('Device closed', llDebug);
    end;
  end;
end;

function StreamingCopyFromDevice(InFileName: string; OutStream: TStream; BlockSize, TotalSize: Int64): Boolean;
var
  InHandle: THandle;
  Buffer: Pointer;
  BytesRead, BytesWritten: DWORD;
  TotalProcessed: Int64;
  LastError: DWORD;
begin
  Result := False;

  // If service client is available, route through service (avoids ACCESS_DENIED in GUI)
  {$IFDEF IMAGEWRITER_PRO}
  if Assigned(GServiceWriteClient) and GServiceWriteClient.Connected then
  begin
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Using ImageWriter Pro Service for read operation', llDebug);
    Result := GServiceWriteClient.ReadFromDevice(InFileName, OutStream, BlockSize, TotalSize);
    Exit;
  end;
  {$ENDIF}

  if Assigned(AppMainForm) then
    AppMainForm.HandleLog('Opening device for reading: ' + InFileName, llDebug);
  InHandle := CreateFile(PChar(InFileName), GENERIC_READ, FILE_SHARE_READ, nil, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
  if InHandle = INVALID_HANDLE_VALUE then
  begin
    LastError := GetLastError;
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Failed to open device. Error code: ' + IntToStr(LastError), llError);
    Exit;
  end;

  if Assigned(AppMainForm) then
  begin
    AppMainForm.HandleLog('Device opened successfully', llDebug);
    AppMainForm.HandleLog('Block size: ' + IntToStr(BlockSize) + ' bytes', llDebug);
    AppMainForm.HandleLog('Total size to read: ' + TFileOperations.BytesToHuman(TotalSize), llDebug);
  end;

  GetMem(Buffer, BlockSize);
  try
    TotalProcessed := 0;
    while TotalProcessed < TotalSize do
    begin
      // Process UI messages first to handle cancel requests
      Application.ProcessMessages;
      
      // Check for cancel request
      if Assigned(AppMainForm) and AppMainForm.FCancelRequested then
      begin
        AppMainForm.HandleLog('Operation cancelled by user', llWarning);
        Break;
      end;
      
      if not ReadFile(InHandle, Buffer^, BlockSize, BytesRead, nil) then
      begin
        LastError := GetLastError;
        if Assigned(AppMainForm) then
        begin
          AppMainForm.HandleLog('ReadFile failed. Error code: ' + IntToStr(LastError), llError);
          AppMainForm.HandleLog('Total read before error: ' + TFileOperations.BytesToHuman(TotalProcessed), llInfo);
        end;
        Break;
      end;
      if BytesRead = 0 then
      begin
        if Assigned(AppMainForm) then
          AppMainForm.HandleLog('Device read ended (0 bytes)', llDebug);
        Break;
      end;

      BytesWritten := OutStream.Write(Buffer^, BytesRead);
      if BytesWritten <> BytesRead then
      begin
        if Assigned(AppMainForm) then
          AppMainForm.HandleLog('Partial stream write! Read: ' + IntToStr(BytesRead) + ', Written: ' + IntToStr(BytesWritten), llWarning);
      end;

      Inc(TotalProcessed, BytesWritten);
      
      // Limit TotalProcessed to TotalSize value
      if TotalProcessed > TotalSize then
        TotalProcessed := TotalSize;
      
      // Update progress bar
      if Assigned(AppMainForm) then
        AppMainForm.UpdateProgress(TotalProcessed);
      
      // Process UI messages to prevent freezing
      Application.ProcessMessages;
    end;

    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Total bytes read: ' + TFileOperations.BytesToHuman(TotalProcessed), llInfo);
    Result := (TotalProcessed > 0);
  finally
    FreeMem(Buffer);
    CloseHandle(InHandle);
    if Assigned(AppMainForm) then
      AppMainForm.HandleLog('Device closed', llDebug);
  end;
end;

// === Context Menu Handlers ===

procedure TMainForm.MenuItemSelectAllClick(Sender: TObject);
begin
  HtmlLog.SelectAll;
end;

procedure TMainForm.MenuItemCopyClick(Sender: TObject);
begin
  HtmlLog.CopyToClipboard;
end;

procedure TMainForm.MenuItemSaveAsClick(Sender: TObject);
begin
  SaveDialogLog.FileName := 'ImageWriter_Log_' + FormatDateTime('yyyymmdd_hhnnss', Now) + '.txt';
  if SaveDialogLog.Execute then
  begin
    try
      if (FLogFileName <> '') and FileExists(FLogFileName) then
        CopyFile(PChar(FLogFileName), PChar(SaveDialogLog.FileName), False)
      else if Assigned(FLogHTML) then
        FLogHTML.SaveToFile(SaveDialogLog.FileName, TEncoding.UTF8);
      HandleLog('Log saved to: ' + SaveDialogLog.FileName, llInfo);
    except
      on E: Exception do
        HandleLog('Error saving log: ' + E.Message, llError);
    end;
  end;
end;

{$IFNDEF IMAGEWRITER_PRO}
{ TWorkerIPCThread }

constructor TWorkerIPCThread.Create(Owner: TMainForm; const PipeName: string; WorkerProcess: THandle; IsWriteMode: Boolean; const FilePath: string; BlockSize: Integer);
begin
  inherited Create(True);
  FreeOnTerminate := True;
  FOwner := Owner;
  FPipeName := PipeName;
  FWorkerProcess := WorkerProcess;
  FSuccess := True;
  FProgress := 0;
  FTotal := 0;
  FIsWriteMode := IsWriteMode;
  FFilePath := FilePath;
  FBlockSize := BlockSize;

  FPipe := TIPCPipeClient.Create(PipeName);
  // Do NOT call Start here — see TDDThread.Create for explanation.
end;

destructor TWorkerIPCThread.Destroy;
begin
  // Send cancel signal to worker
  if Assigned(FPipe) and FPipe.Connected then
  begin
    try
      FPipe.SendMessage(ipcCancel, '');
      Sleep(100); // Give worker time to process cancel
    except
      // Ignore errors on shutdown
    end;
  end;

  if Assigned(FPipe) then
    FPipe.Free;
  
  // Wait for worker to exit (up to 5 seconds)
  if FWorkerProcess <> 0 then
  begin
    if WaitForSingleObject(FWorkerProcess, 5000) = WAIT_TIMEOUT then
    begin
      // Worker didn't exit gracefully, force terminate
      TerminateProcess(FWorkerProcess, 1);
    end;
    CloseHandle(FWorkerProcess);
  end;

  inherited;
end;

procedure TWorkerIPCThread.SyncLog;
begin
  if Assigned(FOwner) and (FLogMessage <> '') then
    FOwner.HandleLog(FLogMessage, llInfo);
end;

procedure TWorkerIPCThread.SyncProgress;
begin
  if Assigned(FOwner) then
  begin
    FOwner.FTotalBytes := FTotal;
    FOwner.UpdateProgress(FProgress);
  end;
end;

procedure TWorkerIPCThread.DoCompleted;
begin
  if Assigned(FOwner) then
  begin
    FOwner.FOperationSuccess := FSuccess;
    FOwner.ThreadCompleted(FOwner);
  end;
end;

procedure TWorkerIPCThread.SendCancel;
begin
  // Terminate the thread to break out of SendFileData loop
  Terminate;
  
  // Send cancel signal to worker
  if Assigned(FPipe) and FPipe.Connected then
  begin
    try
      FPipe.SendMessage(ipcCancel, '');
    except
      // Ignore errors if pipe is broken
    end;
  end;
end;

procedure TWorkerIPCThread.SendFileData;
var
  FileStream: TFileStream;
  Buffer: array[0..4095] of Byte; // 4KB buffer to fit in pipe buffer
  BytesRead: Integer;
  TotalSize: Int64;
  TotalSent: Int64;
  DataStr: string;
  MsgType: TIPCMessageType;
  Data: string;
  ReadyReceived: Boolean;
begin
  try
    FLogMessage := 'Opening file: ' + FFilePath;
    Synchronize(SyncLog);

    if not EnsureNetworkShareAccess(FFilePath) then
    begin
      FLogMessage := 'Network folder access error: ' + FFilePath;
      Synchronize(SyncLog);
      Exit;
    end;
    FileStream := TFileStream.Create(FFilePath, fmOpenRead or fmShareDenyWrite);
    try
      TotalSize := FileStream.Size;
      TotalSent := 0;

      FLogMessage := 'File opened, size: ' + IntToStr(TotalSize) + ' bytes';
      Synchronize(SyncLog);
      
      // Wait for worker to send ready signal
      FLogMessage := 'Waiting for worker ready signal...';
      Synchronize(SyncLog);

      ReadyReceived := False;
      while not ReadyReceived and not Terminated do
      begin
        if FPipe.ReceiveMessage(MsgType, Data, 100) then
        begin
          case MsgType of
            ipcReady:
              begin
                ReadyReceived := True;
                FLogMessage := 'Worker is ready, starting transmission';
                Synchronize(SyncLog);
              end;
            ipcLog:
              begin
                FLogMessage := Data;
                Synchronize(SyncLog);
              end;
            ipcError:
              begin
                FLogMessage := 'ERROR from worker: ' + Data;
                Synchronize(SyncLog);
                Exit;
              end;
          end;
        end;
      end;

      if not ReadyReceived then
      begin
        FLogMessage := 'ERROR: Worker did not send ready signal';
        Synchronize(SyncLog);
        Exit;
      end;
      
      // Read any remaining messages from worker before we start sending
      while FPipe.ReceiveMessage(MsgType, Data, 0) do
      begin
        case MsgType of
          ipcLog:
            begin
              FLogMessage := Data;
              Synchronize(SyncLog);
            end;
          ipcError:
            begin
              FLogMessage := 'ERROR from worker: ' + Data;
              Synchronize(SyncLog);
              Exit;
            end;
        end;
      end;
      
      // Send total size as first message
      FLogMessage := 'Sending total size to worker...';
      Synchronize(SyncLog);

      if Terminated then
        Exit;

      if not FPipe.SendMessage(ipcData, IntToStr(TotalSize)) then
      begin
        FLogMessage := 'ERROR: Failed to send total size';
        Synchronize(SyncLog);
        Exit;
      end;

      FLogMessage := 'Total size sent, starting data transmission...';
      Synchronize(SyncLog);

      FLogMessage := 'Sending file data: ' + IntToStr(TotalSize) + ' bytes';
      Synchronize(SyncLog);
      
      // Send file in blocks
      while TotalSent < TotalSize do
      begin
        if Terminated then
        begin
          FLogMessage := 'ERROR: Terminated flag set during transmission at ' + IntToStr(TotalSent) + ' bytes';
          Synchronize(SyncLog);
          Break;
        end;
        
        // Check for incoming messages (errors) while sending
        while FPipe.ReceiveMessage(MsgType, Data, 0) do
        begin
          case MsgType of
            ipcLog:
              begin
                FLogMessage := Data;
                Synchronize(SyncLog);
              end;
            ipcError:
              begin
                FLogMessage := 'ERROR from worker: ' + Data;
                Synchronize(SyncLog);
                Exit;
              end;
            ipcCompleted:
              begin
                FLogMessage := 'Worker completed writing';
                Synchronize(SyncLog);
                Exit;
              end;
          end;
        end;

        BytesRead := FileStream.Read(Buffer, SizeOf(Buffer));
        if BytesRead <= 0 then
        begin
          FLogMessage := 'ERROR: FileStream.Read returned ' + IntToStr(BytesRead) + ' at position ' + IntToStr(TotalSent);
          Synchronize(SyncLog);
          Break;
        end;
        
        // Convert buffer to string for sending
        SetLength(DataStr, BytesRead);
        Move(Buffer[0], DataStr[1], BytesRead);

        if not FPipe.SendMessage(ipcData, DataStr) then
        begin
          FLogMessage := 'ERROR: Failed to send data block at ' + IntToStr(TotalSent) + ' bytes';
          Synchronize(SyncLog);
          Break;
        end;

        Inc(TotalSent, BytesRead);
        
        // Update progress based on sent data (every 256KB to avoid overhead)
        if (TotalSent mod 262144 = 0) or (TotalSent >= TotalSize) then
        begin
          FProgress := TotalSent;
          FTotal := TotalSize;
          Synchronize(SyncProgress);
        end;
      end;
      
      // Send completion message
      if TotalSent < TotalSize then
      begin
        FLogMessage := 'WARNING: Only sent ' + IntToStr(TotalSent) + ' of ' + IntToStr(TotalSize) + ' bytes';
        Synchronize(SyncLog);
      end
      else
      begin
        // Ensure progress shows 100%
        FProgress := TotalSize;
        FTotal := TotalSize;
        Synchronize(SyncProgress);
      end;

      if not FPipe.SendMessage(ipcCompleted, '') then
      begin
        FLogMessage := 'WARNING: Failed to send completion signal';
        Synchronize(SyncLog);
      end;

      FLogMessage := 'File data sent successfully (' + IntToStr(TotalSent) + ' bytes)';
      Synchronize(SyncLog);

    finally
      FileStream.Free;
    end;

  except
    on E: Exception do
    begin
      FLogMessage := 'ERROR sending file: ' + E.Message;
      Synchronize(SyncLog);
    end;
  end;
end;

procedure TWorkerIPCThread.ReceiveFileData;
var
  FileStream: TFileStream;
  MsgType: TIPCMessageType;
  Data: string;
  TotalSize: Int64;
  TotalReceived: Int64;
  SizeReceived: Boolean;
begin
  try
    FLogMessage := 'Creating file: ' + FFilePath;
    Synchronize(SyncLog);

    if not EnsureNetworkShareAccess(FFilePath) then
    begin
      FLogMessage := 'Network folder access error: ' + FFilePath;
      Synchronize(SyncLog);
      Exit;
    end;
    
    FileStream := TFileStream.Create(FFilePath, fmCreate);
    try
      TotalSize := 0;
      TotalReceived := 0;

      FLogMessage := 'File created, waiting for data from worker...';
      Synchronize(SyncLog);
      
      // Wait for worker to send ready signal
      SizeReceived := False;
      
      while (not SizeReceived or (TotalReceived < TotalSize)) and not Terminated do
      begin
        if FPipe.ReceiveMessage(MsgType, Data, 100) then
        begin
          case MsgType of
            ipcReady:
              begin
                FLogMessage := 'Worker is ready to send data';
                Synchronize(SyncLog);
              end;
              
            ipcLog:
              begin
                FLogMessage := Data;
                Synchronize(SyncLog);
              end;
              
            ipcData:
              begin
                if not SizeReceived then
                begin
                  // First data message contains total size
                  TotalSize := StrToInt64Def(Data, 0);
                  SizeReceived := True;
                  FLogMessage := 'Total size: ' + IntToStr(TotalSize) + ' bytes';
                  Synchronize(SyncLog);
                  FTotal := TotalSize;
                  FProgress := 0;
                  Synchronize(SyncProgress);
                end
                else
                begin
                  // Data block
                  if Length(Data) > 0 then
                  begin
                    FileStream.Write(Data[1], Length(Data));
                    Inc(TotalReceived, Length(Data));
                    FProgress := TotalReceived;
                    Synchronize(SyncProgress);
                  end;
                end;
              end;
              
            ipcError:
              begin
                FLogMessage := 'ERROR from worker: ' + Data;
                Synchronize(SyncLog);
                Exit;
              end;
              
            ipcCompleted:
              begin
                FLogMessage := 'Worker completed reading';
                Synchronize(SyncLog);
                Break;
              end;
          end;
        end;
      end;

      FLogMessage := 'File data received successfully (' + IntToStr(TotalReceived) + ' bytes)';
      Synchronize(SyncLog);

    finally
      FileStream.Free;
    end;

  except
    on E: Exception do
    begin
      FLogMessage := 'ERROR receiving file: ' + E.Message;
      Synchronize(SyncLog);
    end;
  end;
end;

procedure TWorkerIPCThread.Execute;
var
  MsgType: TIPCMessageType;
  Data: string;
  Parts: TStringList;
  WorkerRunning: Boolean;
  ExitCode: DWORD;
begin
  try
    // Connect to worker's pipe
    if not FPipe.Connect(10000) then
    begin
      FLogMessage := 'ERROR: Cannot connect to worker process';
      Synchronize(SyncLog);
      FSuccess := False;
      Synchronize(DoCompleted);
      Exit;
    end;

    FLogMessage := 'Connected to worker process';
    Synchronize(SyncLog);

    // If WRITE mode, send file data to worker
    if FIsWriteMode then
    begin
      SendFileData;
      FLogMessage := 'File transmission complete, waiting for worker response...';
      Synchronize(SyncLog);
    end
    else
    begin
      // READ mode - receive file data from worker
      ReceiveFileData;
      FLogMessage := 'File reception complete, waiting for worker confirmation...';
      Synchronize(SyncLog);
    end;

    WorkerRunning := True;
    Parts := TStringList.Create;
    try
      // Receive messages from worker
      FLogMessage := 'Entering message receive loop';
      Synchronize(SyncLog);
      while WorkerRunning and not Terminated do
      begin
        if FPipe.ReceiveMessage(MsgType, Data, 100) then
        begin
          FLogMessage := 'Received: ' + IntToStr(Ord(MsgType)) + ' (' + Data + ')';
          Synchronize(SyncLog);

          case MsgType of
            ipcLog:
              begin
                FLogMessage := Data;
                Synchronize(SyncLog);
              end;

            ipcProgress:
              begin
                Parts.Clear;
                Parts.Delimiter := '|';
                Parts.DelimitedText := Data;
                if Parts.Count >= 2 then
                begin
                  FProgress := StrToInt64Def(Parts[0], 0);
                  FTotal := StrToInt64Def(Parts[1], 0);
                  Synchronize(SyncProgress);
                end;
              end;

            ipcCompleted:
              begin
                FLogMessage := 'Operation completed successfully';
                Synchronize(SyncLog);
                FSuccess := True;
                WorkerRunning := False;
              end;

            ipcError:
              begin
                FLogMessage := 'ERROR: ' + Data;
                Synchronize(SyncLog);
                FSuccess := False;
                WorkerRunning := False;
              end;
          end;
        end;

        // Check if worker process is still running
        if GetExitCodeProcess(FWorkerProcess, ExitCode) then
        begin
          if ExitCode <> STILL_ACTIVE then
          begin
            WorkerRunning := False;
            if ExitCode <> 0 then
            begin
              FLogMessage := 'Worker process exited with code: ' + IntToStr(ExitCode);
              Synchronize(SyncLog);
              FSuccess := False;
            end;
          end;
        end;

        Sleep(50);
      end;
    finally
      Parts.Free;
    end;

  except
    on E: Exception do
    begin
      FLogMessage := 'ERROR: ' + E.Message;
      Synchronize(SyncLog);
      FSuccess := False;
    end;
  end;

  Synchronize(DoCompleted);
end;
{$ENDIF} // IMAGEWRITER_PRO

// Send command to persistent worker or service
function TMainForm.SendWorkerCommand(const Command: string): string;
{$IFDEF IMAGEWRITER_PRO}
var
  Response: string;
{$ENDIF}
begin
  Result := 'ERROR: Service unavailable';
  
  {$IFDEF IMAGEWRITER_PRO}
  // Try service first (preferred, no UAC)
  if Assigned(FServiceClient) and FServiceClient.Connected then
  begin
    if FServiceClient.SendCommand(Command, Response) then
    begin
      Result := Response;
      Exit;
    end;
    if FServiceClient.LastError <> '' then
      Result := 'ERROR: ' + FServiceClient.LastError
    else
      Result := 'ERROR: Service command failed';
    HandleLog('Service command failed: ' + FServiceClient.LastError, llDebug);
    Exit;
  end;
  {$ENDIF}
end;

// Connect to Windows Service (no UAC required)
function TMainForm.ConnectToService: Boolean;
{$IFDEF IMAGEWRITER_PRO}
var
  ConnectError: string;
begin
  Result := False;

  // Reuse existing live connection to avoid occupying the single pipe instance twice.
  // ConnectToService is called both at form creation (early check) and at operation
  // start. Without this guard, the second call creates a new TServiceClient and tries
  // to open the pipe that the first call already holds, getting ERROR_PIPE_BUSY.
  if Assigned(FServiceClient) and FServiceClient.Connected then
  begin
    if FServiceClient.Ping then
    begin
      GServiceWriteClient := FServiceClient;
      Result := True;
      Exit;
    end;
    // Connection is stale - drop it and reconnect below
    DisconnectFromService;
  end;

  // Step 1: Try to start the service if it's installed but not running
  HandleLog('Checking ImageWriter Pro Service...', llDebug);
  TServiceClient.StartServiceIfInstalled;

  // Step 2: Try to connect via Named Pipe (works both with SCM-registered service
  // and with /debug mode where service runs directly without SCM registration)
  HandleLog('Connecting to ImageWriter Pro Service...', llDebug);
  FServiceClient := TServiceClient.Create;
  try
    if FServiceClient.Connect then
    begin
      HandleLog('Connected to ImageWriter Pro Service', llInfo);
      // Set global reference for StreamingCopyToDevice to use
      GServiceWriteClient := FServiceClient;
      FServiceClient.OnProgress := HandleServiceProgress;
      Result := True;
    end
    else
    begin
      ConnectError := FServiceClient.LastError;
      if ConnectError = '' then
        ConnectError := 'pipe not available';
      HandleLog('Failed to connect to ImageWriter Pro Service: ' + ConnectError, llError);
      if Pos('protected installation path', LowerCase(ConnectError)) > 0 then
        HandleLog('Run the installed executable from %ProgramFiles%\ImageWriter\ImageWriterPro.exe.', llWarning);
      FreeAndNil(FServiceClient);
    end;
  except
    on E: Exception do
    begin
      HandleLog('Error connecting to service: ' + E.Message, llError);
      FreeAndNil(FServiceClient);
    end;
  end;
{$ELSE}
begin
{$ENDIF}
end;

// Disconnect from service
procedure TMainForm.DisconnectFromService;
{$IFDEF IMAGEWRITER_PRO}
begin
  if Assigned(FServiceClient) then
  begin
    FServiceClient.Disconnect;
    FreeAndNil(FServiceClient);
    HandleLog('Disconnected from ImageWriter Pro Service', llDebug);
  end;
  GServiceWriteClient := nil;
{$ELSE}
begin
{$ENDIF}
end;

procedure TMainForm.ButtonBenchmarkClick(Sender: TObject);
var
  devicePath: string;
  benchForm: TBenchmarkForm;
begin
  // Get selected device
  if ComboDevice.ItemIndex < 0 then
  begin
    MessageDlg('Please select a device first.', mtWarning, [mbOK], 0);
    Exit;
  end;
  
  devicePath := ComboDevice.Items[ComboDevice.ItemIndex];
  
  // Extract device path (remove description after " - ")
  if Pos(' - ', devicePath) > 0 then
    devicePath := Copy(devicePath, 1, Pos(' - ', devicePath) - 1);
  
  TLogUtils.Info(Format('MainForm: Opening benchmark dialog for device: %s', [devicePath]));
  
  try
    benchForm := TBenchmarkForm.Create(Self);
    try
      benchForm.Initialize(devicePath);
      benchForm.ShowModal;
    finally
      benchForm.Free;
    end;
  except
    on E: Exception do
    begin
      TLogUtils.Error('MainForm: Failed to open benchmark dialog: ' + E.Message);
      MessageDlg('Failed to open benchmark dialog: ' + E.Message, mtError, [mbOK], 0);
    end;
  end;
end;

procedure TMainForm.ButtonHealthReportClick(Sender: TObject);
begin
  ShowHealthReport;
end;

procedure TMainForm.ComboDeviceDrawItem(Control: TWinControl; Index: Integer; Rect: TRect; State: TOwnerDrawState);
var
  Canvas: TCanvas;
  DeviceText: string;
  DiskNumber: Integer;
  HealthStatus: TDeviceHealthStatus;
  StatusIcon: string;
  IconWidth: Integer;
  TextRect: TRect;
begin
  if Index < 0 then
    Exit;
    
  Canvas := TComboBox(Control).Canvas;
  DeviceText := TComboBox(Control).Items[Index];
  
  // Извлечь номер диска из текста
  DiskNumber := ExtractDiskNumberFromCombo(Index);
  HealthStatus := FHealthManager.GetStatus(DiskNumber);
  StatusIcon := TDeviceHealthManager.StatusIcon(HealthStatus);
  
  // Установить цвет фона
  if odSelected in State then
    Canvas.Brush.Color := clHighlight
  else
    Canvas.Brush.Color := TDeviceHealthManager.StatusColor(HealthStatus, FDarkMode);
    
  Canvas.FillRect(Rect);
  
  // Нарисовать иконку статуса
  IconWidth := Canvas.TextWidth(StatusIcon + ' ');
  if FDarkMode then
    Canvas.Font.Color := clWhite
  else
    Canvas.Font.Color := clBlack;
  Canvas.TextOut(Rect.Left + 2, Rect.Top + 2, StatusIcon);
  
  // Нарисовать текст устройства
  if odSelected in State then
    Canvas.Font.Color := clHighlightText
  else if FDarkMode then
    Canvas.Font.Color := clWhite
  else
    Canvas.Font.Color := clBlack;
    
  TextRect := Rect;
  TextRect.Left := TextRect.Left + IconWidth + 4;
  Canvas.TextOut(TextRect.Left, TextRect.Top + 2, DeviceText);
end;

procedure TMainForm.ComboDeviceMeasureItem(Control: TWinControl; Index: Integer; var Height: Integer);
begin
  Height := 20; // Высота строки с иконкой
end;

end.

