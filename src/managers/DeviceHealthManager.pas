{******************************************************************************}
{                                                                              }
{  ImageWriter - Device Health Manager Unit                                   }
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
{    Device health analysis: SMART diagnostics, partition validation,         }
{    health status tracking and trend analysis for up to 10 devices.          }
{                                                                              }
{******************************************************************************}

unit DeviceHealthManager;

interface

uses
  Windows, SysUtils, Classes, Graphics,
  DeviceManager, DeviceBenchmark, PartitionAnalyzer, FileOperations;

type
  THealthLogLevel = (hllDebug, hllInfo, hllWarning, hllError);
  /// <summary>
  /// Callback for routing health analysis log messages to the application log
  /// </summary>
  THealthLogCallback = procedure(S: string; Level: THealthLogLevel = hllInfo) of object;

  /// <summary>
  /// Overall health status of a device
  /// </summary>
  TDeviceHealthStatus = (dhsUnknown, dhsHealthy, dhsWarning, dhsCritical);

  /// <summary>
  /// Health information snapshot for a single device
  /// </summary>
  TDeviceHealthInfo = record
    Status: TDeviceHealthStatus;
    WarningCount: Integer;
    CriticalCount: Integer;
    LastCheckTime: TDateTime;
    SerialNumber: string;
    Model: string;
    ErrorMessage: string;
  end;

  /// <summary>
  /// Single SMART history entry for trend analysis
  /// </summary>
  TSMARTHealthHistory = record
    CheckTime: TDateTime;
    Temperature: Integer;
    ReallocatedSectors: Integer;
    PendingSectors: Integer;
    PowerOnHours: Int64;
  end;

  /// <summary>
  /// Result of device write-safety validation
  /// </summary>
  THealthValidationResult = (hvrAllow, hvrWarn, hvrBlock);

  /// <summary>
  /// Device health analysis manager.
  /// Tracks health status, SMART history and partition validation for up to 10 devices.
  /// Log output is routed via THealthLogCallback (matches PartitionAnalyzer pattern).
  /// </summary>
  TDeviceHealthManager = class
  private
    FHealthInfo: array[0..9] of TDeviceHealthInfo;
    FSMARTHistory: array[0..9, 0..99] of TSMARTHealthHistory;
    FOnLog: THealthLogCallback;
    procedure Log(const S: string; Level: THealthLogLevel = hllInfo);
    procedure SaveSMARTHistory(DiskNumber: Integer; const SMARTData: TSMARTData);
    function AnalyzeSMARTTrend(DiskNumber: Integer): string;
  public
    /// <summary>
    /// Create health manager. OnLog receives all diagnostic messages.
    /// </summary>
    constructor Create(OnLog: THealthLogCallback);

    /// <summary>
    /// Run full health analysis for a device: WMI fields, SMART attributes,
    /// partition table validation. Results are stored internally and logged via OnLog.
    /// </summary>
    /// <param name="DiskNumber">Physical disk index (0..9)</param>
    /// <param name="Info">WMI device info (model, serial, size, sector size)</param>
    /// <param name="SMARTAvailable">True if SMARTData contains valid data</param>
    /// <param name="SMARTData">SMART attributes and overall health string</param>
    /// <param name="ActualDiskSize">Physical size from IOCTL; 0 = fall back to Info.Size</param>
    /// <param name="ValidatePartitions">False when raw validation is delegated to a privileged service</param>
    procedure AnalyzeDiskHealth(DiskNumber: Integer; const Info: TFullDiskInfo;
      SMARTAvailable: Boolean; const SMARTData: TSMARTData; ActualDiskSize: Int64;
      ValidatePartitions: Boolean = True);

    /// <summary>
    /// Return current health status for a device (dhsUnknown if not yet analysed)
    /// </summary>
    function GetStatus(DiskNumber: Integer): TDeviceHealthStatus;

    /// <summary>
    /// Return a copy of the last stored TDeviceHealthInfo record for a device
    /// </summary>
    function GetHealthInfo(DiskNumber: Integer): TDeviceHealthInfo;

    /// <summary>
    /// Determine write-safety for a device.
    /// Returns hvrAllow/hvrWarn/hvrBlock and fills WarnCount/CritCount.
    /// </summary>
    function GetValidation(DiskNumber: Integer; out WarnCount, CritCount: Integer): THealthValidationResult;

    /// <summary>
    /// Build a human-readable health report string suitable for display
    /// </summary>
    /// <returns>Multi-line report text including status, counts and SMART trend</returns>
    function BuildHealthReport(DiskNumber: Integer): string;

    /// <summary>
    /// Return a short text icon for the given health status ([OK], [!], [X], [?])
    /// </summary>
    class function StatusIcon(Status: TDeviceHealthStatus): string;

    /// <summary>
    /// Return a background TColor for the given health status (green/orange/red/white)
    /// </summary>
    class function StatusColor(Status: TDeviceHealthStatus; Dark: Boolean = False): TColor;
  end;

implementation

{ TDeviceHealthManager }

constructor TDeviceHealthManager.Create(OnLog: THealthLogCallback);
var
  i: Integer;
begin
  inherited Create;
  FOnLog := OnLog;
  for i := 0 to 9 do
    FHealthInfo[i].Status := dhsUnknown;
end;

procedure TDeviceHealthManager.Log(const S: string; Level: THealthLogLevel = hllInfo);
begin
  if Assigned(FOnLog) then
    FOnLog(S, Level);
end;

procedure TDeviceHealthManager.SaveSMARTHistory(DiskNumber: Integer; const SMARTData: TSMARTData);
var
  i: Integer;
begin
  if (DiskNumber < 0) or (DiskNumber > 9) then
    Exit;

  // Shift existing entries
  for i := 99 downto 1 do
    FSMARTHistory[DiskNumber, i] := FSMARTHistory[DiskNumber, i - 1];

  // Store new entry
  FSMARTHistory[DiskNumber, 0].CheckTime := Now;
  FSMARTHistory[DiskNumber, 0].Temperature := SMARTData.Temperature;
  FSMARTHistory[DiskNumber, 0].PowerOnHours := SMARTData.PowerOnHours;
  FSMARTHistory[DiskNumber, 0].ReallocatedSectors := 0;
  FSMARTHistory[DiskNumber, 0].PendingSectors := 0;
  for i := 0 to 29 do
  begin
    if SMARTData.Attributes[i].ID = 5 then
      FSMARTHistory[DiskNumber, 0].ReallocatedSectors := SMARTData.Attributes[i].RawValue
    else if SMARTData.Attributes[i].ID = 197 then
      FSMARTHistory[DiskNumber, 0].PendingSectors := SMARTData.Attributes[i].RawValue;
  end;
end;

function TDeviceHealthManager.AnalyzeSMARTTrend(DiskNumber: Integer): string;
var
  i, validEntries: Integer;
  tempIncrease, sectorIncrease: Boolean;
  avgTemp, maxTemp: Integer;
  oldestTemp, newestTemp: Integer;
  oldestSectors, newestSectors: Integer;
begin
  Result := '';

  if (DiskNumber < 0) or (DiskNumber > 9) then
    Exit;

  // Count valid entries
  validEntries := 0;
  for i := 0 to 99 do
  begin
    if FSMARTHistory[DiskNumber, i].CheckTime > 0 then
      Inc(validEntries)
    else
      Break;
  end;

  if validEntries < 2 then
  begin
    Result := 'Insufficient history data (need at least 2 measurements)';
    Exit;
  end;

  // Temperature analysis
  avgTemp := 0;
  maxTemp := 0;
  for i := 0 to validEntries - 1 do
  begin
    avgTemp := avgTemp + FSMARTHistory[DiskNumber, i].Temperature;
    if FSMARTHistory[DiskNumber, i].Temperature > maxTemp then
      maxTemp := FSMARTHistory[DiskNumber, i].Temperature;
  end;
  avgTemp := avgTemp div validEntries;

  oldestTemp := FSMARTHistory[DiskNumber, validEntries - 1].Temperature;
  newestTemp := FSMARTHistory[DiskNumber, 0].Temperature;
  tempIncrease := (newestTemp - oldestTemp) > 5;

  // Sector analysis
  oldestSectors := FSMARTHistory[DiskNumber, validEntries - 1].ReallocatedSectors +
                   FSMARTHistory[DiskNumber, validEntries - 1].PendingSectors;
  newestSectors := FSMARTHistory[DiskNumber, 0].ReallocatedSectors +
                   FSMARTHistory[DiskNumber, 0].PendingSectors;
  sectorIncrease := newestSectors > oldestSectors;

  Result := Format('Trend Analysis (%d measurements):', [validEntries]) + #13#10;
  Result := Result + Format('  Temperature: Avg %d'#176'C, Max %d'#176'C', [avgTemp, maxTemp]);
  if tempIncrease then
    Result := Result + ' [!] Rising trend (+' + IntToStr(newestTemp - oldestTemp) + #176'C)';
  Result := Result + #13#10;

  Result := Result + Format('  Bad Sectors: %d currently', [newestSectors]);
  if sectorIncrease then
    Result := Result + ' [!] Degradation detected (+' + IntToStr(newestSectors - oldestSectors) + ' sectors)';
end;

procedure TDeviceHealthManager.AnalyzeDiskHealth(DiskNumber: Integer; const Info: TFullDiskInfo;
  SMARTAvailable: Boolean; const SMARTData: TSMARTData; ActualDiskSize: Int64;
  ValidatePartitions: Boolean = True);
var
  warningCount: Integer;
  criticalCount: Integer;
  i: Integer;
  attrValue: Integer;
  DevicePath: string;
  PartitionIssues: Boolean;
  Analyzer: TPartitionAnalyzer;
  PartErrorMsg: string;
  DiskSizeForValidation: Int64;
begin
  warningCount := 0;
  criticalCount := 0;
  PartitionIssues := False;

  Log('=== Device Health Analysis ===');

  // Check WMI parameters
  Log('Hardware Diagnostics:');

  if Info.Size = 0 then
  begin
    Log('  Capacity: 0 bytes [!] Device not recognized or access denied', hllError);
    Inc(criticalCount);
  end
  else if Info.Size < 1048576 then
  begin
    Log('  Capacity: ' + TFileOperations.BytesToHuman(Info.Size) + ' [!] Suspiciously small capacity', hllWarning);
    Inc(warningCount);
  end
  else
    Log('  Capacity: ' + TFileOperations.BytesToHuman(Info.Size) + ' [OK]');

  if Trim(Info.SerialNumber) = '' then
  begin
    Log('  Serial Number: (empty) [!] Possible counterfeit device', hllWarning);
    Inc(warningCount);
  end
  else
    Log('  Serial Number: ' + Info.SerialNumber + ' [OK]');

  if Info.BytesPerSector > 0 then
  begin
    if (Info.BytesPerSector <> 512) and (Info.BytesPerSector <> 4096) then
    begin
      Log('  Bytes per Sector: ' + IntToStr(Info.BytesPerSector) + ' [!] Non-standard sector size', hllWarning);
      Inc(warningCount);
    end
    else
      Log('  Bytes per Sector: ' + IntToStr(Info.BytesPerSector) + ' [OK]');
  end;

  if SMARTAvailable then
  begin
    Log('SMART Diagnostics:');

    if SMARTData.OverallHealth = 'Healthy' then
      Log('  Overall Health: ' + SMARTData.OverallHealth + ' [OK]')
    else if SMARTData.OverallHealth = 'WARNING' then
    begin
      Log('  Overall Health: ' + SMARTData.OverallHealth + ' [!] Device degradation detected', hllWarning);
      Inc(warningCount);
    end
    else if SMARTData.OverallHealth = 'CRITICAL' then
    begin
      Log('  Overall Health: ' + SMARTData.OverallHealth + ' [!] Critical condition - data loss risk!', hllError);
      Inc(criticalCount);
    end
    else
      Log('  Overall Health: ' + SMARTData.OverallHealth);

    if SMARTData.Temperature > 0 then
    begin
      if SMARTData.Temperature > 70 then
      begin
        Log('  Temperature: ' + IntToStr(SMARTData.Temperature) + #176'C [!] Overheating - critical!', hllError);
        Inc(criticalCount);
      end
      else if SMARTData.Temperature > 60 then
      begin
        Log('  Temperature: ' + IntToStr(SMARTData.Temperature) + #176'C [!] High temperature', hllWarning);
        Inc(warningCount);
      end
      else
        Log('  Temperature: ' + IntToStr(SMARTData.Temperature) + #176'C [OK]');
    end;

    Log('Critical SMART Attributes:');

    for i := 0 to 29 do
    begin
      if SMARTData.Attributes[i].ID > 0 then
      begin
        attrValue := SMARTData.Attributes[i].RawValue;
        case SMARTData.Attributes[i].ID of
          5: // Reallocated Sectors Count
            begin
              if attrValue > 0 then
              begin
                Log('  ID 5 (Reallocated Sectors): ' + IntToStr(attrValue) + ' [!] Bad blocks detected', hllWarning);
                Inc(warningCount);
              end
              else
                Log('  ID 5 (Reallocated Sectors): ' + IntToStr(attrValue) + ' [OK]');
            end;
          197: // Current Pending Sector Count
            begin
              if attrValue > 0 then
              begin
                Log('  ID 197 (Pending Sectors): ' + IntToStr(attrValue) + ' [!] CRITICAL - unstable sectors!', hllError);
                Inc(criticalCount);
              end
              else
                Log('  ID 197 (Pending Sectors): ' + IntToStr(attrValue) + ' [OK]');
            end;
          198: // Offline Uncorrectable
            begin
              if attrValue > 0 then
              begin
                Log('  ID 198 (Uncorrectable Sectors): ' + IntToStr(attrValue) + ' [!] CRITICAL - permanent damage!', hllError);
                Inc(criticalCount);
              end
              else
                Log('  ID 198 (Uncorrectable Sectors): ' + IntToStr(attrValue) + ' [OK]');
            end;
          187: // Reported Uncorrectable Errors
            begin
              if attrValue > 0 then
              begin
                Log('  ID 187 (Reported Errors): ' + IntToStr(attrValue) + ' [!] ECC errors detected', hllWarning);
                Inc(warningCount);
              end
              else
                Log('  ID 187 (Reported Errors): ' + IntToStr(attrValue) + ' [OK]');
            end;
        end;
      end;
    end;

    if SMARTData.PowerOnHours > 0 then
    begin
      if SMARTData.PowerOnHours > 20000 then
      begin
        Log('  Power-On Hours: ' + IntToStr(SMARTData.PowerOnHours) + ' [!] Old device - consider replacement', hllWarning);
        Inc(warningCount);
      end
      else
        Log('  Power-On Hours: ' + IntToStr(SMARTData.PowerOnHours) + ' [OK]');
    end;
  end
  else
    Log('SMART Diagnostics: Not available (may not be supported)');

  // Partition table validation
  Log('Partition Table Diagnostics:');
  if not ValidatePartitions then
    Log('  Partition Table: delegated to the privileged service')
  else if (DiskNumber >= 0) and (DiskNumber <= 9) then
  begin
    DevicePath := '\\.\PhysicalDrive' + IntToStr(DiskNumber);
    DiskSizeForValidation := ActualDiskSize;
    if DiskSizeForValidation = 0 then
      DiskSizeForValidation := Info.Size;

    Analyzer := TPartitionAnalyzer.Create(nil);
    try
      if not Analyzer.ValidatePartitionTable(DevicePath, DiskSizeForValidation, PartErrorMsg) then
      begin
        Log('  Partition Table: [!] ' + PartErrorMsg, hllWarning);
        // Treat as warning: the write operation will overwrite the partition table anyway
        Inc(warningCount);
        PartitionIssues := True;
      end
      else
        Log('  Partition Table: [OK] Valid');
    finally
      Analyzer.Free;
    end;
  end
  else
    Log('  Partition Table: Unable to validate (device path unknown)', hllWarning);

  Log('');
  Log('Health Summary:');

  if (criticalCount = 0) and (warningCount = 0) then
    Log('  Status: [OK] Device appears healthy')
  else if criticalCount > 0 then
    Log('  Status: [X] CRITICAL - ' + IntToStr(criticalCount) + ' critical issue(s), ' + IntToStr(warningCount) + ' warning(s)', hllError)
  else
    Log('  Status: [!] WARNING - ' + IntToStr(warningCount) + ' issue(s) detected', hllWarning);

  if criticalCount > 0 then
    Log('  Recommendation: Do NOT use this device for important data!', hllError)
  else if warningCount > 0 then
    Log('  Recommendation: Use with caution, monitor device health', hllWarning)
  else if PartitionIssues then
    Log('  Recommendation: Partition table is corrupted - reformat the device', hllError);

  Log('=================================' + #13#10);

  // Store health status for this device
  if (DiskNumber >= 0) and (DiskNumber <= 9) then
  begin
    FHealthInfo[DiskNumber].Status := dhsUnknown;
    if criticalCount > 0 then
      FHealthInfo[DiskNumber].Status := dhsCritical
    else if warningCount > 0 then
      FHealthInfo[DiskNumber].Status := dhsWarning
    else if (criticalCount = 0) and (warningCount = 0) and not PartitionIssues then
      FHealthInfo[DiskNumber].Status := dhsHealthy;

    FHealthInfo[DiskNumber].WarningCount := warningCount;
    FHealthInfo[DiskNumber].CriticalCount := criticalCount;
    FHealthInfo[DiskNumber].LastCheckTime := Now;
    FHealthInfo[DiskNumber].SerialNumber := Info.SerialNumber;
    FHealthInfo[DiskNumber].Model := Info.Model;
    if PartitionIssues then
      FHealthInfo[DiskNumber].ErrorMessage := PartErrorMsg
    else
      FHealthInfo[DiskNumber].ErrorMessage := '';

    if SMARTAvailable then
      SaveSMARTHistory(DiskNumber, SMARTData);
  end;
end;

function TDeviceHealthManager.GetStatus(DiskNumber: Integer): TDeviceHealthStatus;
begin
  Result := dhsUnknown;
  if (DiskNumber >= 0) and (DiskNumber <= 9) then
    Result := FHealthInfo[DiskNumber].Status;
end;

function TDeviceHealthManager.GetHealthInfo(DiskNumber: Integer): TDeviceHealthInfo;
begin
  FillChar(Result, SizeOf(Result), 0);
  Result.Status := dhsUnknown;
  if (DiskNumber >= 0) and (DiskNumber <= 9) then
    Result := FHealthInfo[DiskNumber];
end;

function TDeviceHealthManager.GetValidation(DiskNumber: Integer; out WarnCount, CritCount: Integer): THealthValidationResult;
begin
  WarnCount := 0;
  CritCount := 0;
  Result := hvrAllow;
  if (DiskNumber >= 0) and (DiskNumber <= 9) then
  begin
    WarnCount := FHealthInfo[DiskNumber].WarningCount;
    CritCount := FHealthInfo[DiskNumber].CriticalCount;
    case FHealthInfo[DiskNumber].Status of
      dhsCritical: Result := hvrBlock;
      dhsWarning:  Result := hvrWarn;
    else
      Result := hvrAllow;
    end;
  end;
end;

function TDeviceHealthManager.BuildHealthReport(DiskNumber: Integer): string;
var
  Lines: TStringList;
  Trend: string;
begin
  if (DiskNumber < 0) or (DiskNumber > 9) then
  begin
    Result := 'No device selected.';
    Exit;
  end;

  Lines := TStringList.Create;
  try
    Lines.Add('=== Device Health Report ===');
    Lines.Add('');
    Lines.Add('Device: ' + FHealthInfo[DiskNumber].Model);
    Lines.Add('Serial: ' + FHealthInfo[DiskNumber].SerialNumber);
    Lines.Add('Status: ' + StatusIcon(FHealthInfo[DiskNumber].Status));
    Lines.Add('Last Check: ' + DateTimeToStr(FHealthInfo[DiskNumber].LastCheckTime));
    Lines.Add('');
    Lines.Add('Issues Found:');
    Lines.Add('  Warnings: ' + IntToStr(FHealthInfo[DiskNumber].WarningCount));
    Lines.Add('  Critical: ' + IntToStr(FHealthInfo[DiskNumber].CriticalCount));

    if FHealthInfo[DiskNumber].ErrorMessage <> '' then
    begin
      Lines.Add('');
      Lines.Add('Error: ' + FHealthInfo[DiskNumber].ErrorMessage);
    end;

    Trend := AnalyzeSMARTTrend(DiskNumber);
    if Trend <> '' then
    begin
      Lines.Add('');
      Lines.Add(Trend);
    end;

    Lines.Add('');
    Lines.Add('================================');

    Result := Lines.Text;
  finally
    Lines.Free;
  end;
end;

class function TDeviceHealthManager.StatusIcon(Status: TDeviceHealthStatus): string;
begin
  case Status of
    dhsHealthy:  Result := '[OK]';
    dhsWarning:  Result := '[!] ';
    dhsCritical: Result := '[X] ';
  else
    Result := '[?] ';
  end;
end;

class function TDeviceHealthManager.StatusColor(Status: TDeviceHealthStatus; Dark: Boolean = False): TColor;
begin
  if Dark then
    case Status of
      dhsHealthy:  Result := RGB(20, 70, 20);    // Dark green
      dhsWarning:  Result := RGB(80, 50, 10);    // Dark amber
      dhsCritical: Result := RGB(80, 20, 20);    // Dark red
    else
      Result := RGB(30, 30, 30);                 // Dark background
    end
  else
    case Status of
      dhsHealthy:  Result := RGB(200, 255, 200); // Light green
      dhsWarning:  Result := RGB(255, 220, 180); // Light orange
      dhsCritical: Result := RGB(255, 200, 200); // Light red
    else
      Result := clWhite;
    end;
end;

end.
