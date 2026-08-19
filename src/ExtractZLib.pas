{******************************************************************************}
{                                                                              }
{  ImageWriter - Compression Libraries Extraction Unit                        }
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
{    Handles extraction of embedded compression DLLs from resources.          }
{    Supports zlib1.dll, libbz2.dll, and liblzma.dll extraction.              }
{    Provides unified path management for all extracted DLL files.            }
{                                                                              }
{******************************************************************************}

unit ExtractZLib;

interface

/// <summary>
/// Get directory path where extracted DLLs are stored
/// </summary>
/// <returns>Protected path under %ProgramData%\ImageWriter\Libraries\</returns>
function GetLibraryPath: string;

/// <summary>
/// Backward compatibility alias for GetLibraryPath
/// </summary>
function GetZLibPath: string;

/// <summary>
/// Extract zlib1.dll from embedded resources
/// </summary>
procedure ExtractZLibDLL;

/// <summary>
/// Extract libbz2.dll from embedded resources
/// </summary>
procedure ExtractBZip2DLL;

/// <summary>
/// Extract liblzma.dll from embedded resources
/// </summary>
procedure ExtractLzmaDLL;

/// <summary>
/// Extract all compression libraries from resources
/// </summary>
procedure ExtractAllCompressionDLLs;

implementation

uses
  Windows, SysUtils, Classes, SecurityUtils;

procedure ExtractDLLFromResource(const ResourceName, FileName: string); forward;

function GetLibraryPath: string;
begin
  Result := GetProtectedLibraryPath;
end;

function GetZLibPath: string;
begin
  // Backward compatibility - old function name
  Result := GetLibraryPath;
end;

procedure ExtractDLLFromResource(const ResourceName, FileName: string);
var
  ResStream: TResourceStream;
  DirPath: string;
  FullPath: string;
  TempPath: string;
begin
  DirPath := GetLibraryPath;
  if not EnsureProtectedDirectory(GetProtectedDataPath) or
    not EnsureProtectedDirectory(DirPath) then
    raise Exception.Create('Cannot secure compression library directory: ' + DirPath);

  FullPath := DirPath + FileName;
  TempPath := FullPath + '.tmp.' + IntToStr(GetCurrentProcessId);

  try
    ResStream := TResourceStream.Create(HInstance, ResourceName, RT_RCDATA);
    try
      ResStream.SaveToFile(TempPath);
    finally
      ResStream.Free;
    end;
    if not MoveFileEx(PChar(TempPath), PChar(FullPath),
      MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH) then
      raise Exception.Create('Cannot install compression library ' + FileName + ': ' +
        SysErrorMessage(GetLastError));
  finally
    if FileExists(TempPath) then
      DeleteFile(TempPath);
  end;
end;

procedure ExtractZLibDLL;
begin
  ExtractDLLFromResource('ZLIB1DLL', 'zlib1.dll');
end;

procedure ExtractBZip2DLL;
begin
  ExtractDLLFromResource('LIBBZ2DLL', 'libbz2.dll');
end;

procedure ExtractLzmaDLL;
begin
  ExtractDLLFromResource('LIBLZMADLL', 'liblzma.dll');
end;

procedure ExtractAllCompressionDLLs;
begin
  ExtractZLibDLL;
  ExtractBZip2DLL;
  ExtractLzmaDLL;
end;

end.
