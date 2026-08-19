{******************************************************************************}
{                                                                              }
{  ImageWriter - Security Utilities                                           }
{                                                                              }
{  Creates application directories whose contents can only be modified by    }
{  SYSTEM and administrators. Regular users receive read/execute access.      }
{                                                                              }
{******************************************************************************}

unit SecurityUtils;

interface

uses
  Windows, SysUtils;

function GetProtectedInstallPath: string;
function GetProtectedDataPath: string;
function GetProtectedLibraryPath: string;
function EnsureProtectedDirectory(const DirectoryName: string): Boolean;

implementation

const
  SDDL_REVISION_1 = 1;
  DACL_SECURITY_INFORMATION_VALUE = $00000004;

function ConvertStringSecurityDescriptorToSecurityDescriptorW(
  StringSecurityDescriptor: PWideChar;
  StringSDRevision: DWORD;
  out SecurityDescriptor: PSECURITY_DESCRIPTOR;
  SecurityDescriptorSize: PDWORD
): BOOL; stdcall; external 'advapi32.dll';

function SetFileSecurityW(
  lpFileName: PWideChar;
  SecurityInformation: DWORD;
  pSecurityDescriptor: PSECURITY_DESCRIPTOR
): BOOL; stdcall; external 'advapi32.dll';

function LocalFree(hMem: HLOCAL): HLOCAL; stdcall; external 'kernel32.dll';

function GetProtectedInstallPath: string;
begin
  Result := GetEnvironmentVariable('ProgramFiles');
  if Result = '' then
    Result := 'C:\Program Files';
  Result := IncludeTrailingPathDelimiter(Result) + 'ImageWriter\';
end;

function GetProtectedLibraryPath: string;
begin
  Result := GetProtectedDataPath + 'Libraries\';
end;

function GetProtectedDataPath: string;
begin
  Result := GetEnvironmentVariable('ProgramData');
  if Result = '' then
    Result := 'C:\ProgramData';
  Result := IncludeTrailingPathDelimiter(Result) + 'ImageWriter\';
end;

function EnsureProtectedDirectory(const DirectoryName: string): Boolean;
const
  // Protected DACL: SYSTEM and Administrators may modify contents;
  // Built-in Users may only read, execute and traverse the directory.
  PROTECTED_DIRECTORY_SDDL =
    'D:P(A;OICI;FA;;;SY)(A;OICI;FA;;;BA)(A;OICI;GRGX;;;BU)';
var
  SecurityDescriptor: PSECURITY_DESCRIPTOR;
begin
  Result := False;

  if not DirectoryExists(DirectoryName) then
  begin
    if not ForceDirectories(DirectoryName) then
      Exit;
  end;

  SecurityDescriptor := nil;
  if not ConvertStringSecurityDescriptorToSecurityDescriptorW(
      PWideChar(WideString(PROTECTED_DIRECTORY_SDDL)), SDDL_REVISION_1,
      SecurityDescriptor, nil) then
    Exit;
  try
    Result := SetFileSecurityW(PWideChar(WideString(ExcludeTrailingPathDelimiter(DirectoryName))),
      DACL_SECURITY_INFORMATION_VALUE, SecurityDescriptor);
  finally
    LocalFree(HLOCAL(SecurityDescriptor));
  end;
end;

end.
