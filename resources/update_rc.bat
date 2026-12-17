@echo off
setlocal

rem Script to regenerate resources.rc and resources_pro.rc in the current resources folder.
rem Run from resources directory or via full path.

set "RES_DIR=%~dp0"
set "ICON=icon.ico"
set "MANIFEST1=ImageWriter.exe.manifest"
set "MANIFEST2=ImageWriterPro.exe.manifest"
set "ZLIB=zlib1.dll"
set "BZIP2=libbz2.dll"
set "LZMA=liblzma.dll"

if not exist "%RES_DIR%%ICON%" (
  echo ERROR: icon file not found: %ICON%
  exit /b 1
)
if not exist "%RES_DIR%%MANIFEST1%" (
  echo ERROR: manifest file not found: %MANIFEST1%
  exit /b 1
)
if not exist "%RES_DIR%%MANIFEST2%" (
  echo ERROR: manifest file not found: %MANIFEST2%
  exit /b 1
)

for %%F in (%ZLIB% %BZIP2% %LZMA%) do (
  if not exist "%RES_DIR%%%F" (
    echo ERROR: compression library not found: %%F
    exit /b 1
  )
)

rem ImageWriter is a Win32 application. Fail before resource generation when
rem an x64 or otherwise invalid PE library is supplied (IMAGE_FILE_MACHINE_I386
rem is 0x014c). This prevents a valid-looking build that fails with Win32 error 193.
set "IMAGEWRITER_RES_DIR=%RES_DIR%"
powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
  "$failed = $false; foreach ($name in @($env:ZLIB, $env:BZIP2, $env:LZMA)) { $path = Join-Path $env:IMAGEWRITER_RES_DIR $name; $bytes = [IO.File]::ReadAllBytes($path); if ($bytes.Length -lt 64 -or $bytes[0] -ne 0x4d -or $bytes[1] -ne 0x5a) { Write-Error ($name + ' is not a valid PE DLL'); $failed = $true; continue }; $pe = [BitConverter]::ToInt32($bytes, 0x3c); if ($pe -lt 0 -or $pe + 6 -gt $bytes.Length -or [BitConverter]::ToUInt32($bytes, $pe) -ne 0x00004550 -or [BitConverter]::ToUInt16($bytes, $pe + 4) -ne 0x014c) { Write-Error ($name + ' must be an x86 DLL'); $failed = $true } }; if ($failed) { exit 1 }"
set "IMAGEWRITER_RES_DIR="
if errorlevel 1 exit /b 1

echo Regenerating %RES_DIR%resources.rc
> "%RES_DIR%resources.rc" (
  echo // ImageWriter Resources
  echo.
  echo // Application icon
  echo MAINICON ICON "%ICON%"
  echo.
  echo // Manifest for Windows Vista+ compatibility
  echo 1 24 "%MANIFEST1%"
  echo.
  echo // Embedded compression libraries
  echo ZLIB1DLL RCDATA "%ZLIB%"
  echo LIBBZ2DLL RCDATA "%BZIP2%"
  echo LIBLZMADLL RCDATA "%LZMA%"
  echo.
  echo // Version information
  echo 1 VERSIONINFO
  echo FILEVERSION 2,4,0,0
  echo PRODUCTVERSION 2,4,0,0
  echo FILEFLAGSMASK 0x3fL
  echo FILEFLAGS 0x0L
  echo FILEOS 0x40004L
  echo FILETYPE 0x1L
  echo FILESUBTYPE 0x0L
  echo BEGIN
  echo     BLOCK "StringFileInfo"
  echo     BEGIN
  echo         BLOCK "040904b0"
  echo         BEGIN
  echo             VALUE "CompanyName", "ImageWriter Project"
  echo             VALUE "FileDescription", "ImageWriter - Disk Image Writer/Reader"
  echo             VALUE "FileVersion", "2.4.0.0"
  echo             VALUE "InternalName", "ImageWriter"
  echo             VALUE "LegalCopyright", "GPL v2 License"
  echo             VALUE "OriginalFilename", "ImageWriter.exe"
  echo             VALUE "ProductName", "ImageWriter"
  echo             VALUE "ProductVersion", "2.4.0.0"
  echo             VALUE "Comments", "Write disk images to USB drives and SD cards. Supports ZIP/GZIP streaming compression."
  echo         END
  echo     END
  echo     BLOCK "VarFileInfo"
  echo     BEGIN
  echo         VALUE "Translation", 0x409, 1200
  echo     END
  echo END
)

echo Regenerating %RES_DIR%resources_pro.rc
> "%RES_DIR%resources_pro.rc" (
  echo // ImageWriterPro Resources
  echo.
  echo // Application icon
  echo MAINICON ICON "%ICON%"
  echo.
  echo // Manifest for Windows Vista+ compatibility ^(asInvoker - no admin required^)
  echo 1 24 "%MANIFEST2%"
  echo.
  echo // Embedded compression libraries
  echo ZLIB1DLL RCDATA "%ZLIB%"
  echo LIBBZ2DLL RCDATA "%BZIP2%"
  echo LIBLZMADLL RCDATA "%LZMA%"
  echo.
  echo // Version information
  echo 1 VERSIONINFO
  echo FILEVERSION 2,4,0,0
  echo PRODUCTVERSION 2,4,0,0
  echo FILEFLAGSMASK 0x3fL
  echo FILEFLAGS 0x0L
  echo FILEOS 0x40004L
  echo FILETYPE 0x1L
  echo FILESUBTYPE 0x0L
  echo BEGIN
  echo     BLOCK "StringFileInfo"
  echo     BEGIN
  echo         BLOCK "040904b0"
  echo         BEGIN
  echo             VALUE "CompanyName", "ImageWriter Project"
  echo             VALUE "FileDescription", "ImageWriterPro - Disk Image Writer/Reader with UAC Support"
  echo             VALUE "FileVersion", "2.4.0.0"
  echo             VALUE "InternalName", "ImageWriterPro"
  echo             VALUE "LegalCopyright", "GPL v2 License"
  echo             VALUE "OriginalFilename", "ImageWriterPro.exe"
  echo             VALUE "ProductName", "ImageWriterPro"
  echo             VALUE "ProductVersion", "2.4.0.0"
  echo             VALUE "Comments", "Write disk images to USB drives and SD cards. Supports network drives, ZIP/GZIP streaming compression, privilege separation."
  echo         END
  echo     END
  echo     BLOCK "VarFileInfo"
  echo     BEGIN
  echo         VALUE "Translation", 0x409, 1200
  echo     END
  echo END
)

rem The Delphi projects include the binary .res files directly. Rebuilding only
rem the Pascal units leaves an old version resource in the executable, so always
rem compile the regenerated RC files as part of this script.
rem
rem BRCC32 cannot process the project's 256px PNG icon and exits with
rem "Allocate failed". CGRC delegates to the Windows SDK RC.EXE, which supports
rem modern alpha-channel icons and produces a Delphi-compatible .res file.
set "CGRC="
for %%F in (cgrc.exe) do set "CGRC=%%~$PATH:F"
if not defined CGRC if defined BDS if exist "%BDS%\bin\cgrc.exe" set "CGRC=%BDS%\bin\cgrc.exe"
if not defined CGRC if exist "%ProgramFiles(x86)%\Embarcadero\Studio\23.0\bin\cgrc.exe" set "CGRC=%ProgramFiles(x86)%\Embarcadero\Studio\23.0\bin\cgrc.exe"
if not defined CGRC for /f "tokens=2,*" %%A in ('reg query "HKLM\SOFTWARE\WOW6432Node\Embarcadero\BDS\23.0" /v RootDir 2^>nul ^| find "RootDir"') do if exist "%%B\bin\cgrc.exe" set "CGRC=%%B\bin\cgrc.exe"
if not defined CGRC for /f "tokens=2,*" %%A in ('reg query "HKLM\SOFTWARE\Embarcadero\BDS\23.0" /v RootDir 2^>nul ^| find "RootDir"') do if exist "%%B\bin\cgrc.exe" set "CGRC=%%B\bin\cgrc.exe"
if not defined CGRC (
  echo ERROR: Delphi CGRC.EXE was not found.
  echo Install the Windows SDK Resource Compiler in RAD Studio, or add ^<Delphi^>\bin to PATH.
  exit /b 1
)
echo Using resource compiler: "%CGRC%"

pushd "%RES_DIR%"
"%CGRC%" resources.rc
if errorlevel 1 (
  popd
  echo ERROR: Failed to compile resources.rc with the Windows SDK resource compiler.
  exit /b 1
)
"%CGRC%" resources_pro.rc
if errorlevel 1 (
  popd
  echo ERROR: Failed to compile resources_pro.rc with the Windows SDK resource compiler.
  exit /b 1
)
popd

echo RC and RES files regenerated successfully.
endlocal
