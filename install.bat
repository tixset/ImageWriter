@echo off
setlocal EnableExtensions DisableDelayedExpansion

title ImageWriter Pro Setup

set "SOURCE_DIR=%~dp0"
set "SOURCE_GUI=%SOURCE_DIR%ImageWriterPro.exe"
set "SOURCE_SERVICE=%SOURCE_DIR%ImageWriterSvc.exe"

if not exist "%SOURCE_GUI%" (
    echo [ERROR] ImageWriterPro.exe was not found next to install.bat.
    echo Expected: "%SOURCE_GUI%"
    goto :failure
)

if not exist "%SOURCE_SERVICE%" (
    echo [ERROR] ImageWriterSvc.exe was not found next to install.bat.
    echo Expected: "%SOURCE_SERVICE%"
    goto :failure
)

rem The protected installation and Windows service require elevation.
fltmc.exe >nul 2>&1
if not errorlevel 1 goto :elevated

echo Requesting administrator privileges...

rem Elevated processes frequently cannot see drive letters mapped by the
rem non-elevated user. Stage the three setup files locally before requesting
rem UAC so installation also works when launched from W:, another mapped drive,
rem or a UNC share.
set "SETUP_STAGE=%TEMP%\ImageWriterSetup_%RANDOM%_%RANDOM%"
mkdir "%SETUP_STAGE%" >nul 2>&1
if errorlevel 1 (
    echo [ERROR] Could not create the local setup staging directory.
    goto :failure
)

copy /y "%~f0" "%SETUP_STAGE%\install.bat" >nul
if errorlevel 1 goto :stage_failure
copy /y "%SOURCE_GUI%" "%SETUP_STAGE%\ImageWriterPro.exe" >nul
if errorlevel 1 goto :stage_failure
copy /y "%SOURCE_SERVICE%" "%SETUP_STAGE%\ImageWriterSvc.exe" >nul
if errorlevel 1 goto :stage_failure

set "IMAGEWRITER_INSTALL_SCRIPT=%SETUP_STAGE%\install.bat"
set "IMAGEWRITER_SETUP_CHILD=1"
powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
    "try { $process = Start-Process -FilePath $env:IMAGEWRITER_INSTALL_SCRIPT -Verb RunAs -Wait -PassThru -ErrorAction Stop; exit $process.ExitCode } catch { Write-Error $_.Exception.Message; exit 1 }"
set "ELEVATION_RESULT=%ERRORLEVEL%"
set "IMAGEWRITER_INSTALL_SCRIPT="
set "IMAGEWRITER_SETUP_CHILD="
rmdir /s /q "%SETUP_STAGE%" >nul 2>&1
set "SETUP_STAGE="
if not "%ELEVATION_RESULT%"=="0" (
    echo [ERROR] Installation was cancelled or the elevated installer failed with exit code %ELEVATION_RESULT%.
    goto :failure
)

rem Create a shortcut in the interactive user's real Desktop known folder.
rem This covers OneDrive/folder redirection and environments that do not merge
rem the Public Desktop into the user's Explorer view.
set "USER_SHORTCUT_TARGET=%ProgramFiles%\ImageWriter\ImageWriterPro.exe"
if defined ProgramFiles(x86) set "USER_SHORTCUT_TARGET=%ProgramFiles(x86)%\ImageWriter\ImageWriterPro.exe"
set "IMAGEWRITER_USER_SHORTCUT_TARGET=%USER_SHORTCUT_TARGET%"
powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
    "$desktop = [Environment]::GetFolderPath('Desktop'); if ([string]::IsNullOrWhiteSpace($desktop)) { exit 1 }; $path = Join-Path $desktop 'ImageWriter Pro.lnk'; $shell = New-Object -ComObject WScript.Shell; $link = $shell.CreateShortcut($path); $link.TargetPath = $env:IMAGEWRITER_USER_SHORTCUT_TARGET; $link.WorkingDirectory = Split-Path $env:IMAGEWRITER_USER_SHORTCUT_TARGET; $link.IconLocation = $env:IMAGEWRITER_USER_SHORTCUT_TARGET + ',0'; $link.Description = 'ImageWriter Pro'; $link.Save(); Write-Host ('[OK] Current-user Desktop shortcut: ' + $path)"
set "USER_SHORTCUT_RESULT=%ERRORLEVEL%"
set "IMAGEWRITER_USER_SHORTCUT_TARGET="
if not "%USER_SHORTCUT_RESULT%"=="0" (
    echo [ERROR] ImageWriter Pro is installed, but the current-user Desktop shortcut could not be created.
    goto :failure
)

echo.
echo [OK] ImageWriter Pro setup completed successfully.
if /I not "%IMAGEWRITER_NO_PAUSE%"=="1" pause
exit /b 0

:stage_failure
echo [ERROR] Could not copy the setup files to the local staging directory.
rmdir /s /q "%SETUP_STAGE%" >nul 2>&1
set "SETUP_STAGE="
goto :failure

:elevated

rem ImageWriterPro is Win32, so on 64-bit Windows its protected path is
rem Program Files (x86). On 32-bit Windows Program Files is used instead.
set "INSTALL_ROOT=%ProgramFiles%"
if defined ProgramFiles(x86) set "INSTALL_ROOT=%ProgramFiles(x86)%"
set "INSTALL_DIR=%INSTALL_ROOT%\ImageWriter"
set "INSTALLED_GUI=%INSTALL_DIR%\ImageWriterPro.exe"
set "INSTALLED_SERVICE=%INSTALL_DIR%\ImageWriterSvc.exe"

echo.
echo Installing ImageWriter Pro to:
echo   "%INSTALL_DIR%"
echo.

rem The application installer safely stops an existing service, creates and
rem protects the destination, atomically copies both executables, installs the
rem embedded compression libraries, registers the service, and starts it.
pushd "%SOURCE_DIR%" >nul
"%SOURCE_GUI%" --install
set "INSTALL_RESULT=%ERRORLEVEL%"
popd >nul

if not "%INSTALL_RESULT%"=="0" (
    echo [ERROR] ImageWriterPro.exe --install returned exit code %INSTALL_RESULT%.
    goto :failure
)

if not exist "%INSTALLED_GUI%" (
    echo [ERROR] The installed GUI was not found at "%INSTALLED_GUI%".
    goto :failure
)

if not exist "%INSTALLED_SERVICE%" (
    echo [ERROR] The installed service was not found at "%INSTALLED_SERVICE%".
    goto :failure
)

fc.exe /b "%SOURCE_GUI%" "%INSTALLED_GUI%" >nul
if errorlevel 1 (
    echo [ERROR] The installed GUI does not match the supplied ImageWriterPro.exe.
    goto :failure
)

fc.exe /b "%SOURCE_SERVICE%" "%INSTALLED_SERVICE%" >nul
if errorlevel 1 (
    echo [ERROR] The installed service does not match the supplied ImageWriterSvc.exe.
    goto :failure
)

powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
    "$service = Get-Service -Name 'ImageWriterProSvc' -ErrorAction SilentlyContinue; if ($null -eq $service -or $service.Status -ne 'Running') { exit 1 }"
if errorlevel 1 (
    echo [ERROR] ImageWriterProSvc is not installed or is not running.
    echo Check the preceding installer message and Windows Event Viewer.
    goto :failure
)

powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
    "$service = Get-CimInstance Win32_Service -Filter 'Name=''ShellHWDetection''' -ErrorAction SilentlyContinue; if ($null -ne $service -and ($service.StartMode -ne 'Disabled' -or $service.State -ne 'Stopped')) { exit 1 }"
if errorlevel 1 (
    echo [ERROR] ShellHWDetection is not both disabled and stopped.
    goto :failure
)

set "START_MENU_DIR=%ProgramData%\Microsoft\Windows\Start Menu\Programs\ImageWriter"
set "START_MENU_LINK=%START_MENU_DIR%\ImageWriter Pro.lnk"
set "DESKTOP_LINK=%PUBLIC%\Desktop\ImageWriter Pro.lnk"

if not exist "%START_MENU_DIR%" mkdir "%START_MENU_DIR%"
if errorlevel 1 (
    echo [ERROR] Could not create the Start Menu folder.
    goto :failure
)

set "IMAGEWRITER_SHORTCUT_TARGET=%INSTALLED_GUI%"
set "IMAGEWRITER_SHORTCUT_WORKDIR=%INSTALL_DIR%"
set "IMAGEWRITER_START_MENU_LINK=%START_MENU_LINK%"
set "IMAGEWRITER_DESKTOP_LINK=%DESKTOP_LINK%"

powershell.exe -NoLogo -NoProfile -ExecutionPolicy Bypass -Command ^
    "$shell = New-Object -ComObject WScript.Shell; $paths = @($env:IMAGEWRITER_START_MENU_LINK, $env:IMAGEWRITER_DESKTOP_LINK); $desktop = [Environment]::GetFolderPath('Desktop'); if (-not [string]::IsNullOrWhiteSpace($desktop)) { $paths += Join-Path $desktop 'ImageWriter Pro.lnk' }; foreach ($path in ($paths | Select-Object -Unique)) { $link = $shell.CreateShortcut($path); $link.TargetPath = $env:IMAGEWRITER_SHORTCUT_TARGET; $link.WorkingDirectory = $env:IMAGEWRITER_SHORTCUT_WORKDIR; $link.IconLocation = $env:IMAGEWRITER_SHORTCUT_TARGET + ',0'; $link.Description = 'ImageWriter Pro'; $link.Save() }"
if errorlevel 1 (
    echo [ERROR] The application was installed, but one or more shortcuts could not be created.
    goto :failure
)

set "IMAGEWRITER_SHORTCUT_TARGET="
set "IMAGEWRITER_SHORTCUT_WORKDIR="
set "IMAGEWRITER_START_MENU_LINK="
set "IMAGEWRITER_DESKTOP_LINK="

echo.
echo [OK] ImageWriter Pro was installed successfully.
echo [OK] Service: ImageWriterProSvc ^(running^)
echo [OK] Windows service: ShellHWDetection ^(disabled and stopped^)
echo [OK] Start Menu shortcut: "%START_MENU_LINK%"
echo [OK] All-users Desktop shortcut: "%DESKTOP_LINK%"
echo.
echo Always start ImageWriter Pro from the installed shortcut or:
echo   "%INSTALLED_GUI%"
echo.
if not "%IMAGEWRITER_SETUP_CHILD%"=="1" if /I not "%IMAGEWRITER_NO_PAUSE%"=="1" pause
exit /b 0

:failure
echo.
echo Installation did not complete successfully.
if /I not "%IMAGEWRITER_NO_PAUSE%"=="1" pause
exit /b 1
