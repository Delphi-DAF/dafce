@echo off
setlocal enableextensions enabledelayedexpansion

set SELF_NAME=%~n0
set SELF_VS=5.3.0

:: Análisis de argumentos
:: ARG_PLATFORM only comes from --platform:; it is not inherited from the caller's environment
set "ARG_PLATFORM="
for %%A in (%*) do (
  set "arg=%%~A"
  set "firstChar=!arg:~0,1!"
  rem Primer argumento sin "-" se interpreta como el comando
  if not defined CMD (
    if not "!firstChar!"=="-" (
      set "CMD=!arg!"
    )
  ) 
  rem Argumento tipo --key=value
  if "!arg:~0,2!"=="--" (
    set "kvpair=!arg:~2!"
    for /f "tokens=1,* delims=:" %%K in ("!kvpair!") do (
      if "%%L"=="" (
        set "ARG_%%K=true"
      ) else (
        set "ARG_%%K=%%L"
      )
    )
  )
)
if not defined CMD set "CMD=start"
:: .env and project.cmd are loaded later and may define CMD or ARG_PLATFORM: they are kept here
:: under their own names and restored from this copy, not from the first positional parameter,
:: which in "BDS --64" is the option and not the command
set "_BDS_CMD=%CMD%"
set "_BDS_ARG_PLATFORM=%ARG_PLATFORM%"

set "PRJ_ROOT_KEY=USR_PRJ"
:: Current dir without trailing backslash
set WORK_DIR=%~dp0
IF %WORK_DIR:~-1%==\ SET WORK_DIR=%WORK_DIR:~0,-1%


:: default PRJ vars
set "PRJ_DIR=%WORK_DIR%"
set "PRJ_VENDOR_DIR=%PRJ_DIR%\vendor"
set "PRJ_OUT_DIR=%PRJ_DIR%\out"

:: load .env if present (KEY=VALUE lines; # comments and blank lines are ignored)
if exist "%WORK_DIR%\.env" (
  for /f "usebackq tokens=1,* delims== eol=#" %%K in ("%WORK_DIR%\.env") do (
    if not "%%K"=="" if not "%%L"=="" set "%%K=%%L"
  )
)
set "CMD=%_BDS_CMD%"

if /i (%CMD%)==(help)  goto :HELP
if /i (%CMD%)==(init)  goto :INIT

:: Default PRJ_BUILD_FILE: buscar primer .groupproj/.dproj (puede ser sobrescrito por project.cmd o --path:)
for /R "%PRJ_DIR%" %%F in (*.groupproj) do (
  set "PRJ_BUILD_FILE=%%F"
  goto :found_prj
)
for /R "%PRJ_DIR%" %%F in (*.dproj) do (
  set "PRJ_BUILD_FILE=%%F"
  goto :found_prj
)
:found_prj

:: load project specific settings so we can override defaults
if exist "%WORK_DIR%\project.cmd" (call "%WORK_DIR%\project.cmd" :on_init)

:: then the machine's, which override the project's
if exist "%WORK_DIR%\%COMPUTERNAME%.project.cmd" (call "%WORK_DIR%\%COMPUTERNAME%.project.cmd" :on_init)

:: the registry key is composed after both on_init, so the PRJ_ROOT_KEY they set applies;
:: the folder's whole name, so dafce-2.0.0 and dafce-2.0.1 do not share a key
for %%i IN ("%PRJ_DIR%") DO set "PRJ_NAME=%%~nxi"
set "PRJ_REG_KEY=%PRJ_ROOT_KEY%\%PRJ_NAME%"

:: Normalizar: --project: es alias de --path: (compatibilidad hacia atras)
if not defined ARG_path (
  if defined ARG_PROJECT set "ARG_path=!ARG_PROJECT!"
)

:: --path: tiene prioridad final (excepto para exec)
if defined ARG_path (
  if /i not "!CMD!"=="exec" (
    set "PRJ_BUILD_FILE=!ARG_path!"
    if not exist "!PRJ_BUILD_FILE!" set "PRJ_BUILD_FILE=%PRJ_DIR%\!ARG_path!"
  )
)

:: add the vendor packages to the path, so the IDE finds them: bin for the 32-bit IDE, bin64 for
:: the 64-bit one, because a package has the same file name on both platforms
if (%ARG_64%)==(true) (
  set "PATH=%PATH%;%PRJ_VENDOR_DIR%\bin64"
) else (
  set "PATH=%PATH%;%PRJ_VENDOR_DIR%\bin"
)

:: create output dir
mkdir "%PRJ_OUT_DIR%" 2>nul

if (%PRJ_IDE%)==() goto :ERR_PRJ_IDE_NOT_DEFINED
:: select ide version from PRJ_IDE: remove last digit & remove D prefix
SET IDE_VER=%PRJ_IDE:~0,-1%
SET IDE_VER=%IDE_VER:~1%

:: find delphi registry key
set "delphi_reg="
if %IDE_VER% LEQ 7 (
  set "delphi_brand=Borland"
  set "delphi_brand_base=Delphi"
) else (
  if !IDE_VER! LEQ 14 (
    set /A IDE_VER-=6
    set "delphi_brand=Borland"
    set "delphi_brand_base=BDS"
  ) else (
    set "delphi_brand=Embarcadero"
    set "delphi_brand_base=BDS"
    if !IDE_VER! LEQ 19 (
      set /A IDE_VER-=7
    ) else (
      if !IDE_VER! LEQ 29 (
        set /A IDE_VER-=6
      )
    )
  )
)
SET "IDE_VER=%IDE_VER%.0"
set "BDS_APP_REG_KEY=App"
if (%ARG_64%)==(true) (
echo Using 64-bit IDE
set "BDS_APP_REG_KEY=App x64"
)


if (%delphi_brand%)==() goto :ERR_IDE_VS_NOT_FOUND
set "delphi_reg=HKCU\Software\%delphi_brand%\%delphi_brand_base%\!IDE_VER!"
:: Get BDS root path & BDS app from Windows Registry
for /f "skip=2 tokens=2,*" %%a in ('reg query "%delphi_reg%" /v "RootDir" 2^>nul') do set "BDS=%%~b"

if (%ARG_64%)==(true) (
  for /f "skip=2 tokens=3,*" %%a in ('reg query "%delphi_reg%" /v "%BDS_APP_REG_KEY%" 2^>nul') do set "BDSApp=%%~b"
) else (
  for /f "skip=2 tokens=2,*" %%a in ('reg query "%delphi_reg%" /v "%BDS_APP_REG_KEY%" 2^>nul') do set "BDSApp=%%~b"
)
set BDS=!BDS:~0,-1!

if ("%BDSApp%")==("") goto :ERR_IDE_VS_NOT_FOUND
set "delphi_reg=HKCU\Software\%delphi_brand%\%PRJ_REG_KEY%\!IDE_VER!"
:: --64 selects the 64-bit IDE and its rsvars64; the platform to build is resolved below
if (%ARG_64%)==(true) (
  set "BDSbin=%BDS%\bin64"
  set "rsvars=%BDS%\bin64\rsvars64"
) else (
  set "BDSbin=%BDS%\bin"
  set "rsvars=%BDS%\bin\\rsvars"
)
:: turbo builds with the 64-bit tools even when the 64-bit IDE is not installed
if /i "%_BDS_CMD%"=="turbo" if exist "%BDS%\bin64\rsvars64.bat" set "rsvars=%BDS%\bin64\rsvars64"
:: Platform: --platform: > PRJ_PLATFORM (project.cmd or .env) > with --64, Win64x, or Win64 if the
:: project does not declare Win64x > Win32. turbo only takes Win64x and ignores PRJ_PLATFORM.
:: An ARG_PLATFORM= line in .env or in project.cmd does not count: the command line's is restored.
set "ARG_PLATFORM=%_BDS_ARG_PLATFORM%"
if not defined ARG_PLATFORM if /i "%_BDS_CMD%"=="turbo" set "ARG_PLATFORM=Win64x"
if not defined ARG_PLATFORM set "ARG_PLATFORM=%PRJ_PLATFORM%"
if not defined ARG_PLATFORM if "%ARG_64%"=="true" call :DECLARED_PLATFORM
if not defined ARG_PLATFORM if "%ARG_64%"=="true" set "ARG_PLATFORM=Win64"
if not defined ARG_PLATFORM set "ARG_PLATFORM=Win32"
if /i "%ARG_PLATFORM%"=="Win32"  set "ARG_PLATFORM=Win32"  & goto :platform_ok
if /i "%ARG_PLATFORM%"=="Win64"  set "ARG_PLATFORM=Win64"  & goto :platform_ok
if /i "%ARG_PLATFORM%"=="Win64x" set "ARG_PLATFORM=Win64x" & goto :platform_ok
goto :ERR_PLATFORM
:platform_ok
:: clear aux variables
set "delphi_brand="
set "delphi_brand_base="
set "BDS_APP_REG_KEY="

:: set IDE DefaultProjectsDirectory 
reg add "%delphi_reg%\Globals" /v "DefaultProjectsDirectory" /t REG_SZ /d "%PRJ_DIR%" /f >nul

call "%rsvars%" > nul
call "%WORK_DIR%\project.cmd" :on_start
set "CMD=%_BDS_CMD%"

:: Where the project compiles to, below PRJ_OUT_DIR: exec puts its bin on the PATH and autobuild
:: measures its lib. It belongs to the project's option set, so project.cmd declares it:
::   platform-config  out\<Platform>\<Config>\{bin,lib}   (default)
::   platform         out\<Platform>\{bin,lib}
if not defined PRJ_OUT_LAYOUT set "PRJ_OUT_LAYOUT=platform-config"
if /i "%PRJ_OUT_LAYOUT%"=="platform-config" goto :layout_ok
if /i "%PRJ_OUT_LAYOUT%"=="platform" goto :layout_ok
goto :ERR_OUT_LAYOUT
:layout_ok
call :BANNER

:: select command
rem The exit code of the selected command is this script's exit code. Swallowing it
rem here made every build look successful to any caller, whatever msbuild said.
call :%CMD% %*
exit /B !ERRORLEVEL!
goto :eof

:: Error handling. Both exit with 2, as a missing RAD Studio bin does in MAKE, BUILD
:: and CLEAN: nothing was built, which is a different failure from msbuild's 1.
:ERR_PRJ_IDE_NOT_DEFINED
echo ERROR: PRJ_IDE is not defined - nothing was built
echo project.cmd sets it in its :on_init; "%SELF_NAME% init" creates a default project.cmd.
call :LIST_INSTALLED
exit /B 2

:ERR_IDE_VS_NOT_FOUND
echo ERROR: RAD Studio !IDE_VER! [PRJ_IDE=%PRJ_IDE%] is not installed - nothing was built
call :LIST_INSTALLED
exit /B 2

:ERR_PLATFORM
echo ERROR: invalid platform [%ARG_PLATFORM%] - nothing was built
echo Use --platform: or PRJ_PLATFORM with Win32, Win64 or Win64x.
exit /B 2

:ERR_OUT_LAYOUT
echo ERROR: invalid PRJ_OUT_LAYOUT [%PRJ_OUT_LAYOUT%] - nothing was built
echo project.cmd sets it to platform-config ^(default^) or platform.
exit /B 2

:: Win64x if the project declares it, C++Builder or Delphi; in a group, all of its projects have to,
:: so that they all go to the same platform. Otherwise it leaves ARG_PLATFORM undefined.
:DECLARED_PLATFORM
if not defined PRJ_BUILD_FILE exit /B 0
if not exist "%PRJ_BUILD_FILE%" exit /B 0
set "_projects="
set "_without="
for %%f in ("%PRJ_BUILD_FILE%") do (
  if /i "%%~xf"==".groupproj" (
    for /f tokens^=2^ delims^=^" %%p in ('findstr /i /c:"<Projects Include=" "%%~ff"') do (
      set "_projects=1"
      findstr /i /c:"<Platform value=\"Win64x\">True" "%%~dpf%%p" >nul 2>&1 || set "_without=1"
    )
  ) else (
    set "_projects=1"
    findstr /i /c:"<Platform value=\"Win64x\">True" "%%~ff" >nul || set "_without=1"
  )
)
if defined _projects if not defined _without set "ARG_PLATFORM=Win64x"
exit /B 0

:: The project's bin or lib output for a platform and a configuration, as PRJ_OUT_LAYOUT
:: declares it. Usage: call :OUT_DIR <var> <platform> <config> <bin|lib>
:OUT_DIR
if /i "%PRJ_OUT_LAYOUT%"=="platform" (
  set "%~1=%PRJ_OUT_DIR%\%~2\%~4"
) else (
  set "%~1=%PRJ_OUT_DIR%\%~2\%~3\%~4"
)
exit /B 0

:: The installed RAD Studio versions, each with the PRJ_IDE that selects it, and the two
:: ways of selecting one. The mapping is the inverse of the one that turns PRJ_IDE into
:: a registry key above.
:LIST_INSTALLED
echo.
set "_found="
set "_example=D370"
for /f "tokens=*" %%k in ('reg query "HKCU\Software\Embarcadero\BDS" 2^>nul') do (
  reg query "%%k" /v App >nul 2>&1 && (
    for /f "tokens=1 delims=." %%n in ("%%~nxk") do set /a "_n=%%n"
    if !_n! LEQ 12 (set /a "_d=_n+7") else if !_n! LEQ 23 (set /a "_d=_n+6") else (set /a "_d=_n")
    if not defined _found echo Installed RAD Studio versions:
    set "_found=1"
    set "_example=D!_d!0"
    echo   PRJ_IDE=D!_d!0   RAD Studio %%~nxk
  )
)
if not defined _found echo No RAD Studio version is installed for this user [HKCU\Software\Embarcadero\BDS].
echo.
echo To select one without editing project.cmd, either:
echo   - create %COMPUTERNAME%.project.cmd next to project.cmd, with the line  set "PRJ_IDE=!_example!"
echo   - or run  set "PRJ_IDE=!_example!"  on its own line before %SELF_NAME% or buildall
exit /B 0

:CREATE_PROJECT_CMD
echo Creating default project.cmd file...
(
echo goto %%1
echo.
echo :: Called early to set PRJ_IDE and basic variables
echo :on_init
echo :: mandatory project vars
echo set "PRJ_IDE=D370"
echo.
echo :: custom project vars
echo :: optional: set "PRJ_PLATFORM=Win64"       [Win32, Win64 or Win64x; see help build]
echo :: optional: set "PRJ_OUT_LAYOUT=platform"  [platform-config by default]
echo :: optional: set "PRJ_TURBO_FILE=my.turbo.proj"  [the only *.turbo.proj of the folder by default]

echo goto :eof
echo.
echo :: Called after IDE detection to set final variables
echo :on_start
echo :: here you can assume BDS defaultvariables like BDS_INCLUDE are available
echo goto :eof
) > "%WORK_DIR%\project.cmd"
echo Default project.cmd created. You may need to edit PRJ_IDE for your RAD Studio version.
goto :eof

:: Available commands
::-------------------------------

:: Show version banner
:BANNER
echo %SELF_NAME% v%SELF_VS% - Project build and management tool for Embarcadero RAD Studio
echo -- (c) j.cangas@pm.me ^| Use %SELF_NAME% help to see available commands --
exit /B 0

:: to inspect command line arguments
:DEBUG
echo Command:
echo %CMD%
echo Args:
SET ARG_
exit /B 0

::help>>
:: HELP: Show this help
::       Usage: help [COMMAND]
::help<<
:HELP
call :BANNER
echo.
echo ======= Help =======
if "%~2"=="" (
echo Syntax: %SELF_NAME% [command] [--key:value] [--flag]
echo        %SELF_NAME% help [COMMAND]
echo.
echo CONFIGURATION:
echo This script requires a project.cmd file with project-specific settings. See INIT command to create a default one.
echo Optional machine-specific overrides can be placed in "%%COMPUTERNAME%%.project.cmd"
echo.
echo COMMANDS:
)
set "inHelp="
if "%~2"=="" (set "showBlock=yes") else (set "showBlock=")
for /f "usebackq delims=" %%i in (`findstr /r /c:"^::help>>" /c:"^::help<<" /c:"^::" "%~f0"`) do (
    set "line=%%i"
    if "!line!"=="::help>>" (
        set "inHelp=yes"
        if not "%~2"=="" set "showBlock="
    ) else if "!line!"=="::help<<" (
        if not "%~2"=="" if defined showBlock goto :help_done
        set "inHelp="
        if defined showBlock echo.
    ) else if defined inHelp (
        if "!line:~0,2!"=="::" (
            set "helpText=!line:~3!"
            if not "%~2"=="" (
                for /f "tokens=1 delims=:" %%c in ("!helpText!") do (
                    if /i "%%c"=="%~2" set "showBlock=yes"
                )
            )
            if defined showBlock echo !helpText!
        )
    )
)
:help_done
if "%~2"=="" (
echo EXAMPLES:
echo   %SELF_NAME% build --config:Release
echo   %SELF_NAME% build --platform:Win64 --config:Release
echo   %SELF_NAME% make --64 --platform:Win64x --path:MyGroup.groupproj
echo   %SELF_NAME% clean --config:Debug
echo   %SELF_NAME% exec --path:out\Win64\Debug\bin\MyApp.exe
echo   %SELF_NAME% help init
)
echo ---------------------------
goto :eof

::help>>
:: INIT: Create a default project.cmd file
::help<<
:INIT

if exist "%WORK_DIR%\project.cmd" (
    echo project.cmd already exists. Use --force to overwrite.
    if not "%ARG_FORCE%"=="true" goto :eof
)
echo in iinit
call :CREATE_PROJECT_CMD
echo.
echo project.cmd created successfully.
echo Edit the PRJ_IDE variable to match your RAD Studio version.
goto :eof

::help>>
:: INSPECT: Show project and BDS variables
::help<<
:INSPECT
echo.
echo    project variables
echo ---------------------------
set PRJ_
echo.
echo    BDS variables
echo ---------------------------
SET BDS
echo delphi_reg=%delphi_reg%
echo.
echo    resolved arguments
echo ---------------------------
SET ARG_
exit /B 0

:: Create installer using Inno Setup
::help>>
:: INNO: Create installer using Inno Setup
::help<<
:INNO
iscc /Qp .\AppSetup.iss /DBuildConfig=Release
exit /B 0

::help>>
:: CLEAN: Clean build artifacts
::       --path: <file>    Project file to clean (.cbproj or .groupproj)
::       --config: [Debug]|Release
::       --platform: Win32|Win64|Win64x  (default: PRJ_PLATFORM, else Win32; with
::                             --64, Win64x, or Win64 if the project does not have it)
::       --64: Use the 64-bit IDE and rsvars64
::       --output: <path>  Set output directory
::       --verbose: <level> MSBuild verbosity: quiet|minimal|normal|detailed|diagnostic (default: quiet)
::help<<
:CLEAN
if (%ARG_CONFIG%)==() (
  set "ARG_CONFIG=Debug"
) 

if (%ARG_OUTPUT%) neq () (
  set "PRJ_OUT_DIR=%ARG_OUTPUT%"
)
set "MSB_VERBOSITY=quiet"
if defined ARG_verbose set "MSB_VERBOSITY=%ARG_verbose%"
rem msbuild is the only thing that knows whether this worked, so its exit code is
rem passed through. A missing toolchain builds nothing at all, which is a distinct
rem failure from a build that ran and failed, and neither of them is success.
if not exist "%BDSbin%" (
  rem !BDSbin! and not %BDSbin%: the path holds "Program Files (x86)", whose closing
  rem paren would end this if-block at parse time.
  echo ERROR: RAD Studio bin not found [!BDSbin!] - nothing was built
  exit /B 2
)
call "%rsvars%" > nul
call msbuild "%PRJ_BUILD_FILE%" /t:Clean /verbosity:%MSB_VERBOSITY% /p:Platform=%ARG_PLATFORM% /p:Config=%ARG_CONFIG% /m:1
set "_bds_rc=!ERRORLEVEL!"
if !_bds_rc!==0 (echo Clean succeeded: %ARG_PLATFORM% %ARG_CONFIG%) else (echo Clean FAILED: %ARG_PLATFORM% %ARG_CONFIG% ^(msbuild rc=!_bds_rc!^))
exit /B !_bds_rc!

::help>>
:: MAKE: Build project using MSBuild (incremental)
::       --path: <file>    Project file to build (.cbproj or .groupproj)
::       --config: [Debug]|Release
::       --platform: Win32|Win64|Win64x  (default: PRJ_PLATFORM, else Win32; with
::                             --64, Win64x, or Win64 if the project does not have it)
::       --64: Use the 64-bit IDE and rsvars64
::       --output: <path>  Set output directory
::       --verbose: <level> MSBuild verbosity: quiet|minimal|normal|detailed|diagnostic (default: quiet)
::help<<
:MAKE
if (%ARG_CONFIG%)==() (
  set "ARG_CONFIG=Debug"
) 

if (%ARG_OUTPUT%) neq () (
  set "PRJ_OUT_DIR=%ARG_OUTPUT%"
)
set "MSB_VERBOSITY=quiet"
if defined ARG_verbose set "MSB_VERBOSITY=%ARG_verbose%"
rem msbuild is the only thing that knows whether this worked, so its exit code is
rem passed through. A missing toolchain builds nothing at all, which is a distinct
rem failure from a build that ran and failed, and neither of them is success.
if not exist "%BDSbin%" (
  rem !BDSbin! and not %BDSbin%: the path holds "Program Files (x86)", whose closing
  rem paren would end this if-block at parse time.
  echo ERROR: RAD Studio bin not found [!BDSbin!] - nothing was built
  exit /B 2
)
call "%rsvars%" > nul
call msbuild "%PRJ_BUILD_FILE%" /t:make /verbosity:%MSB_VERBOSITY% /p:Platform=%ARG_PLATFORM% /p:Config=%ARG_CONFIG% /m:1
set "_bds_rc=!ERRORLEVEL!"
if !_bds_rc!==0 (echo Make succeeded: %ARG_PLATFORM% %ARG_CONFIG%) else (echo Make FAILED: %ARG_PLATFORM% %ARG_CONFIG% ^(msbuild rc=!_bds_rc!^))
exit /B !_bds_rc!
  
::help>>
:: BUILD: Build project with full rebuild
::        --path: <file>    Project file to build (.cbproj or .groupproj)
::        --config: [Debug]|Release
::        --platform: Win32|Win64|Win64x  (default: PRJ_PLATFORM, else Win32; with
::                             --64, Win64x, or Win64 if the project does not have it)
::        --64: Use the 64-bit IDE and rsvars64
::        --output: <path>  Set output directory
::        --verbose: <level> MSBuild verbosity: quiet|minimal|normal|detailed|diagnostic (default: quiet)
::help<<
:BUILD
if (%ARG_CONFIG%)==() (
  set "ARG_CONFIG=Debug"
) 

if (%ARG_OUTPUT%) neq () (
  set "PRJ_OUT_DIR=%ARG_OUTPUT%"
)
set "MSB_VERBOSITY=quiet"
if defined ARG_verbose set "MSB_VERBOSITY=%ARG_verbose%"
rem msbuild is the only thing that knows whether this worked, so its exit code is
rem passed through. A missing toolchain builds nothing at all, which is a distinct
rem failure from a build that ran and failed, and neither of them is success.
if not exist "%BDSbin%" (
  rem !BDSbin! and not %BDSbin%: the path holds "Program Files (x86)", whose closing
  rem paren would end this if-block at parse time.
  echo ERROR: RAD Studio bin not found [!BDSbin!] - nothing was built
  exit /B 2
)
call "%rsvars%" > nul
call msbuild "%PRJ_BUILD_FILE%" /t:Build /verbosity:%MSB_VERBOSITY% /p:Platform=%ARG_PLATFORM% /p:Config=%ARG_CONFIG% /m:1
set "_bds_rc=!ERRORLEVEL!"
if !_bds_rc!==0 (echo Build succeeded: %ARG_PLATFORM% %ARG_CONFIG%) else (echo Build FAILED: %ARG_PLATFORM% %ARG_CONFIG% ^(msbuild rc=!_bds_rc!^))
exit /B !_bds_rc!

::help>>
:: TURBO: Fast build of all the C++Builder projects of the repository
::        One shared precompiled header, sources compiled in groups and all projects at once.
::        Incremental by default: only rebuilds what changed. It needs a *.turbo.proj file in the
::        root folder, which --init creates; see bds.turbo.targets for what it can define.
::        It always builds Win64x with the 64-bit tools: neither --platform: nor --64 is needed.
::       --init                Create the .turbo.proj file and a draft of the precompiled header,
::                             from every .groupproj or only from the one of --path:
::       --list                Show the projects and their link order, without building
::       --path: <project>     Build only this project: its name or its .cbproj file. The projects it
::                             uses must be already built
::       --rebuild             Rebuild from scratch
::       --config: [Debug]|Release
::       --output: <path>      Set output directory (default: with PRJ_OUT_LAYOUT=platform, Release goes to
::                             out\Release, so that it does not overwrite Debug)
::       --jobs: <n>           Projects compiled at once, two compilers each (default: processors / 2)
::       --verbose: <level>    MSBuild verbosity: quiet|minimal|normal|detailed|diagnostic (default: quiet)
::help<<
:TURBO
if not defined ARG_CONFIG set "ARG_CONFIG=Debug"
if not exist "%BDSbin%" (
  echo ERROR: RAD Studio bin not found [!BDSbin!] - nothing was built
  exit /B 2
)
set "TurboOnly="
if defined ARG_path for %%f in ("%ARG_path%") do if "%%~xf"=="" (set "TurboOnly=%ARG_path%") else set "TurboOnly=%PRJ_BUILD_FILE%"
if /i "%ARG_INIT%"=="true" (
  call msbuild "%WORK_DIR%\bds.turbo.targets" /t:Init /nologo /verbosity:minimal
  exit /B !ERRORLEVEL!
)
if not defined PRJ_TURBO_FILE for %%f in ("%PRJ_DIR%\*.turbo.proj") do (
  if defined PRJ_TURBO_FILE (
    echo ERROR: there are several *.turbo.proj files; set PRJ_TURBO_FILE in project.cmd - nothing was built
    exit /B 2
  )
  set "PRJ_TURBO_FILE=%%~f"
)
if not defined PRJ_TURBO_FILE (
  echo ERROR: there is no *.turbo.proj file in %PRJ_DIR% - nothing was built
  echo Create it with: %SELF_NAME% turbo --init
  exit /B 2
)
set "_turbo_file=%PRJ_TURBO_FILE%"
if not exist "!_turbo_file!" set "_turbo_file=%PRJ_DIR%\%PRJ_TURBO_FILE%"
if not exist "!_turbo_file!" (
  echo ERROR: PRJ_TURBO_FILE not found [!PRJ_TURBO_FILE!] - nothing was built
  exit /B 2
)
if /i "%PRJ_OUT_LAYOUT%"=="platform" if /i "%ARG_CONFIG%"=="Release" set "PRJ_OUT_DIR=%PRJ_OUT_DIR%\Release"
if defined ARG_OUTPUT for %%i in ("%ARG_OUTPUT%") do set "PRJ_OUT_DIR=%%~fi"
if not defined ARG_JOBS set /a "ARG_JOBS=(NUMBER_OF_PROCESSORS + 1) / 2"
set "MSB_VERBOSITY=quiet"
if defined ARG_verbose set "MSB_VERBOSITY=%ARG_verbose%"
set "_turbo_target=Make"
if /i "%ARG_REBUILD%"=="true" set "_turbo_target=Build"
if /i "%ARG_LIST%"=="true" (
  call msbuild "!_turbo_file!" /t:List /nologo /verbosity:minimal /p:Platform=%ARG_PLATFORM%
  exit /B !ERRORLEVEL!
)
mkdir "%PRJ_OUT_DIR%" 2>nul
set "TurboErrors=%PRJ_OUT_DIR%\turbo.errors.log"
call msbuild "!_turbo_file!" /t:%_turbo_target% /m:%ARG_JOBS% /nodeReuse:false /nologo /verbosity:%MSB_VERBOSITY% /p:Platform=%ARG_PLATFORM% /p:Config=%ARG_CONFIG% "/flp:LogFile=%TurboErrors%;ErrorsOnly;Encoding=UTF-8"
set "_bds_rc=!ERRORLEVEL!"
if not !_bds_rc!==0 call msbuild "!_turbo_file!" /t:Explain /nologo /verbosity:minimal /p:Platform=%ARG_PLATFORM% /p:Config=%ARG_CONFIG%
if !_bds_rc!==0 (echo Turbo succeeded: %ARG_PLATFORM% %ARG_CONFIG%) else (echo Turbo FAILED: %ARG_PLATFORM% %ARG_CONFIG% ^(msbuild rc=!_bds_rc!^))
exit /B !_bds_rc!

::help>>
:: EXEC: Execute an .exe or .bat with the full project environment active
::       (rsvars, project.cmd :on_start and .env already loaded)
::       --path: <file>  path to .exe or .bat to execute (relative to project root or absolute)
::       --config: [Debug]|Release  the project bin put on the PATH, as PRJ_OUT_LAYOUT declares it
::       --output: <path>  Set output directory
::help<<
:EXEC
if not defined ARG_path (
  echo ERROR: --path: argument is required
  echo Usage: %SELF_NAME% exec --path:^<file^>
  exit /B 1
)
if defined ARG_OUTPUT for %%i in ("%ARG_OUTPUT%") do set "PRJ_OUT_DIR=%%~fi"
set "_exec_target=%ARG_path%"
if not exist "!_exec_target!" set "_exec_target=%PRJ_DIR%\!ARG_path!"
if not exist "!_exec_target!" (
  echo ERROR: File not found: %ARG_path%
  exit /B 1
)
:: auto-detect platform from path (Win64x/Win64/Win32); otherwise, the resolved platform
set "_exec_platform=%ARG_PLATFORM%"
echo !_exec_target! | findstr /i "\\Win64x\\" >nul && set "_exec_platform=Win64x"
echo !_exec_target! | findstr /i "\\Win64\\" >nul && set "_exec_platform=Win64"
echo !_exec_target! | findstr /i "\\Win32\\" >nul && set "_exec_platform=Win32"
:: add project bin output to PATH so runtime DLLs/BPLs are found
if (%ARG_CONFIG%)==() set "ARG_CONFIG=Debug"
call :OUT_DIR _exec_bin %_exec_platform% %ARG_CONFIG% bin
set "PATH=%_exec_bin%;%PATH%"
set "_exec_platform="
set "_exec_bin="
call "!_exec_target!"
exit /B %ERRORLEVEL%

::help>>
:: START: Start RAD Studio IDE and load default project
::help<<
:START
start "BDS" "%BDSApp%" -idecaption="%PRJ_NAME%" -r"%PRJ_REG_KEY%" "%PRJ_BUILD_FILE%" 
exit /B 0

::help>>
:: AUTOBUILD: Build all projects in a .groupproj sequentially with ICE-retry logic
::            For each project: runs a full Build to regenerate PCH, then retries
::            with incremental Make if an Internal Compiler Error (ICE) is detected.
::            Stops immediately if a real (non-ICE) compile error is found.
::       --path:     <file>    .groupproj file to process (required)
::       --config:   [Debug]|Release
::       --platform: Win32|Win64|Win64x (default: PRJ_PLATFORM, else Win32; with
::                             --64, Win64x, or Win64 if the project does not have it)
::       --64:                 Use the 64-bit IDE and rsvars64
::       --jobs:     [1]|N     MSBuild parallelism (default 1, recommended to avoid ICE)
::       --maxretry: [15]      Max make retries per project on ICE
::       --step:     [1]       Start from this step number (skip earlier projects)
::       --verbose:  [minimal] MSBuild verbosity: quiet|minimal|normal|detailed|diagnostic
::       --dryrun:             Print what would be done without invoking MSBuild
::       --makeonly:           Skip initial Build, run only Make (noop if already up-to-date)
::help<<
:AUTOBUILD
if (%ARG_CONFIG%)==() set "ARG_CONFIG=Debug"
set "MSB_VERBOSITY=minimal"
if defined ARG_verbose set "MSB_VERBOSITY=%ARG_verbose%"
set "AB_JOBS=1"
if defined ARG_jobs set "AB_JOBS=%ARG_jobs%"
set "AB_MAXRETRY=15"
if defined ARG_maxretry set "AB_MAXRETRY=%ARG_maxretry%"
set "AB_START_STEP=1"
if defined ARG_step set "AB_START_STEP=%ARG_step%"
set "AB_TARGET=Build"
if /i "%ARG_makeonly%"=="true" set "AB_TARGET=Make"
set "AB_DRYRUN=false"
if /i "%ARG_dryrun%"=="true" set "AB_DRYRUN=true"

rem PRJ_BUILD_FILE is already resolved by BDS.bat startup logic; normalize to absolute
set "AB_GROUPPROJ=%PRJ_BUILD_FILE%"
for %%G in ("!AB_GROUPPROJ!") do set "AB_GROUPPROJ=%%~fG"
if not exist "!AB_GROUPPROJ!" (
  echo AUTOBUILD ERROR: groupproj not found: %PRJ_BUILD_FILE%
  exit /B 1
)
rem Get the directory containing the groupproj (no trailing backslash)
for %%D in ("!AB_GROUPPROJ!") do set "AB_GROUPPROJ_DIR=%%~dpD"
if "!AB_GROUPPROJ_DIR:~-1!"=="\" set "AB_GROUPPROJ_DIR=!AB_GROUPPROJ_DIR:~0,-1!"

rem --- Collect project list from groupproj (<Projects Include="..."> lines only) ---
set "AB_PROJ_LIST_FILE=%TEMP%\_bds_autobuild_%RANDOM%.tmp"
if exist "%AB_PROJ_LIST_FILE%" del "%AB_PROJ_LIST_FILE%"
findstr /i "Projects Include=" "!AB_GROUPPROJ!" > "%AB_PROJ_LIST_FILE%"
rem Post-filter: parse each line and emit only valid .cbproj relative paths
set "AB_PROJ_CBPROJ_FILE=%TEMP%\_bds_autobuild_cb_%RANDOM%.tmp"
rem Created empty, so a group without .cbproj reads as an empty list and not as a missing file
type nul > "%AB_PROJ_CBPROJ_FILE%"
for /f "usebackq tokens=*" %%L in ("%AB_PROJ_LIST_FILE%") do (
  set "_ab_line=%%L"
  set "_ab_line=!_ab_line:*Include=!"
  set "_ab_line=!_ab_line:~2!"
  for /f "tokens=1 delims=> " %%P in ("!_ab_line!") do set "_ab_cbproj=%%P"
  set "_ab_cbproj=!_ab_cbproj:"=!"
  if "!_ab_cbproj:~-7!"==".cbproj" echo !_ab_cbproj!>> "%AB_PROJ_CBPROJ_FILE%"
)
del "%AB_PROJ_LIST_FILE%" 2>nul

rem --- Count total projects by iterating the list file ---
set "AB_TOTAL=0"
for /f "usebackq tokens=*" %%F in ("%AB_PROJ_CBPROJ_FILE%") do set /a AB_TOTAL+=1

rem autobuild only handles C++Builder projects. A group without any .cbproj built nothing,
rem which is not a success: before this it ended with "AUTOBUILD COMPLETE - 0 projects OK".
if !AB_TOTAL!==0 (
  del "%AB_PROJ_CBPROJ_FILE%" 2>nul
  echo AUTOBUILD ERROR: no .cbproj in !AB_GROUPPROJ! - nothing was built
  echo autobuild only handles C++Builder projects; use "%SELF_NAME% build" for the others.
  exit /B 2
)

echo.
echo ==========================================
echo  AUTOBUILD  %ARG_PLATFORM% %ARG_CONFIG%
echo  Group: !AB_GROUPPROJ!
echo  Projects: !AB_TOTAL!  MaxRetry: !AB_MAXRETRY!  Jobs: !AB_JOBS!  StartStep: !AB_START_STEP!  Target: !AB_TARGET!  DryRun: !AB_DRYRUN!
echo ==========================================

set "AB_INDEX=0"
set "AB_FAILED="
set "AB_LOG=%TEMP%\_bds_autobuild_%RANDOM%.log"

for /f "usebackq tokens=*" %%F in ("%AB_PROJ_CBPROJ_FILE%") do (
  if not defined AB_FAILED (
    set /a AB_INDEX+=1
    rem Skip steps before AB_START_STEP
    if !AB_INDEX! lss !AB_START_STEP! (
      echo  [!AB_INDEX!/!AB_TOTAL!] SKIP ^(--step:!AB_START_STEP!^)
    ) else (
    set "_ab_rel=%%F"
    set "_ab_cbproj=!AB_GROUPPROJ_DIR!\!_ab_rel!"
    for /f "tokens=1-3 delims=:." %%H in ("!TIME: =0!") do set "_ab_time=%%H:%%I:%%J"
    echo.
    echo ------------------------------------------
    echo  [!AB_INDEX!/!AB_TOTAL! !_ab_time!] !_ab_rel!
    echo ------------------------------------------

    rem === Run MSBuild: /t:Build (default) or /t:Make (--makeonly) ===
    echo  running !AB_TARGET! ...
    if exist "!AB_LOG!" del "!AB_LOG!"
    if "!AB_DRYRUN!"=="true" (
      echo  [DRY-RUN] msbuild "!_ab_cbproj!" /t:!AB_TARGET! /p:Platform=!ARG_PLATFORM! /p:Config=!ARG_CONFIG!
      echo  OK: !AB_TARGET! succeeded ^(dry-run^)
    ) else (
      call msbuild "!_ab_cbproj!" /t:!AB_TARGET! /m:!AB_JOBS! /verbosity:!MSB_VERBOSITY! /p:Platform=!ARG_PLATFORM! /p:Config=!ARG_CONFIG! /nologo >> "!AB_LOG!" 2>&1
      if !ERRORLEVEL!==0 (
        echo  OK: !AB_TARGET! succeeded
      ) else (
        rem /C: per phrase: without it findstr treats spaces as OR separators, so common
        rem tokens (error, in, to, backend) match almost any MSBuild error and a real failure
        rem is retried as an ICE. -1073741819 is 0xC0000005, the compiler crashing out of memory.
        findstr /i /C:"INTERNAL COMPILER ERROR" /C:"error in backend" /C:"unable to execute command" /C:"-1073741819" "!AB_LOG!" >nul 2>&1
        if !ERRORLEVEL!==0 (
          echo  ICE detected - starting make-retry loop ...
          call :AB_RETRY_LOOP "!_ab_cbproj!" "!_ab_rel!"
        ) else (
          echo  REAL ERROR in [!_ab_rel!] - aborting autobuild
          echo  --- last lines of build log ---
          more /E +0 "!AB_LOG!" 2>nul
          set "AB_FAILED=!_ab_rel!"
        )
      )
    )
    )
  )
)

del "%AB_PROJ_CBPROJ_FILE%" 2>nul
if exist "!AB_LOG!" del "!AB_LOG!" 2>nul

if not "!AB_FAILED!"=="" (
  echo.
  echo ==========================================
  echo  AUTOBUILD FAILED at: !AB_FAILED!
  echo ==========================================
  exit /B 1
) else (
  echo.
  echo ==========================================
  echo  AUTOBUILD COMPLETE - !AB_INDEX! projects OK
  echo ==========================================
  exit /B 0
)

rem --- Retry loop subroutine: called with cbproj path and display name ---
:AB_RETRY_LOOP
set "_arl_proj=%~1"
set "_arl_name=%~2"
set "_arl_retry=0"
set "_arl_log=%TEMP%\_bds_arl_%RANDOM%.log"
call :OUT_DIR _arl_libdir %ARG_PLATFORM% %ARG_CONFIG% lib

:AB_RETRY_LOOP_NEXT
rem Capture newest file in lib output dir before make (progress marker)
set "_arl_newest_before="
for /f "usebackq tokens=*" %%N in (`dir /s /b /O:-D "!_arl_libdir!" 2^>nul`) do (
  if not defined _arl_newest_before set "_arl_newest_before=%%N"
)

set /a _arl_retry+=1
echo  [Retry !_arl_retry!/!AB_MAXRETRY!] make ...
if exist "!_arl_log!" del "!_arl_log!"
if "!AB_DRYRUN!"=="true" (
  echo  [DRY-RUN] msbuild "!_arl_proj!" /t:Make /p:Platform=!ARG_PLATFORM! /p:Config=!ARG_CONFIG!
  echo  OK: make succeeded ^(dry-run^)
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  exit /B 0
)
call msbuild "!_arl_proj!" /t:Make /m:!AB_JOBS! /verbosity:!MSB_VERBOSITY! /p:Platform=!ARG_PLATFORM! /p:Config=!ARG_CONFIG! /nologo >> "!_arl_log!" 2>&1
if !ERRORLEVEL!==0 (
  echo  OK: make succeeded after !_arl_retry! retries
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  exit /B 0
)

rem Still failing - check if ICE
findstr /i /C:"INTERNAL COMPILER ERROR" /C:"-1073741819" "!_arl_log!" >nul 2>&1
if !ERRORLEVEL! neq 0 (
  echo  REAL ERROR appeared during retry [!_arl_name!] - aborting
  more /E +0 "!_arl_log!" 2>nul
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  set "AB_FAILED=!_arl_name!"
  exit /B 1
)

rem Still ICE - check for progress
set "_arl_newest_after="
for /f "usebackq tokens=*" %%N in (`dir /s /b /O:-D "!_arl_libdir!" 2^>nul`) do (
  if not defined _arl_newest_after set "_arl_newest_after=%%N"
)

rem An absent lib output yields the same empty marker as a stalled build, so the
rem two are told apart here instead of both being reported as stuck.
if not exist "!_arl_libdir!" (
  echo  CANNOT MEASURE: lib output not found [!_arl_libdir!] - aborting [!_arl_name!]
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  set "AB_FAILED=!_arl_name! (no lib output to measure)"
  exit /B 1
)

if "!_arl_newest_before!"=="!_arl_newest_after!" (
  echo  STUCK: no new output after retry !_arl_retry! - aborting [!_arl_name!]
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  set "AB_FAILED=!_arl_name! (stuck/no-progress)"
  exit /B 1
)

if !_arl_retry! geq !AB_MAXRETRY! (
  echo  MAX RETRIES ^(!AB_MAXRETRY!^) exceeded for [!_arl_name!] - aborting
  if exist "!_arl_log!" del "!_arl_log!" 2>nul
  set "AB_FAILED=!_arl_name! (max-retry)"
  exit /B 1
)

echo  ICE again but progress detected - continuing ...
goto :AB_RETRY_LOOP_NEXT

::help>>
:: ENV: Setup development environment
::     --mode: [deve]|stag|prod|test
::help<<
:ENV
if (%ARG_MODE%)==() (
  set "ARG_MODE=deve"
) 

rem The mode is the folder under src\runenv; the environment takes the full name, because DAF does
rem not translate the abbreviations. Set here: inside the block below, %%VAR%% is expanded when the
rem whole block is read.
set "ENV_NAME=%ARG_MODE%"
if /i "%ARG_MODE%"=="deve" set "ENV_NAME=Development"
if /i "%ARG_MODE%"=="stag" set "ENV_NAME=Staging"
if /i "%ARG_MODE%"=="prod" set "ENV_NAME=Production"
if /i "%ARG_MODE%"=="test" set "ENV_NAME=Testing"

set /p CONFIRM=setup env to "%ARG_MODE%" in "%PRJ_OUT_DIR%" (y/n)?: 
if /i "%CONFIRM%"=="y" (
  rmdir /s /q "%PRJ_OUT_DIR%"
  robocopy "%PRJ_DIR%\src\runenv\_shared" "%PRJ_OUT_DIR%" /E /NJH /NJS /NFL /NP /NDL
  robocopy "%PRJ_DIR%\src\runenv\%ARG_MODE%" "%PRJ_OUT_DIR%" /E /NJH /NJS /NFL /NP /NDL
  set "DAF_ENVIRONMENT=%ENV_NAME%"
  echo environment established to %ARG_MODE%: DAF_ENVIRONMENT=%ENV_NAME%
) else (
  echo canceled
)
exit /B 0
