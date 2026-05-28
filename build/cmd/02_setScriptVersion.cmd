@ECHO OFF

REM =============================================================================
REM
REM Name              : 02_setScriptVersion.cmd
REM
REM Function          : Sets the current version number into DB-Script files.
REM Prequisites       : A version number tag needs to exist somewhere in file 
REM                     like "Release 11.2.800 01A"
REM
REM -----------------------------------------------------------------------------
REM Date         Author             Description                           Version
REM
REM 19.09.2011   Daniel Szillat     Creation                                  1.0
REM 09.11.2011   Szillat/Bündgen    Adaption for use local property files     1.0
REM 22.12.2012   Frank Bündgen      Classpath cleard due to side effects
REM                                 to other applications runing on the PC    1.1
REM
REM -----------------------------------------------------------------------------
REM Installation hints: Ant needs Java to execute. Java 1.5 is required.
REM
REM =============================================================================

SET CD=%~dp0%
SET ANT_AUTO_PATH=L:\ant
SET ANT_HOME=%ANT_AUTO_PATH%\bin\apache-ant-1.8.2
SET ANT_EXEC=%ANT_HOME%\bin\ant
SET PATH_TMP=%PATH%
SET PATH=%ANT_HOME%\bin;%ANT_AUTO_PATH%\bin\svn-win32-1.6.3\bin;C:\WINNT\system32;%PATH%
SET propertyPath=%CD%..
SET found=1

IF NOT EXIST %propertyPath%\release.properties (
  SET found=0
)
IF NOT EXIST %propertyPath%\config.properties (
 SET found=0
)
IF %found%==0 (
  SET propertyPath=%ANT_AUTO_PATH%
)
SET CLASSPATH=""
SET classpath=""
echo propertyPath=%propertyPath%
cd /D %ANT_AUTO_PATH%\modules
call "%ANT_EXEC%" -f svnAutomationUtils.xml -DpropertyPath=%propertyPath% 02_setScriptVersion

IF ERRORLEVEL 1 GOTO showerror
goto end

:showerror
pause
:end

cd /D %CD%
SET PATH=%PATH_TMP%
SET propertyPath=