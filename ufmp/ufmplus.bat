@echo off

set ANT_HOME=%OS_DEFAULT%\tools\ant
set JAVA_HOME=%OS_DEFAULT%\tools\jdk
set SCALA_HOME=%OS_DEFAULT%\tools\scala
set JAVACMD=%JAVA_HOME%\bin\java.exe
set ANT_OPTS="-Xmx1024m"

SET PATH=%SCALA_HOME%\bin;%JAVA_HOME%\bin;%ANT_HOME%\bin;%PATH%

set REQ_JAVA_VER=1.6.0_18
set REQ_SCALA_VER=2.10.2
set REQ_ANT_VER=1.8.2
set status="OK"
for /f "tokens=3" %%j in ('java -version 2^>^&1 ^| findstr /i "version"') do (
    set JAVA_VER=%%j
)
for /f "tokens=5" %%s in ('scala -version 2^>^&1 ^| findstr /i "version"') do (
    set SCALA_VER=%%s
)
for /f "tokens=4" %%a in ('ant -version 2^>^&1 ^| findstr /i "version"') do (
    set ANT_VER=%%a
)
set JAVA_VER=%JAVA_VER:"=%
if %JAVA_VER%==%REQ_JAVA_VER% goto scala_check
@echo Wrong Java Version Found %JAVA_VER% Required %REQ_JAVA_VER%
set status="ERR"
:scala_check
if %SCALA_VER%==%REQ_SCALA_VER% goto ant_check
@echo Wrong Scala Version Found %SCALA_VER% Required %REQ_SCALA_VER%
set status="ERR"
:ant_check
if %ANT_VER%==%REQ_ANT_VER% goto build
@echo Wrong Ant Version Found %ANT_VER% Required %REQ_ANT_VER%
set status="ERR"
goto end
:build
if %status%=="ERR" @echo !!!! UFMPlus BUILD FAILED !!!!
if not %status%=="ERR" ant.bat -f ../ufmp/buildufmp.xml build -Dproject.version=%1
:end
