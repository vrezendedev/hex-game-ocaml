@echo off
cd /d "%~dp0"
call .bat
dune build --profile release || goto :fail

if not exist _dist mkdir _dist

copy /Y "_build\default\bin\main.exe" "_dist\" || goto :fail
copy /Y "C:\msys64\ucrt64\bin\libwinpthread-1.dll" "_dist\" || goto :fail
if exist assets xcopy /E /I /Y assets "_dist\assets"

dir /b _dist
exit /b 0

:fail
echo PACKAGING FAILED
exit /b 1