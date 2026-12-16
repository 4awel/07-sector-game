@echo off
setlocal
cd /d "%~dp0"
set "PATH=%PATH%;%ProgramFiles%\swipl\bin"
for %%T in (java javac clojure swipl) do (
  where %%T >nul 2>nul || (echo Missing %%T. See README.md & pause & exit /b 1)
)
if not exist .build mkdir .build
javac -encoding UTF-8 -d .build src\arena\Renderer.java || exit /b 1
if /I "%~1"=="test" (
  swipl -q -g "consult('bot_test.pl'),run_tests,halt" -t "halt(1)" || exit /b 1
  call clojure -J-Djava.awt.headless=true -M -m arena.check
) else (
  call clojure -M -m arena.main
)
if errorlevel 1 (pause & exit /b 1)
