@echo off
rem Updates the scores on the published site (see publish_live.R). Double-click it, or let the schedule run it.
rem What happened last time is in data\publish.log. If you upgrade R, change the version here.
cd /d "%~dp0"
set GIT_TERMINAL_PROMPT=0
echo %date% %time% > data\publish.log
"C:\Program Files\R\R-4.5.2\bin\Rscript.exe" publish_live.R >> data\publish.log 2>&1
