@echo off
rem A/B: runs the baseline exe and the current exe alternately, N rounds (default 6), same rows.
rem Usage: compare.bat [rounds] [rows]. Take the minimum per scenario and column.
setlocal
set ROUNDS=%1
if "%ROUNDS%"=="" set ROUNDS=6
set ROWS=%2
if "%ROWS%"=="" set ROWS=10000
for /L %%i in (1,1,%ROUNDS%) do (
  echo base & baseline\ARBench32.exe %ROWS% | findstr rows=
  echo curr & bin32\ARBench.exe %ROWS% | findstr rows=
  echo base & baseline\ARBench64.exe %ROWS% | findstr rows=
  echo curr & bin64\ARBench.exe %ROWS% | findstr rows=
)
