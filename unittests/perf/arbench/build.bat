@echo off
rem Builds ARBench Win32 and Win64 Release into .\bin32 and .\bin64. Usage: build.bat
call "C:\Program Files (x86)\Embarcadero\Studio\37.0\bin\rsvars.bat"
set U=-U"C:\DEV\dmvcframework\sources" -U"C:\DEV\dmvcframework\lib\loggerpro" -U"C:\DEV\dmvcframework\lib\dmustache" -U"C:\DEV\dmvcframework\lib\swagdoc\Source"
set NS=-NSSystem;Winapi;System.Win;Data;Data.Win;FireDAC;Xml
if not exist bin32 mkdir bin32
if not exist bin64 mkdir bin64
if not exist dcu32 mkdir dcu32
if not exist dcu64 mkdir dcu64
dcc32 -B -Q -$O+ -$D- -E.\bin32 -N.\dcu32 %U% %NS% ARBench.dpr || exit /b 1
dcc64 -B -Q -$O+ -$D- -E.\bin64 -N.\dcu64 %U% %NS% ARBench.dpr || exit /b 1
