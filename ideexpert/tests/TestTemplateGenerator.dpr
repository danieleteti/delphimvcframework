// ***************************************************************************
//
// Delphi MVC Framework - Template Generator Test Tool
//
// Copyright (c) 2010-2026 Daniele Teti and the DMVCFramework Team
//
// ***************************************************************************
//
// This tool tests the TemplatePro-based code generation by:
// 1. Creating test configurations (like from the wizard UI)
// 2. Generating projects to a test folder
// 3. Reporting results
//
// Usage: TestTemplateGenerator.exe [options]
//   --output-dir=<path>   Output directory for generated projects (default: .\output)
//   --verbose             Show detailed output
//
// ***************************************************************************

program TestTemplateGenerator;

{$APPTYPE CONSOLE}
{$WARN SYMBOL_PLATFORM OFF} // Windows-only tool (TFileAttribute in the SwaggerUI tests)

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  System.Generics.Collections,
  System.DateUtils,
  System.Rtti,
  System.Hash,
  System.Zip,
  System.StrUtils,
  System.Diagnostics,
  System.RegularExpressions,
  IdContext,
  IdTCPServer,
  Winapi.Windows,
  Winapi.ShellAPI,
  JsonDataObjects,
  TemplatePro,
  DMVC.Expert.Commons in '..\DMVC.Expert.Commons.pas',
  DMVC.Expert.ProjectGenerator in '..\DMVC.Expert.ProjectGenerator.pas',
  DMVC.Expert.SwaggerUI in '..\DMVC.Expert.SwaggerUI.pas',
  DMVC.Expert.AISkills in '..\DMVC.Expert.AISkills.pas',
  DMVC.Expert.ProjectItems in '..\DMVC.Expert.ProjectItems.pas',
  DMVC.Expert.MCPLibrary in '..\DMVC.Expert.MCPLibrary.pas',
  DMVC.Expert.ExeWatchSDK in '..\DMVC.Expert.ExeWatchSDK.pas';

type
  TTestCase = record
    Name: string;
    Config: TJSONObject;
    // Optional file-presence assertions evaluated after GenerateProject.
    // Paths are relative to the per-case output folder, use '/' separators.
    // ExpectedFiles must all exist; ForbiddenFiles must all be absent.
    // Leave empty to skip the file-check phase for the case.
    ExpectedFiles: TArray<string>;
    ForbiddenFiles: TArray<string>;
    // Optional content assertions, each entry 'relative/path|needle'.
    // A missing file fails both lists: an assertion that passes because nothing
    // was generated is worse than no assertion at all.
    MustContain: TArray<string>;
    MustNotContain: TArray<string>;
  end;

  TTestResult = record
    TestName: string;
    GenerationOK: Boolean;
    CompilationOK: Boolean;
    FileCheckOK: Boolean; // True when no expected/forbidden lists are configured
    ErrorMessage: string;
  end;

  // Simplified template engine for testing
  TTestTemplateEngine = class
  private
    class var FTemplatePath: string;
    class function GetScrambledAlphabet: string;
  public
    class function Render(const ATemplateName: string; AConfig: TJSONObject): string;
    class function GetTemplatePath: string;
    class procedure SetTemplatePath(const AValue: string);
  end;

var
  GSwaggerUIZip: TBytes; // one real download, reused by every *_openapi case
  GAISkillsZip: TBytes; // one real download of the skills branch, reused by every *_ai_skills case
  GOutputDir: string;
  GVerbose: Boolean;
  GTestResults: TList<TTestResult>;
  GDelphiPath: string;
  GSkipCompile: Boolean;
  GCaseFilter: string; // --case=text: only the cases whose name contains it
  GMCPSources: string; // sources of mcp-server-delphi; '' = the MCP cases are generated but not compiled
  GMCPNotCompiled: TArray<string>;
  GExeWatchSDKOnly: Boolean; // --exewatch-sdk-only: just the checks on the SDK, in seconds
  GExeWatchSDK: string; // folder of the ExeWatch SDK; '' = the ExeWatch cases are generated but not compiled

procedure Log(const AMsg: string);
begin
  WriteLn(AMsg);
end;

procedure LogVerbose(const AMsg: string);
begin
  if GVerbose then
    WriteLn('  ' + AMsg);
end;

function FindDelphiPath: string;
const
  // Studio version numbers: 37=D13, 24=D12, 23=D11.3, 22=D11, 21=D10.4, 20=D10.3, 19=D10.2, 18=D10.1
  DELPHI_VERSIONS: array[0..7] of string = ('37.0', '24.0', '23.0', '22.0', '21.0', '20.0', '19.0', '18.0');
var
  LVersion: string;
  LPath: string;
begin
  Result := '';
  // Try standard paths for Delphi installations
  for LVersion in DELPHI_VERSIONS do
  begin
    LPath := Format('C:\Program Files (x86)\Embarcadero\Studio\%s\bin\rsvars.bat', [LVersion]);
    if TFile.Exists(LPath) then
      Exit(ExtractFilePath(LPath));
  end;
end;

function CompileProject(const AProjectDir, AProjectName: string; out AErrorOutput: string): Boolean;
var
  LDprPath: string;
  LBatFile: string;
  LOutputFile: string;
  LBatContent: string;
  LStartInfo: TStartupInfo;
  LProcInfo: TProcessInformation;
  LExitCode: DWORD;
  LCmdLine: string;
  LAbsProjectDir: string;
begin
  Result := False;
  AErrorOutput := '';

  if GDelphiPath.IsEmpty then
  begin
    AErrorOutput := 'Delphi not found';
    Exit;
  end;

  // Use absolute paths
  LAbsProjectDir := TPath.GetFullPath(AProjectDir);
  LDprPath := TPath.Combine(LAbsProjectDir, AProjectName + '.dpr');
  LOutputFile := TPath.Combine(LAbsProjectDir, 'compile_output.txt');
  LBatFile := TPath.Combine(LAbsProjectDir, 'compile.bat');

  // Create output folder (matches IDE wizard output configuration: .\$(Platform)\$(Config))
  ForceDirectories(TPath.Combine(LAbsProjectDir, 'Win32' + PathDelim + 'Debug'));

  // Create a minimal resource file if not exists
  if not TFile.Exists(TPath.Combine(LAbsProjectDir, AProjectName + '.res')) then
  begin
    // Create a minimal .rc file and compile it
    TFile.WriteAllText(TPath.Combine(LAbsProjectDir, AProjectName + '.rc'),
      '// Minimal resource file' + sLineBreak, TEncoding.ASCII);
  end;

  // Create batch file to compile
  // Include all DMVC search paths (sources and lib folders)
  // Output to bin folder (-E.\bin) to match IDE wizard configuration
  LBatContent :=
    '@echo off' + sLineBreak +
    'cd /d "' + LAbsProjectDir + '"' + sLineBreak +
    'call "' + GDelphiPath + 'rsvars.bat"' + sLineBreak +
    'brcc32 "' + AProjectName + '.rc" > nul 2>&1' + sLineBreak +  // Compile RC to RES
    'dcc32 -B -Q ' +
    '-E".\Win32\Debug" ' +  // Output exe to Win32\Debug folder
    '-N".\Win32\Debug" ' +  // Output dcu to Win32\Debug folder
    '-U"C:\DEV\dmvcframework\sources" ' +
    '-U"C:\DEV\dmvcframework\lib\loggerpro" ' +
    '-U"C:\DEV\dmvcframework\lib\dmustache" ' +
    '-U"C:\DEV\dmvcframework\lib\swagdoc\Source" ' +
    '-U"C:\DLib\TaurusTLS\Source" ' +
    '-U"C:\DLib\TaurusTLS\Source\Extra" ' +
    IfThen(GMCPSources <> '', '-U"' + GMCPSources + '" ', '') +
    IfThen(GExeWatchSDK <> '', '-U"' + GExeWatchSDK + '" ', '') +
    '-NSSystem;Winapi;System.Win;Vcl;Data;Data.Win;Web;Soap;Xml ' +
    '"' + LDprPath + '" > "' + LOutputFile + '" 2>&1' + sLineBreak +
    'exit /b %errorlevel%';
  TFile.WriteAllText(LBatFile, LBatContent, TEncoding.ASCII);

  // Run the batch file
  FillChar(LStartInfo, SizeOf(LStartInfo), 0);
  LStartInfo.cb := SizeOf(LStartInfo);
  LStartInfo.dwFlags := STARTF_USESHOWWINDOW;
  LStartInfo.wShowWindow := SW_HIDE;

  FillChar(LProcInfo, SizeOf(LProcInfo), 0);

  LCmdLine := 'cmd.exe /c "' + LBatFile + '"';

  if CreateProcess(nil, PChar(LCmdLine), nil, nil, False,
    CREATE_NO_WINDOW, nil, PChar(AProjectDir), LStartInfo, LProcInfo) then
  begin
    WaitForSingleObject(LProcInfo.hProcess, 120000); // 2 minute timeout
    GetExitCodeProcess(LProcInfo.hProcess, LExitCode);
    CloseHandle(LProcInfo.hProcess);
    CloseHandle(LProcInfo.hThread);

    Result := (LExitCode = 0);

    if TFile.Exists(LOutputFile) then
    begin
      AErrorOutput := TFile.ReadAllText(LOutputFile);
      if not Result and (AErrorOutput.Length > 500) then
        AErrorOutput := AErrorOutput.Substring(0, 500) + '...';
    end;
  end
  else
    AErrorOutput := 'Failed to start compiler process';
end;

{ The build the IDE and a CI server do: msbuild on the generated .dproj, with only
  $(DMVC) given (the IDE has it in its environment). Unlike CompileProject it passes
  no namespaces and no defines: those must come from the .dproj. }
function MSBuildProject(const AProjectDir, ABuildConfig: string; out AOutput: string): Boolean;
var
  LDir, LBatFile, LOutputFile, LCmdLine: string;
  LPaths: TArray<string>;
  LStartInfo: TStartupInfo;
  LProcInfo: TProcessInformation;
  LExitCode: DWORD;
begin
  Result := False;
  AOutput := '';
  LDir := TPath.GetFullPath(AProjectDir);
  LOutputFile := TPath.Combine(LDir, 'msbuild_output.txt');
  LBatFile := TPath.Combine(LDir, 'msbuild.bat');
  LPaths := ['C:\DEV\dmvcframework\sources', 'C:\DEV\dmvcframework\lib\loggerpro',
    'C:\DEV\dmvcframework\lib\dmustache', 'C:\DEV\dmvcframework\lib\swagdoc\Source',
    'C:\DLib\TaurusTLS\Source', 'C:\DLib\TaurusTLS\Source\Extra'];
  if GMCPSources <> '' then
    LPaths := LPaths + [GMCPSources];
  if GExeWatchSDK <> '' then
    LPaths := LPaths + [GExeWatchSDK];
  TFile.WriteAllText(LBatFile,
    '@echo off' + sLineBreak +
    'cd /d "' + LDir + '"' + sLineBreak +
    'call "' + GDelphiPath + 'rsvars.bat"' + sLineBreak +
    'msbuild TestProject.dproj /t:Build /p:Config=' + ABuildConfig + ' /p:Platform=Win32 /v:minimal /nologo ' +
    // a ';' would split the property: %3B, doubled for the batch file
    '"/p:DMVC=' + String.Join('%%3B', LPaths) + '" > "' + LOutputFile + '" 2>&1' + sLineBreak +
    'exit /b %errorlevel%', TEncoding.ASCII);
  FillChar(LStartInfo, SizeOf(LStartInfo), 0);
  LStartInfo.cb := SizeOf(LStartInfo);
  LStartInfo.dwFlags := STARTF_USESHOWWINDOW;
  LStartInfo.wShowWindow := SW_HIDE;
  FillChar(LProcInfo, SizeOf(LProcInfo), 0);
  LCmdLine := 'cmd.exe /c "' + LBatFile + '"';
  if not CreateProcess(nil, PChar(LCmdLine), nil, nil, False, CREATE_NO_WINDOW, nil, PChar(LDir),
    LStartInfo, LProcInfo) then
  begin
    AOutput := 'Failed to start msbuild';
    Exit;
  end;
  WaitForSingleObject(LProcInfo.hProcess, 300000);
  GetExitCodeProcess(LProcInfo.hProcess, LExitCode);
  CloseHandle(LProcInfo.hProcess);
  CloseHandle(LProcInfo.hThread);
  Result := LExitCode = 0;
  if TFile.Exists(LOutputFile) then
    AOutput := TFile.ReadAllText(LOutputFile);
end;

{ TTestTemplateEngine }

class function TTestTemplateEngine.GetTemplatePath: string;
begin
  Result := FTemplatePath;
end;

class procedure TTestTemplateEngine.SetTemplatePath(const AValue: string);
begin
  FTemplatePath := AValue;
end;

class function TTestTemplateEngine.GetScrambledAlphabet: string;
const
  DEFAULT_ALPHABET = 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789';
var
  I, lIdx1, lIdx2, lSize: Integer;
  lTmp: Char;
begin
  Randomize;
  Result := DEFAULT_ALPHABET;
  lSize := Length(Result);
  for I := 1 to 100 do
  begin
    lIdx1 := Random(lSize) + 1;
    lIdx2 := Random(lSize) + 1;
    lTmp := Result[lIdx1];
    Result[lIdx1] := Result[lIdx2];
    Result[lIdx2] := lTmp;
  end;
end;

class function TTestTemplateEngine.Render(const ATemplateName: string; AConfig: TJSONObject): string;
var
  LCompiler: TTProCompiler;
  LTemplate: ITProCompiledTemplate;
  LContent: string;
  LTemplateFullPath: string;
  I: Integer;
  LName: string;
begin
  LTemplateFullPath := TPath.Combine(FTemplatePath, ATemplateName);
  if not TFile.Exists(LTemplateFullPath) then
    raise Exception.CreateFmt('Template file not found: %s', [LTemplateFullPath]);

  LContent := TFile.ReadAllText(LTemplateFullPath, TEncoding.UTF8);
  LCompiler := TTProCompiler.Create;
  try
    LTemplate := LCompiler.Compile(LContent, LTemplateFullPath);

    // Pass all JSON keys to template (convert dots to underscores for template compatibility)
    for I := 0 to AConfig.Count - 1 do
    begin
      LName := AConfig.Names[I].Replace('.', '_');
      case AConfig.Types[AConfig.Names[I]] of
        jdtString:
          LTemplate.SetData(LName, AConfig.S[AConfig.Names[I]]);
        jdtBool:
          LTemplate.SetData(LName, AConfig.B[AConfig.Names[I]]);
        jdtInt:
          LTemplate.SetData(LName, AConfig.I[AConfig.Names[I]]);
      end;
    end;

    // Computed values
    LTemplate.SetData('current_year', YearOf(Now));
    LTemplate.SetData('new_guid', TGUID.NewGuid.ToString);
    LTemplate.SetData('scrambled_alphabet', GetScrambledAlphabet);
    // Form reference contains braces that conflict with TemplatePro syntax, so we compute it
    LTemplate.SetData('webmodule_form_reference',
      '{' + AConfig.S[TConfigKey.webmodule_classname_short] + ': TWebModule}');

    // Handler for missing variables - helps catch template errors early
    LTemplate.OnGetValue :=
      procedure(const DataSource, Members: string; var Value: TValue; var Handled: Boolean)
      var
        LVarName: string;
      begin
        // Build the full variable name
        if Members.IsEmpty then
          LVarName := DataSource
        else
          LVarName := DataSource + '.' + Members;
        // Raise exception for undefined variables
        raise Exception.CreateFmt(
          'Undefined template variable "%s" in template "%s". ' +
          'Check that the variable name matches a config key (with dots replaced by underscores).',
          [LVarName, ATemplateName]);
      end;

    Result := LTemplate.Render;
  finally
    LCompiler.Free;
  end;
end;

function CreateBaseConfig: TJSONObject;
begin
  Result := TJSONObject.Create;

  // Program defaults
  Result.S[TConfigKey.program_name] := 'TestProject';
  Result.S[TConfigKey.program_default_server_port] := '8080';
  Result.B[TConfigKey.program_msheap] := False;
  Result.B[TConfigKey.program_sqids] := False;
  Result.B[TConfigKey.program_dotenv] := True;
  Result.B[TConfigKey.program_ssv_templatepro] := False;
  Result.B[TConfigKey.program_ssv_webstencils] := False;
  Result.B[TConfigKey.program_ssv_mustache] := False;
  Result.B['program.ssv.any'] := False;  // Will be set to True in specific test cases
  Result.S[TConfigKey.program_type] := TProgramTypes.HTTP_CONSOLE;
  Result.S[TConfigKey.program_server_engine] := 'webbroker';
  Result.B[TConfigKey.program_uses_webmodule] := False;
  Result.S[TConfigKey.program_server_protocol] := 'http';  // http or https
  Result.B[TConfigKey.program_service_container_generate] := True; // the form's default
  Result.S[TConfigKey.program_service_container_unit_name] := 'ServicesU';
  Result.B[TConfigKey.program_minimal_api] := False;

  // Logging: the wizard form's defaults (Fluent, console + file). Without an appender
  // the generated project compiles but LoggerPro.Build raises ELoggerPro at startup,
  // a configuration the form refuses (see CheckAcceptedByTheForm).
  Result.S[TConfigKey.logging_profile] := TLoggingProfiles.FLUENT;
  Result.B[TConfigKey.logging_appender_console] := True;
  Result.B[TConfigKey.logging_appender_file] := True;
  Result.B[TConfigKey.logging_appender_jsonl] := False;
  Result.B[TConfigKey.logging_appender_html] := False;
  Result.B[TConfigKey.logging_appender_odbg] := False;
  Result.B[TConfigKey.logging_appender_eventlog] := False;
  Result.B[TConfigKey.logging_appender_syslog] := False;
  Result.B[TConfigKey.logging_exewatch] := False;

  // Controller defaults
  Result.S[TConfigKey.controller_unit_name] := 'Controllers.HomeU';
  Result.S[TConfigKey.controller_classname] := 'THomeController';
  Result.B[TConfigKey.controller_index_methods_generate] := True;
  Result.B[TConfigKey.controller_action_filters_generate] := False;
  Result.B[TConfigKey.controller_actions_profiling_generate] := False;
  // Derived flag mirrored by GenerateProject; declared here too so templates
  // rendered directly (RunDProjAppTypeTest) don't trip the strict engine.
  Result.B['controller.main.generate'] := True;
  Result.S['dproj.units'] := ''; // filled by the generator from the .dpr

  // JSON-RPC defaults
  Result.B[TConfigKey.jsonrpc_generate] := False;
  Result.S[TConfigKey.jsonrpc_classname] := 'TMyJSONRPCService';
  Result.S[TConfigKey.jsonrpc_unit_name] := 'JSONRPCServiceU';

  // Authentication defaults
  Result.S[TConfigKey.authentication_classname] := 'TAuthentication';
  Result.S[TConfigKey.authentication_unit_name] := 'AuthenticationU';

  // WebSocket defaults
  Result.B[TConfigKey.websocket_generate] := False;
  Result.S[TConfigKey.websocket_unit_name] := 'WebSocketServerU';

  // Serializer
  Result.S[TConfigKey.serializer_name_case] := 'ncLowerCase';

  // WebModule defaults
  Result.S[TConfigKey.webmodule_classname] := 'TMyWebModule';
  Result.S[TConfigKey.webmodule_unit_name] := 'WebModuleU';
  Result.S[TConfigKey.webmodule_classname_short] := 'MyWebModule';
  Result.S[TConfigKey.default_media_type] := 'TMVCConstants.DEFAULT_CONTENT_TYPE';

  // Middleware defaults
  Result.B[TConfigKey.webmodule_middleware_analytics] := False;
  Result.B[TConfigKey.webmodule_middleware_staticfiles] := False;
  Result.B[TConfigKey.webmodule_middleware_trace] := False;
  Result.B[TConfigKey.webmodule_middleware_compression] := False;
  Result.B[TConfigKey.webmodule_middleware_etag] := False;
  Result.B[TConfigKey.webmodule_middleware_cors] := False;
  Result.B[TConfigKey.webmodule_middleware_ratelimit] := False;
  Result.B[TConfigKey.webmodule_middleware_apiguard] := False;
  Result.B[TConfigKey.webmodule_middleware_jwt] := False;
  Result.B[TConfigKey.webmodule_middleware_jwt_asymmetric] := False;
  Result.B[TConfigKey.webmodule_middleware_activerecord] := False;
  Result.S[TConfigKey.webmodule_middleware_activerecord_con_def_name] := 'MyConnection';
  Result.S[TConfigKey.webmodule_middleware_activerecord_con_def_filename] := '$(AppPath)FDConnectionDefs.ini';
  Result.S[TConfigKey.con_def_filename] := 'FDConnectionDefs.ini';

  // Session middleware defaults
  Result.B[TConfigKey.webmodule_middleware_session_memory] := False;
  Result.B[TConfigKey.webmodule_middleware_session_file] := False;
  Result.B[TConfigKey.webmodule_middleware_session_database] := False;
  Result.I[TConfigKey.webmodule_middleware_session_timeout] := 0;

  // Template helpers
  Result.S[TConfigKey.mustache_helpers_unit_name] := 'MustacheHelpersU';
  Result.S[TConfigKey.templatepro_helpers_unit_name] := 'TemplateProHelpersU';
  Result.S[TConfigKey.webstencils_helpers_unit_name] := 'WebStencilsHelpersU';
end;

function GenerateProject(const AConfig: TJSONObject; const AOutputDir: string): Boolean;
begin
  // The real thing. This used to be a 490-line copy of TDMVCProjectGenerator:
  // the two drifted by construction, and every file the copy did not write
  // (the .env, loggerpro.json, half the view templates) was a template nothing
  // ever rendered. TemplateFolder makes the generator read the .tpro files on
  // disk instead of the copies embedded in the BPL, so this suite tests the
  // templates in the working tree.
  Result := True;
  try
    ForceDirectories(AOutputDir);
    TDMVCProjectGenerator.TemplateFolder := TTestTemplateEngine.GetTemplatePath;
    TDMVCProjectGenerator.Generate(AOutputDir,
      AConfig.S[TConfigKey.program_name], AConfig);
    // SQLite needs the folder to exist before the first connection.
    if AConfig.B[TConfigKey.webmodule_middleware_activerecord] then
      ForceDirectories(TPath.Combine(AOutputDir, 'bin' + PathDelim + 'data'));
  except
    on E: Exception do
    begin
      Result := False;
      Log('ERROR: ' + E.Message);
    end;
  end;
end;

function VerifyExpectedFiles(const AOutputDir: string;
  const AExpected, AForbidden: TArray<string>; out AError: string): Boolean;
var
  LRel: string;
  LAbs: string;
  LMissing, LLeaked: TArray<string>;
begin
  Result := True;
  AError := '';
  LMissing := nil;
  LLeaked := nil;

  for LRel in AExpected do
  begin
    LAbs := TPath.Combine(AOutputDir, LRel.Replace('/', PathDelim));
    if not (TFile.Exists(LAbs) or TDirectory.Exists(LAbs)) then
      LMissing := LMissing + [LRel];
  end;

  for LRel in AForbidden do
  begin
    LAbs := TPath.Combine(AOutputDir, LRel.Replace('/', PathDelim));
    if TFile.Exists(LAbs) or TDirectory.Exists(LAbs) then
      LLeaked := LLeaked + [LRel];
  end;

  if Length(LMissing) > 0 then
  begin
    Result := False;
    AError := 'Missing expected: ' + String.Join(', ', LMissing);
  end;
  if Length(LLeaked) > 0 then
  begin
    Result := False;
    if AError <> '' then
      AError := AError + ' | ';
    AError := AError + 'Unexpected present: ' + String.Join(', ', LLeaked);
  end;
end;

function VerifyContent(const AOutputDir: string;
  const AMustContain, AMustNotContain: TArray<string>; out AError: string): Boolean;
var
  LEntry, LRel, LNeedle, LAbs, LText: string;
  LSep: Integer;
  LFailures: TArray<string>;
begin
  AError := '';
  LFailures := nil;

  for LEntry in AMustContain do
  begin
    LSep := LEntry.IndexOf('|');
    LRel := LEntry.Substring(0, LSep);
    LNeedle := LEntry.Substring(LSep + 1);
    LAbs := TPath.Combine(AOutputDir, LRel.Replace('/', PathDelim));
    if not TFile.Exists(LAbs) then
      LFailures := LFailures + ['no ' + LRel]
    else
    begin
      LText := TFile.ReadAllText(LAbs);
      if not LText.Contains(LNeedle) then
        LFailures := LFailures + [LRel + ' lacks "' + LNeedle + '"'];
    end;
  end;

  for LEntry in AMustNotContain do
  begin
    LSep := LEntry.IndexOf('|');
    LRel := LEntry.Substring(0, LSep);
    LNeedle := LEntry.Substring(LSep + 1);
    LAbs := TPath.Combine(AOutputDir, LRel.Replace('/', PathDelim));
    if not TFile.Exists(LAbs) then
      LFailures := LFailures + ['no ' + LRel]
    else
    begin
      LText := TFile.ReadAllText(LAbs);
      if LText.Contains(LNeedle) then
        LFailures := LFailures + [LRel + ' still has "' + LNeedle + '"'];
    end;
  end;

  Result := Length(LFailures) = 0;
  if not Result then
    AError := 'Content check: ' + String.Join(' | ', LFailures);
end;

// The rule the wizard form enforces on the logging page (TfrmDMVCNewProject): a case
// the form would refuse generates a project nobody can get, and that does not start
function CheckAcceptedByTheForm(const AConfig: TJsonObject): Boolean;
begin
  Result := (AConfig.S[TConfigKey.logging_profile] = TLoggingProfiles.DISABLED) or
    AConfig.B[TConfigKey.logging_appender_console] or AConfig.B[TConfigKey.logging_appender_file] or
    AConfig.B[TConfigKey.logging_appender_jsonl] or AConfig.B[TConfigKey.logging_appender_html] or
    AConfig.B[TConfigKey.logging_appender_odbg] or AConfig.B[TConfigKey.logging_appender_eventlog] or
    AConfig.B[TConfigKey.logging_appender_syslog] or AConfig.B[TConfigKey.logging_exewatch];
end;

procedure RunTest(const ATestCase: TTestCase);
var
  LResult: TTestResult;
  LOutputDir: string;
  LCompileError: string;
  LFileError: string;
begin
  Log('');
  Log('=== Test: ' + ATestCase.Name + ' ===');

  LResult.TestName := ATestCase.Name;
  LResult.GenerationOK := False;
  LResult.CompilationOK := False;
  LResult.FileCheckOK := True; // True by default; flipped on a real check failure
  LResult.ErrorMessage := '';

  LOutputDir := TPath.Combine(GOutputDir, ATestCase.Name);
  // Wipe first: a file left by a previous run satisfies an ExpectedFiles
  // assertion the current templates no longer produce.
  if TDirectory.Exists(LOutputDir) then
    TDirectory.Delete(LOutputDir, True);

  try
    LResult.GenerationOK := GenerateProject(ATestCase.Config, LOutputDir);
    if LResult.GenerationOK then
    begin
      Log('Generation: OK');

      // File-presence assertions (only when the case configured at least one).
      if (Length(ATestCase.ExpectedFiles) > 0) or
         (Length(ATestCase.ForbiddenFiles) > 0) then
      begin
        LResult.FileCheckOK := VerifyExpectedFiles(LOutputDir,
          ATestCase.ExpectedFiles, ATestCase.ForbiddenFiles, LFileError);
        if LResult.FileCheckOK then
          Log('File check: OK')
        else
        begin
          Log('File check: FAILED - ' + LFileError);
          LResult.ErrorMessage := LFileError;
        end;
      end;

      if LResult.FileCheckOK and
         ((Length(ATestCase.MustContain) > 0) or
          (Length(ATestCase.MustNotContain) > 0)) then
      begin
        LResult.FileCheckOK := VerifyContent(LOutputDir,
          ATestCase.MustContain, ATestCase.MustNotContain, LFileError);
        if LResult.FileCheckOK then
          Log('Content check: OK')
        else
        begin
          Log('Content check: FAILED - ' + LFileError);
          LResult.ErrorMessage := LFileError;
        end;
      end;

      // Try to compile if not skipped AND file check passed
      if (not GSkipCompile) and LResult.FileCheckOK and
        ATestCase.Config.B[TConfigKey.mcp_generate] and (GMCPSources = '') then
      begin
        Log('Compilation: SKIPPED (mcp-server-delphi not found, set MCP_SERVER_DELPHI)');
        GMCPNotCompiled := GMCPNotCompiled + [ATestCase.Name];
        LResult.CompilationOK := True;
      end
      else if (not GSkipCompile) and LResult.FileCheckOK and
        ATestCase.Config.B[TConfigKey.logging_exewatch] and (GExeWatchSDK = '') then
      begin
        Log('Compilation: SKIPPED (ExeWatch SDK not found, set EXEWATCH_SDK)');
        LResult.CompilationOK := True;
      end
      else if (not GSkipCompile) and LResult.FileCheckOK then
      begin
        LogVerbose('Compiling...');
        LResult.CompilationOK := CompileProject(LOutputDir, ATestCase.Config.S[TConfigKey.program_name], LCompileError);
        if LResult.CompilationOK then
          Log('Compilation: OK')
        else
        begin
          Log('Compilation: FAILED');
          LResult.ErrorMessage := LCompileError;
          LogVerbose(LCompileError);
        end;
      end
      else if GSkipCompile then
      begin
        Log('Compilation: SKIPPED');
        LResult.CompilationOK := True; // Mark as OK when skipped
      end;
    end
    else
    begin
      Log('Generation: FAILED');
      LResult.ErrorMessage := 'Generation failed';
    end;
  except
    on E: Exception do
    begin
      LResult.ErrorMessage := E.Message;
      Log('ERROR: ' + E.Message);
    end;
  end;

  GTestResults.Add(LResult);
end;

procedure CreateTestCases(ATestCases: TList<TTestCase>);
var
  LTestCase: TTestCase;
begin

  // Test 1: Minimal HTTP Console
  LTestCase.Name := 'minimal_http';
  LTestCase.Config := CreateBaseConfig;
  ATestCases.Add(LTestCase);

  // Test 2: HTTP Console with CRUD
  LTestCase.Name := 'http_with_crud';
  LTestCase.Config := CreateBaseConfig;
  ATestCases.Add(LTestCase);

  // Test 3: HTTP Console with all middleware
  LTestCase.Name := 'http_all_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_analytics] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_trace] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  ATestCases.Add(LTestCase);

  // Test 4: HTTPS Console
  LTestCase.Name := 'https_console';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPS_CONSOLE;
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // Test 5: FastCGI Console
  LTestCase.Name := 'fastcgi_console';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.FASTCGI_CONSOLE;
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '9000';
  ATestCases.Add(LTestCase);

  // Test 6: With Service Container
  LTestCase.Name := 'with_service_container';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_service_container_generate] := True;
  ATestCases.Add(LTestCase);

  // The container is the default: the case without it keeps its coverage
  LTestCase.Name := 'without_service_container';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_service_container_generate] := False;
  ATestCases.Add(LTestCase);

  // the system controllers (route map, configuration) are off unless .env turns them on
  LTestCase := Default(TTestCase);
  LTestCase.Name := 'system_controllers_off_by_default';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.MustContain := ['TestProject.dpr|dotEnv.Env(''dmvc.load_system_controllers'', ''false'')',
    'bin/.env|dmvc.load_system_controllers=false'];
  LTestCase.MustNotContain := ['bin/.env|dmvc.load_system_controllers=true'];
  ATestCases.Add(LTestCase);

  // RESTful preset with no index methods and no views: there is no sample resource,
  // so the generator keeps THomeController with its index actions anyway. A controller
  // project with no controller would have no route and nothing for the menu to wire next to.
  LTestCase := Default(TTestCase);
  LTestCase.Name := 'restful_without_index';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B[TConfigKey.controller_action_filters_generate] := False;
  LTestCase.ExpectedFiles := ['Controllers.HomeU.pas'];
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.AddController(THomeController);',
    'Controllers.HomeU.pas|function Index: String;'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 7: With JSON-RPC
  LTestCase.Name := 'with_jsonrpc';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  ATestCases.Add(LTestCase);

  // Test 8: With WebSocket
  LTestCase.Name := 'with_websocket';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.websocket_generate] := True;
  ATestCases.Add(LTestCase);

  // Test 9: With TemplatePro SSV
  LTestCase.Name := 'with_templatepro_ssv';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  // The scaffold is the minimum to add to: the People example is samples/webapp_htmx_forms,
  // the forms library stays (it is a library)
  LTestCase.ExpectedFiles := ['bin/templates/lib/forms_bootstrap5.tpro', 'bin/templates/home/index.html'];
  LTestCase.ForbiddenFiles := ['PeopleSampleU.pas', 'Controllers.PeoplePagesU.pas', 'PeopleRoutesU.pas',
    'bin/templates/people'];
  LTestCase.MustContain := [
    'bin/templates/home/index.html|https://github.com/danieleteti/delphimvcframework/tree/master/samples/webapp_htmx_forms'];
  LTestCase.MustNotContain := ['Controllers.HomeU.pas|People', 'Controllers.HomeU.pas|PersonRow',
    'EngineConfigU.pas|People', 'bin/templates/baselayout.html|/web/people', 'bin/templates/home/index.html|/web/people',
    'bin/templates/home/index.html|{{:ai_skills_hint}}', 'bin/templates/home/index.html|.claude/skills'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Web Application preset shape: controller-based TemplatePro + HTMX on Indy Direct
  LTestCase.Name := 'indydirect_webapp_htmx';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := ['bin/templates/lib/forms_bootstrap5.tpro', 'bin/templates/home/index.html'];
  LTestCase.ForbiddenFiles := ['PeopleSampleU.pas', 'Controllers.PeoplePagesU.pas', 'bin/templates/people'];
  LTestCase.MustContain := ['bin/templates/home/index.html|hx-get="/web/fragment/clock"',
    'bin/templates/home/index.html|https://github.com/danieleteti/delphimvcframework/tree/master/samples/webapp_htmx_forms',
    'EngineConfigU.pas|AEngine.Use(RedirectHTTPFilter([''/''], ''/web''))',
    'EngineConfigU.pas|AEngine.Use(FileServerBundle(''/static'', lWwwPath))'];
  LTestCase.MustNotContain := ['bin/templates/baselayout.html|/web/people', 'bin/templates/home/index.html|/web/people',
    'EngineConfigU.pas|TMVCRedirectMiddleware', 'EngineConfigU.pas|TMVCStaticFilesMiddleware',
    'EngineConfigU.pas|StaticFilesHTTPFilter'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 10: With Mustache SSV
  LTestCase.Name := 'with_mustache_ssv';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_mustache] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  ATestCases.Add(LTestCase);

  // Test 11: With WebStencils SSV
  LTestCase.Name := 'with_webstencils_ssv';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_webstencils] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  ATestCases.Add(LTestCase);

  // Test 12: With Action Filters and Profiling
  LTestCase.Name := 'with_filters_profiling';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.controller_action_filters_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_actions_profiling_generate] := True;
  ATestCases.Add(LTestCase);

  // Test 13: With SQIDS
  LTestCase.Name := 'with_sqids';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  ATestCases.Add(LTestCase);

  // Test 14: With ActiveRecord Middleware
  LTestCase.Name := 'with_activerecord';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  ATestCases.Add(LTestCase);

  // Test 15: Full featured (all options)
  LTestCase.Name := 'full_featured';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_msheap] := True;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.program_service_container_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_action_filters_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_actions_profiling_generate] := True;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  LTestCase.Config.B[TConfigKey.websocket_generate] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_analytics] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_trace] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  ATestCases.Add(LTestCase);

  // Test 16: HTTPS with WebSocket
  LTestCase.Name := 'https_with_websocket';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPS_CONSOLE;
  LTestCase.Config.B[TConfigKey.websocket_generate] := True;
  ATestCases.Add(LTestCase);

  // Test 17: With Memory Session
  LTestCase.Name := 'with_memory_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_memory] := True;
  ATestCases.Add(LTestCase);

  // Test 18: With File Session
  LTestCase.Name := 'with_file_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_file] := True;
  ATestCases.Add(LTestCase);

  // Test 19: With Database Session (requires ActiveRecord)
  LTestCase.Name := 'with_database_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_database] := True;
  ATestCases.Add(LTestCase);

  // Test 20: With JWT Cookie Authentication
  LTestCase.Name := 'with_jwt';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  ATestCases.Add(LTestCase);

  // Test: JWT with asymmetric signing (RS256) - Bearer
  LTestCase.Name := 'with_jwt_asymmetric';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt_asymmetric] := True;
  ATestCases.Add(LTestCase);

  // Test: JWT with asymmetric signing (RS256) - Cookie (with SSV)
  LTestCase.Name := 'with_jwt_asymmetric_cookie';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt_asymmetric] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B['program.ssv.any'] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  // the cookie bundle, signed with the RS256 signer
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(JWTCookieAuthenticationBundle(lJWTOptions));',
    'EngineConfigU.pas|MVCFramework.Filters.Authentication,', 'EngineConfigU.pas|lJWTOptions.Signer := TRSAJWTSigner.CreateFromFiles(',
    'EngineConfigU.pas|lJWTOptions.Cookie.Secure := dotEnv.Env(''JWT_COOKIE_SECURE'', True);',
    'EngineConfigU.pas|lJWTOptions.ClaimsToCheck := [TJWTCheckableClaim.ExpirationTime, TJWTCheckableClaim.NotBefore, TJWTCheckableClaim.IssuedAt];',
    // a cross-site login is refused: the origins of the site come from .env, and without them the server does not start
    'EngineConfigU.pas|lJWTOptions.LoginAllowedOrigins := dotEnv.Env(''LOGIN_ALLOWED_ORIGINS'', '''').Split(['','']);',
    'EngineConfigU.pas|if Length(lJWTOptions.LoginAllowedOrigins) = 0 then',
    'bin/.env|LOGIN_ALLOWED_ORIGINS=http://localhost:'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|AddMiddleware(UseJWT', 'EngineConfigU.pas|lJWTOptions.Secret',
    'EngineConfigU.pas|AllowedOriginHTTPFilter'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // the same cookie login on a WebModule host
  LTestCase.Name := 'isapi_webapp_jwt_cookie';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B['program.ssv.any'] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := ['WebModuleU.pas|fMVC.Use(JWTCookieAuthenticationBundle(lJWTOptions));',
    'WebModuleU.pas|MVCFramework.Filters.Authentication,',
    'WebModuleU.pas|lJWTOptions.Secret := dotEnv.Env(''JWT_SECRET'');',
    'WebModuleU.pas|lJWTOptions.LoginAllowedOrigins := dotEnv.Env(''LOGIN_ALLOWED_ORIGINS'', '''').Split(['','']);',
    'WebModuleU.pas|if Length(lJWTOptions.LoginAllowedOrigins) = 0 then',
    'WebModuleU.pas|fMVC.Use(FileServerBundle(''/static'', lWwwPath));',
    'bin/.env|LOGIN_ALLOWED_ORIGINS=http://localhost:'];
  LTestCase.MustNotContain := ['WebModuleU.pas|StaticFilesHTTPFilter', 'WebModuleU.pas|AllowedOriginHTTPFilter'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // === Windows Service Tests ===

  // Test 21: Windows Service HTTP Minimal
  LTestCase.Name := 'winservice_http_minimal';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '8080';
  ATestCases.Add(LTestCase);

  // Test 22: Windows Service HTTPS
  LTestCase.Name := 'winservice_https';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // Test 23: Windows Service HTTP with CRUD
  LTestCase.Name := 'winservice_http_crud';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  ATestCases.Add(LTestCase);

  // Test 24: Windows Service HTTPS with all middleware
  LTestCase.Name := 'winservice_https_all_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_analytics] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_trace] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  ATestCases.Add(LTestCase);

  // Test 25: Windows Service with Memory Session
  LTestCase.Name := 'winservice_memory_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_memory] := True;
  ATestCases.Add(LTestCase);

  // Test 26: Windows Service with ActiveRecord
  LTestCase.Name := 'winservice_activerecord';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  ATestCases.Add(LTestCase);

  // Test 27: Windows Service Full Featured
  LTestCase.Name := 'winservice_full_featured';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  LTestCase.Config.B[TConfigKey.program_msheap] := True;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  LTestCase.Config.B[TConfigKey.program_service_container_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_action_filters_generate] := True;
  LTestCase.Config.B[TConfigKey.controller_actions_profiling_generate] := True;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_analytics] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_memory] := True;
  ATestCases.Add(LTestCase);

  // === Indy Direct Tests ===

  // Test 28: Indy Direct minimal
  LTestCase.Name := 'indydirect_minimal';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  ATestCases.Add(LTestCase);

  // Test 29: Indy Direct with CRUD
  LTestCase.Name := 'indydirect_with_crud';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  ATestCases.Add(LTestCase);

  // Test 30: Indy Direct with all middleware
  LTestCase.Name := 'indydirect_all_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_trace] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_analytics] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  // Every middleware that has a filter is generated as the filter; RateLimit has none with the same options
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(CORSHTTPFilter(''*''))',
    'EngineConfigU.pas|AEngine.Use(CompressionHTTPFilter(1024))',
    'EngineConfigU.pas|AEngine.Use(ETagHTTPFilter())',
    'EngineConfigU.pas|AEngine.Use(TraceHTTPFilter())',
    'EngineConfigU.pas|AEngine.Use(AnalyticsHTTPFilter())',
    'EngineConfigU.pas|AEngine.Use(RateLimitHTTPFilter(lRateLimitOptions))'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|TMVCCORSMiddleware', 'EngineConfigU.pas|TMVCCompressionMiddleware',
    'EngineConfigU.pas|TMVCETagMiddleware', 'EngineConfigU.pas|TMVCTraceMiddleware',
    'EngineConfigU.pas|TMVCAnalyticsMiddleware', 'EngineConfigU.pas|TMVCRateLimitMiddleware'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 31: Indy Direct with JSON-RPC
  LTestCase.Name := 'indydirect_jsonrpc';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  ATestCases.Add(LTestCase);

  // Test 32: Indy Direct with session (memory)
  LTestCase.Name := 'indydirect_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_memory] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(MemorySessionHTTPFilter(',
    'EngineConfigU.pas|SessionCookieFlags(dotEnv.Env(''SESSION_COOKIE_SECURE'', True))'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|UseMemorySessionMiddleware'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Indy Direct with a file session
  LTestCase.Name := 'indydirect_file_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_file] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(FileSessionHTTPFilter(',
    'EngineConfigU.pas|SessionCookieFlags(dotEnv.Env(''SESSION_COOKIE_SECURE'', True))'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|UseFileSessionMiddleware'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Indy Direct with ActiveRecord and a database session: both are filters
  LTestCase.Name := 'indydirect_database_session';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_session_database] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(ActiveRecordHTTPFilter(',
    'EngineConfigU.pas|AEngine.Use(DatabaseSessionHTTPFilter(',
    'EngineConfigU.pas|MVCFramework.Filters.ActiveRecord,'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|TMVCActiveRecordMiddleware',
    'EngineConfigU.pas|UseDatabaseSessionMiddleware'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 33: Indy Direct full featured
  LTestCase.Name := 'indydirect_full_featured';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  ATestCases.Add(LTestCase);

  // === HTTP.sys Tests ===

  // Test 34: HTTP.sys minimal
  LTestCase.Name := 'httpsys_minimal';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  ATestCases.Add(LTestCase);

  // Test 35: HTTP.sys with CRUD and middleware
  LTestCase.Name := 'httpsys_with_crud_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  ATestCases.Add(LTestCase);

  // Test 36: HTTP.sys full featured (no websocket - incompatible)
  LTestCase.Name := 'httpsys_full_featured';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  ATestCases.Add(LTestCase);

  // === Indy Direct + Windows Service Tests ===

  // Test 37: Indy Direct as Windows Service (HTTP)
  LTestCase.Name := 'winservice_indydirect_http';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  ATestCases.Add(LTestCase);

  // Test 38: Indy Direct Service with CRUD + middleware
  LTestCase.Name := 'winservice_indydirect_crud_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  ATestCases.Add(LTestCase);

  // Test 39: Indy Direct as Windows Service (HTTPS via TaurusTLS)
  LTestCase.Name := 'winservice_indydirect_https';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // === HTTP.sys + Windows Service Tests ===

  // Test 40: HTTP.sys as Windows Service (HTTP)
  LTestCase.Name := 'winservice_httpsys_http';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  ATestCases.Add(LTestCase);

  // Test 41: HTTP.sys Service with CRUD + middleware
  LTestCase.Name := 'winservice_httpsys_crud_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'http';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  ATestCases.Add(LTestCase);

  // Test 42: HTTP.sys as Windows Service (HTTPS - kernel SSL)
  LTestCase.Name := 'winservice_httpsys_https';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // === Console + HTTPS Tests for new engines ===

  // Test 43: Indy Direct console HTTPS
  LTestCase.Name := 'indydirect_https';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // Test 44: HTTP.sys console HTTPS
  LTestCase.Name := 'httpsys_https';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  ATestCases.Add(LTestCase);

  // === ISAPI tests ===

  // Test 45: ISAPI minimal
  LTestCase.Name := 'isapi_minimal';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  ATestCases.Add(LTestCase);

  // Test 46: ISAPI with CRUD + middleware
  LTestCase.Name := 'isapi_crud_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  ATestCases.Add(LTestCase);

  // ISAPI with API Guard + rate limit: the process-wide state is released in TerminateExtension,
  // before unload (unit finalization runs under the loader lock)
  LTestCase := Default(TTestCase);
  LTestCase.Name := 'isapi_apiguard_ratelimit';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  LTestCase.MustContain := ['TestProject.dpr|ReleaseProcessState;', 'WebModuleU.pas|procedure ReleaseProcessState;',
    'WebModuleU.pas|EnsureProcessState;', 'WebModuleU.pas|(gGuard as TMVCAPIGuard).Shutdown;',
    'WebModuleU.pas|gRateLimitStorage := TMVCInMemoryRateLimitStorage.Create(rlsFixedWindow);'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase); // the cases below expect nothing of the above

  // === Apache module tests ===

  // Test 47: Apache minimal
  LTestCase.Name := 'apache_minimal';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.APACHE;
  ATestCases.Add(LTestCase);

  // Test 48: Apache with CRUD + middleware
  LTestCase.Name := 'apache_crud_middleware';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.APACHE;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  ATestCases.Add(LTestCase);

  // === Minimal API tests (Indy Direct / HTTP.sys / WebBroker console) ===

  // Test 49: Indy Direct + Minimal API + CRUD
  LTestCase.Name := 'indydirect_minimal_api';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  // Minimal mode disables index/action-filters/profile; main controller is skipped.
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  // the admin group is fail-closed: a token of its own in .env, checked by the standard filters
  LTestCase.MustContain := [
    'Routes.RootU.pas|ADMIN_PATH = ''/api/v1/admin'';',
    'Routes.RootU.pas|lAdmin := AGroup.Use(AuthorizeEndpointFilter());',
    'EngineConfigU.pas|api.admin.token is empty',
    'EngineConfigU.pas|AEngine.Use(BearerAuthHTTPFilter(',
    'EngineConfigU.pas|StaticBearerTokens([TPair<string, string>.Create(''admin'', dotEnv.Env(''api.admin.token'', ''''))]),',
    'bin/.env|api.admin.token='];
  LTestCase.MustNotContain := ['Routes.RootU.pas|any Bearer string', 'bin/.env|api.admin.token=' + sLineBreak];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 50: HTTP.sys + Minimal API + CRUD
  LTestCase.Name := 'httpsys_minimal_api';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  ATestCases.Add(LTestCase);

  // Test 51: WebBroker console + Minimal API + CRUD
  LTestCase.Name := 'webbroker_minimal_api';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTP_CONSOLE;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  ATestCases.Add(LTestCase);

  // Test 52: Indy Direct + Minimal API + CRUD + Service Container
  LTestCase.Name := 'indydirect_minimal_api_services';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_service_container_generate] := True;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  ATestCases.Add(LTestCase);

  // Test 53: Indy Direct + Minimal API WebApp (TemplatePro + HTMX)
  LTestCase.Name := 'indydirect_minimal_api_web';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  // Same pages as the controller-based web app (shared views, Routes.RootU instead of
  // a controller) plus the login-protected Admin area
  LTestCase.ExpectedFiles := ['bin/templates/baselayout.html', 'bin/templates/error.html',
    'bin/templates/home/index.html', 'bin/templates/about/index.html',
    'bin/templates/pages/login.html',
    'bin/templates/pages/admin_home.html', 'bin/templates/lib/forms_bootstrap5.tpro'];
  LTestCase.ForbiddenFiles := ['bin/templates/pages/home.html', 'bin/templates/pages/time.html',
    'bin/templates/index.html', 'Controllers.HomeU.pas',
    'PeopleSampleU.pas', 'Controllers.PeoplePagesU.pas', 'PeopleRoutesU.pas', 'bin/templates/people'];
  LTestCase.MustContain := [
    'Routes.RootU.pas|Result := Html(',
    'bin/templates/baselayout.html|href="/web/admin/">Admin</a>',
    'bin/templates/home/index.html|a <code>MapGet</code> to <code>Routes.RootU</code>',
    'bin/templates/home/index.html|https://github.com/danieleteti/delphimvcframework/tree/master/samples/webapp_htmx_forms',
    'bin/templates/pages/login.html|{{import "../lib/forms_bootstrap5.tpro" as f}}',
    'bin/templates/pages/login.html|{{call f.form("/web/login")}}',
    // the admin login is fail-closed: credentials only from .env
    'Routes.RootU.pas|lUser := dotEnv.Env(''ADMIN_USER'');',
    'bin/.env|ADMIN_USER=',
    // the filters of the scaffold are named by their kind
    'Routes.RootU.pas|lAdmin := lWeb.Prefix(''/admin'').Use(RequireLoginEndpointFilter(''/web/login''));',
    'Routes.RootU.pas|.Use(PageDefaultsEndpointFilter());',
    'bin/templates/pages/admin_home.html|<code>RequireLoginEndpointFilter</code>'];
  LTestCase.MustNotContain := ['Routes.RootU.pas|(F.Username = ''admin'') and (F.Password = ''admin'')',
    'Routes.RootU.pas|RequireLogin(', 'Routes.RootU.pas|PageDefaults(',
    'bin/templates/pages/admin_home.html|<code>RequireLogin</code>',
    'bin/templates/baselayout.html|<!--EXTRA_NAV-->',
    'bin/templates/home/index.html|{{:add_page_how}}',
    'bin/templates/home/index.html|/web/people', 'bin/templates/baselayout.html|/web/people',
    'Routes.RootU.pas|People', 'Routes.RootU.pas|PersonRow', 'Routes.RootU.pas|TPeopleQuery'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 54: Indy Direct + Minimal API + full HTTPFilter stack.
  // Verifies the engineconfig.pas.tpro minimal-API block emits
  // Use(...) calls for every supported helper and that the
  // generated code compiles.
  LTestCase.Name := 'indydirect_minimal_api_httpfilters';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  // HTTPFilter helpers — each generates a Use line in
  // EngineConfigU.ConfigureEngine.
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(FileServerBundle(''/static'', lWwwPath));',
    'EngineConfigU.pas|AEngine.Use(CORSHTTPFilter(''*''));', 'EngineConfigU.pas|AEngine.Use(ETagHTTPFilter());',
    'EngineConfigU.pas|lRateLimitOptions.Storage := gRateLimitStorage;',
    'EngineConfigU.pas|AEngine.Use(RateLimitHTTPFilter(lRateLimitOptions));'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 55: Indy Direct + Minimal API WebApp + StaticFiles + ETag +
  // Compression. Reflects the updated ppMinimalAPIWebApp preset which
  // now opts into StaticFiles + ETag via the HTTPFilter wiring.
  LTestCase.Name := 'indydirect_minimal_api_web_full_filters';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_compression] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_etag] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := ['bin/templates/baselayout.html', 'bin/templates/error.html',
    'bin/templates/home/index.html',
    'bin/templates/pages/login.html', 'bin/templates/pages/admin_home.html'];
  LTestCase.ForbiddenFiles := ['bin/templates/people'];
  ATestCases.Add(LTestCase);

  // From here on the case record is reset first: the four assertion arrays are
  // sticky otherwise, and a case that forgets to clear them inherits the previous
  // one's expectations.
  LTestCase := Default(TTestCase);

  // Test 56: ISAPI + TemplatePro views. The WebModule flavor (ISAPI, Apache,
  // Windows Service, FastCGI) must render errors through UseExceptionHandler,
  // not through a hand-rolled handler that puts E.Message on the page.
  LTestCase.Name := 'isapi_webapp_error_handler';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := ['WebModuleU.pas|UseExceptionHandler'];
  LTestCase.MustNotContain := ['WebModuleU.pas|lError := E.Message'];
  ATestCases.Add(LTestCase);

  // The minimal web scaffold on a WebModule host: builds without any People unit
  LTestCase := Default(TTestCase);
  LTestCase.Name := 'apache_webapp_htmx';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.APACHE;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := ['bin/templates/lib/forms_bootstrap5.tpro'];
  LTestCase.ForbiddenFiles := ['PeopleSampleU.pas', 'Controllers.PeoplePagesU.pas', 'bin/templates/people'];
  ATestCases.Add(LTestCase);

  // The minimal web scaffold on a WebModule host: builds without any People unit
  LTestCase := Default(TTestCase);
  LTestCase.Name := 'winservice_webapp_htmx';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.ExpectedFiles := ['bin/templates/lib/forms_bootstrap5.tpro'];
  LTestCase.ForbiddenFiles := ['PeopleSampleU.pas', 'Controllers.PeoplePagesU.pas', 'bin/templates/people'];
  ATestCases.Add(LTestCase);

  // Test 57: Indy Direct + Minimal API + JWT. The combination was never
  // exercised: the JWT units are emitted only for the non-minimal flavor while
  // the middleware call is emitted always. Also pins the two things a minimal
  // API project silently lost: the engine config callback (so the dmvc.* keys
  // in .env are actually read) and a login handler that does not hand out a
  // token to admin/admin.
  LTestCase.Name := 'indydirect_minimal_api_jwt';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := [
    // one bundle on the admin group: the check on the group, the login on the engine
    'Routes.RootU.pas|lAdmin := AGroup.Use(JWTAuthenticationBundle(lJWTOptions));',
    'Routes.RootU.pas|lJWTOptions.LoginURL := ''/api/v1/admin/login'';',
    'Routes.RootU.pas|lJWTOptions.Secret := dotEnv.Env(''JWT_SECRET'');',
    'Routes.RootU.pas|MVCFramework.Filters.Authentication,',
    'TestProject.dpr|expose_server_signature',
    'bin/.env|dmvc.expose_x_powered_by=false'];
  // the JWT bundle guards the admin group: no static token, nothing of the login left in EngineConfigU
  LTestCase.MustNotContain := ['AuthenticationU.pas|UserName.Equals(Password)', 'bin/.env|api.admin.token',
    'EngineConfigU.pas|api.admin.token', 'Routes.RootU.pas|ADMIN_PATH', 'EngineConfigU.pas|/api/v1/admin/login',
    'EngineConfigU.pas|AuthenticationBundle', 'EngineConfigU.pas|MVCFramework.JWT', 'EngineConfigU.pas|JWTLogin'];
  ATestCases.Add(LTestCase);

  // Test 58: Indy Direct over HTTPS. The .env must carry the certificate keys
  // the generated .dpr reads, otherwise the project cannot start.
  LTestCase.Name := 'indydirect_https_env';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.S[TConfigKey.program_default_server_port] := '443';
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := [
    'bin/.env|https.cert.privkey',
    'bin/.env|https.cert.cacert'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);

  // Test 59: TemplatePro views. Dynamic includes ({{include @(expr)}}) must be
  // confined to the views folder, resolved with the same key and rule the
  // framework uses for TMVCConfigKey.ViewPath, so that a file name built from
  // request data cannot read files outside it.
  LTestCase.Name := 'templatepro_include_root';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := [
    'TemplateProHelpersU.pas|dotEnv.Env(''dmvc.view_path'', TPath.Combine(AppPath, ''templates''))',
    'TemplateProHelpersU.pas|CompiledTemplate.IncludeRootPath := lViewPath;'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 60: TemplatePro views get the forms library (bin/templates/lib), copied
  // verbatim: it is a runtime TemplatePro file, not a wizard template.
  LTestCase.Name := 'templatepro_forms_library';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.ExpectedFiles := ['bin/templates/lib/forms_bootstrap5.tpro'];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := [
    'bin/templates/lib/forms_bootstrap5.tpro|{{macro input(',
    'bin/templates/lib/forms_bootstrap5.tpro|{{:model|attr,f.FieldName}}'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 61: ActiveRecord + TemplatePro views: the ActiveRecord field metadata
  // unit is used, so {{for f in entity.@@fields}} and the forms library follow the mapping.
  LTestCase.Name := 'templatepro_activerecord_fields';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_activerecord] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := [
    'EngineConfigU.pas|MVCFramework.View.Renderers.TemplatePro.ActiveRecord,'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // === API documentation option (OpenAPI 3 + Swagger UI downloaded at generation) ===

  // Test 62: controller project, option ON. Swagger middleware with OpenAPI 3,
  // MVCSwag attributes on the sample controller, Swagger UI in bin\www\swagger
  // with the initializer pointing at /openapi.json. Real download.
  LTestCase.Name := 'indydirect_openapi_controllers';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.program_openapi] := True;
  LTestCase.ExpectedFiles := ['bin/www/swagger/index.html', 'bin/www/swagger/index.css',
    'bin/www/swagger/swagger-ui-bundle.js', 'bin/www/swagger/swagger-ui-standalone-preset.js',
    'bin/www/swagger/swagger-ui.css', 'bin/www/swagger/swagger-initializer.js',
    'bin/www/swagger/LICENSE', 'bin/www/swagger/NOTICE'];
  LTestCase.ForbiddenFiles := ['bin/www/swagger/README-swagger-ui.txt',
    'bin/www/swagger/swagger-ui.js', 'bin/www/swagger/swagger-ui-es-bundle.js',
    'bin/www/swagger/swagger-ui-es-bundle-core.js'];
  LTestCase.MustContain := [
    'EngineConfigU.pas|AEngine.Use(SwaggerHTTPFilter(AEngine, lSwaggerInfo, ''/openapi.json''',
    'EngineConfigU.pas|MVCFramework.Filters.Swagger,',
    'TestProject.dpr|LogI(''API documentation (Swagger UI): http://localhost:'' + APort.ToString + ''/swagger/'');',
    'EngineConfigU.pas|ssvOpenAPI3',
    'EngineConfigU.pas|AEngine.Use(StaticFilesHTTPFilter(lSwaggerUIOptions))',
    'EngineConfigU.pas|if dotEnv.Env(''dmvc.openapi.enabled'', False) then',
    'bin/.env|dmvc.openapi.enabled=true',
    'bin/www/swagger/swagger-initializer.js|url: "/openapi.json"'];
  LTestCase.MustNotContain := ['bin/www/swagger/swagger-initializer.js|petstore',
    'bin/.env|JWT_SECRET='#13#10]; // the wizard writes a generated key
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 63: same controller project, option OFF: nothing of the above.
  LTestCase.Name := 'indydirect_openapi_off';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_openapi] := False;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := ['bin/www/swagger'];
  LTestCase.MustContain := [];
  LTestCase.MustNotContain := ['EngineConfigU.pas|Swagger', 'Controllers.HomeU.pas|MVCSwag',
    'bin/.env|dmvc.openapi'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 64: WebModule flavor (ISAPI), option ON: the same wiring in WebModuleU.
  LTestCase.Name := 'isapi_openapi';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_staticfiles] := True;
  LTestCase.Config.B[TConfigKey.program_openapi] := True;
  LTestCase.ExpectedFiles := ['bin/www/swagger/index.html'];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := ['WebModuleU.pas|ssvOpenAPI3',
    'WebModuleU.pas|MVCFramework.Filters.Swagger,',
    'WebModuleU.pas|fMVC.Use(StaticFilesHTTPFilter(lSwaggerUIOptions))',
    'WebModuleU.pas|if dotEnv.Env(''dmvc.openapi.enabled'', False) then',
    'bin/.env|dmvc.openapi.enabled=true'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 65: Minimal API, option ON: native OpenAPIHTTPFilter() filter, route metadata,
  // no Swagger middleware.
  LTestCase.Name := 'indydirect_minimal_api_openapi';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.Config.B[TConfigKey.program_openapi] := True;
  LTestCase.ExpectedFiles := ['bin/www/swagger/index.html', 'bin/www/swagger/swagger-initializer.js'];
  LTestCase.ForbiddenFiles := ['bin/www/swagger/README-swagger-ui.txt'];
  LTestCase.MustContain := [
    'EngineConfigU.pas|AEngine.Use(OpenAPIHTTPFilter(AEngine, lOpenAPIInfo, ''/openapi.json''))',
    'EngineConfigU.pas|MVCFramework.Filters.OpenAPI,',
    'TestProject.dpr|LogI(''API documentation (Swagger UI): http://localhost:'' + APort.ToString + ''/swagger/'');',
    'EngineConfigU.pas|AEngine.Use(StaticFilesHTTPFilter(lSwaggerUIOptions))',
    'EngineConfigU.pas|if dotEnv.Env(''dmvc.openapi.enabled'', False) then',
    'bin/.env|dmvc.openapi.enabled=true',
    'Routes.RootU.pas|.WithTags(''Hello'')',
    'Routes.RootU.pas|.WithSummary(''Example route'')',
    'bin/www/swagger/swagger-initializer.js|url: "/openapi.json"'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|Use(SwaggerHTTPFilter('];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 66: controller project with Sqids and the option ON. The ($ID:sqids)
  // route lived in the People demo, gone: what stays is the setup, which must
  // compile next to the OpenAPI middleware.
  LTestCase.Name := 'indydirect_openapi_sqids';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_sqids] := True;
  LTestCase.Config.B[TConfigKey.program_openapi] := True;
  LTestCase.ExpectedFiles := ['bin/www/swagger/index.html'];
  LTestCase.ForbiddenFiles := [];
  LTestCase.MustContain := ['TestProject.dpr|TMVCSqids.SQIDS_ALPHABET := dotEnv.Env(''dmvc.sqids.alphabet''',
    'EngineConfigU.pas|AEngine.Use(SwaggerHTTPFilter(AEngine'];
  LTestCase.MustNotContain := [];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Test 67: Minimal API, option OFF.
  LTestCase.Name := 'indydirect_minimal_api_openapi_off';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.Config.B[TConfigKey.program_openapi] := False;
  LTestCase.ExpectedFiles := [];
  LTestCase.ForbiddenFiles := ['bin/www/swagger'];
  LTestCase.MustContain := [];
  LTestCase.MustNotContain := ['EngineConfigU.pas|OpenAPI', 'Routes.RootU.pas|WithSummary',
    'bin/.env|dmvc.openapi'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // AI agent files off (the default): nothing of it is generated
  LTestCase.Name := 'indydirect_ai_skills_off';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.ForbiddenFiles := ['AGENTS.md', 'CLAUDE.md', 'GEMINI.md', 'update_ai_skills.bat', '.claude'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|ExeWatch', 'BootConfigU.pas|ExeWatch', 'bin/.env|exewatch'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // REST controllers: the core skills only
  LTestCase.Name := 'indydirect_ai_skills_rest';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.ExpectedFiles := ['AGENTS.md', 'CLAUDE.md', 'GEMINI.md', 'update_ai_skills.bat',
    '.claude/skills/VERSION', '.claude/skills/delphi/SKILL.md', '.claude/skills/delphi-code-smells/SKILL.md',
    '.claude/skills/dmvcframework/SKILL.md', '.claude/skills/dmvcframework/reference/activerecord.md',
    '.claude/skills/dmvcframework-security/SKILL.md', '.claude/skills/dmvcframework-testing/SKILL.md',
    '.claude/skills/delphi-firedac/SKILL.md', '.claude/skills/delphi-testing/SKILL.md',
    '.claude/skills/delphi-build/SKILL.md', '.claude/skills/delphi-build/scripts/build.bat',
    '.claude/skills/delphi-security/SKILL.md', '.claude/skills/exewatch-delphi/SKILL.md'];
  LTestCase.ForbiddenFiles := ['.claude/skills/dmvcframework-minimal-api', '.claude/skills/dmvcframework-webapp',
    '.claude/skills/dmvcframework-ui', '.claude/skills/htmx-skill', '.claude/skills/dmvcframework-jsonrpc',
    '.claude/skills/dmvcframework-mcp'];
  LTestCase.MustContain := ['CLAUDE.md|@AGENTS.md', 'GEMINI.md|@AGENTS.md',
    'AGENTS.md|DelphiMVCFramework ' + AISkillsDMVCVersion + ' project',
    'AGENTS.md|<!-- delphi-local-sources -->',
    'AGENTS.md|DelphiMVCFramework checkout: ' + AISkillsLocalDMVC + '   (sources/ + samples/)',
    'AGENTS.md|`.claude/skills/dmvcframework/SKILL.md` - controllers',
    'AGENTS.md|`.claude/skills/dmvcframework-security/SKILL.md`',
    'AGENTS.md|DelphiMVCFramework ' + AISkillsLine + '.x',
    'update_ai_skills.bat|set "REF=' + AISkillsRef + '"',
    'update_ai_skills.bat|set "SKILLS=delphi delphi-code-smells dmvcframework dmvcframework-security dmvcframework-testing delphi-firedac delphi-testing delphi-build delphi-security exewatch-delphi"',
    '.claude/skills/VERSION|' + AISkillsLine];
  LTestCase.MustNotContain := ['AGENTS.md|dmvcframework-webapp', 'AGENTS.md|{{', 'update_ai_skills.bat|{{',
    'AGENTS.md|dmvcframework-mcp', 'update_ai_skills.bat|dmvcframework-mcp', 'AGENTS.md|MCP server'];
  // $(BDS) is set only when a Delphi install was found (not with --skip-compile)
  if AISkillsLocalDelphiSource <> '' then
    LTestCase.MustContain := LTestCase.MustContain +
      ['AGENTS.md|Delphi RTL/VCL source: ' + AISkillsLocalDelphiSource]
  else
    LTestCase.MustNotContain := LTestCase.MustNotContain + ['AGENTS.md|Delphi RTL/VCL source:'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // ExeWatch is a LoggerPro appender like the others: the key from .env, a customer id by default, nothing else in the engine
  LTestCase.Name := 'indydirect_exewatch';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.logging_exewatch] := True;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.MustContain := [
    'BootConfigU.pas|lExeWatchOn := dotEnv.Env(''exewatch.apikey'', '''').StartsWith(''ew_'');',
    'BootConfigU.pas|lBuilder := WithExeWatch(lBuilder)',
    'BootConfigU.pas|.WithCustomerId(dotEnv.Env(''exewatch.customerid'', ''TestProject''))',
    'BootConfigU.pas|.WithAppVersion(dotEnv.Env(''exewatch.appversion'', ''1.0.0''))',
    'BootConfigU.pas|LogW(''ExeWatch is off: put your API key in .env (exewatch.apikey)'');',
    'bin/.env|exewatch.apikey=', 'bin/.env|exewatch.customerid=TestProject', 'bin/.env|exewatch.appversion=1.0.0',
    'AGENTS.md|is a LoggerPro appender here', 'AGENTS.md|`exewatch.apikey` in `bin\.env`', 'AGENTS.md|`EW.xxx`'];
  LTestCase.MustNotContain := ['bin/.env|REPLACE_WITH_YOUR_EXEWATCH_API_KEY', 'EngineConfigU.pas|ExeWatch',
    'BootConfigU.pas|{{', 'BootConfigU.pas|not in loggerpro.json', 'AGENTS.md|ExeWatchBundle'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // With the JSON profile the appender is added by code after the file (the file is committed, the key is not):
  // loggerpro.json has nothing of it, and the code says why
  LTestCase.Name := 'indydirect_exewatch_json';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.logging_profile] := TLoggingProfiles.JSON_CONFIG;
  LTestCase.Config.B[TConfigKey.logging_exewatch] := True;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.MustContain := [
    'BootConfigU.pas|BuilderFromJSONFile(lConfigFile)',
    'BootConfigU.pas|lExeWatchOn := dotEnv.Env(''exewatch.apikey'', '''').StartsWith(''ew_'');',
    'BootConfigU.pas|// The appender is added here and not in loggerpro.json: the file is committed, the key must stay in .env.',
    'BootConfigU.pas|LogW(''ExeWatch is off: put your API key in .env (exewatch.apikey)'');',
    'bin/.env|exewatch.apikey=', 'bin/.env|exewatch.customerid=TestProject', 'AGENTS.md|`exewatch.apikey` in `bin\.env`'];
  LTestCase.MustNotContain := ['bin/loggerpro.json|ExeWatch', 'bin/loggerpro.json|REPLACE_WITH', 'BootConfigU.pas|{{'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // The same in a web module project (ISAPI, Apache, WebBroker): the engine is not touched there either
  LTestCase.Name := 'isapi_exewatch';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'webbroker';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.logging_exewatch] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.MustContain := ['BootConfigU.pas|lBuilder := WithExeWatch(lBuilder)', 'bin/.env|exewatch.customerid=TestProject'];
  LTestCase.MustNotContain := ['WebModuleU.pas|ExeWatch', 'BootConfigU.pas|{{'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Minimal API web app with HTMX: + minimal-api, webapp, ui, htmx
  LTestCase.Name := 'indydirect_ai_skills_minimal_web';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.B[TConfigKey.program_htmx] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.ExpectedFiles := ['.claude/skills/dmvcframework-minimal-api/SKILL.md',
    '.claude/skills/dmvcframework-webapp/SKILL.md', '.claude/skills/dmvcframework-ui/SKILL.md',
    '.claude/skills/htmx-skill/SKILL.md', '.claude/skills/dmvcframework/SKILL.md'];
  LTestCase.ForbiddenFiles := ['.claude/skills/dmvcframework-jsonrpc'];
  LTestCase.MustContain := ['AGENTS.md|`.claude/skills/htmx-skill/SKILL.md`',
    'update_ai_skills.bat|dmvcframework-minimal-api dmvcframework-webapp dmvcframework-ui htmx-skill',
    'bin/templates/home/index.html|The AI skills in <code>.claude/skills</code>'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // JSON-RPC: + jsonrpc
  LTestCase.Name := 'indydirect_ai_skills_jsonrpc';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.jsonrpc_generate] := True;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.ExpectedFiles := ['.claude/skills/dmvcframework-jsonrpc/SKILL.md'];
  LTestCase.ForbiddenFiles := ['.claude/skills/dmvcframework-webapp', '.claude/skills/htmx-skill'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // MCP Server preset: + mcp, from the real branch zip
  LTestCase.Name := 'mcp_preset_ai_skills';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.Config.B[TConfigKey.program_ai_skills] := True;
  LTestCase.ExpectedFiles := ['.claude/skills/dmvcframework-mcp/SKILL.md', '.claude/skills/dmvcframework/SKILL.md',
    'Tools.SampleU.pas'];
  LTestCase.ForbiddenFiles := ['.claude/skills/dmvcframework-jsonrpc', '.claude/skills/dmvcframework-webapp'];
  LTestCase.MustContain := ['AGENTS.md|`.claude/skills/dmvcframework-mcp/SKILL.md` - MCP tools',
    'update_ai_skills.bat|delphi-security exewatch-delphi dmvcframework-mcp"',
    '.claude/skills/dmvcframework-mcp/SKILL.md|name: dmvcframework-mcp',
    'AGENTS.md|Skill: `dmvcframework-mcp`.',
    'AGENTS.md|- Develop from this folder; use the MCP server from `bin\`',
    'AGENTS.md|talk to `bin\TestProject.exe --transport stdio` directly'];
  LTestCase.MustNotContain := ['AGENTS.md|{{'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // === MCP (mcp-server-delphi) ===

  // The "MCP Server" preset: no controller, the three providers, both transports
  LTestCase.Name := 'mcp_preset';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Resources.SampleU.pas', 'Prompts.SampleU.pas', 'bin/.mcp.json', 'bin/opencode.json'];
  // in bin\: a client started in the project folder would run the exe and lock it
  LTestCase.ForbiddenFiles := ['Controllers.HomeU.pas', 'AuthenticationU.pas', 'bin/loggerpro.stdio.json',
    '.mcp.json', 'opencode.json'];
  LTestCase.MustContain := [
    'TestProject.dpr|Tools.SampleU in ''Tools.SampleU.pas''',
    'TestProject.dpr|MVCFramework.MCP.TransportConf',
    'TestProject.dpr|if MCPTransportIsStdio then' + sLineBreak + '      RunMCPStdio',
    'TestProject.dpr|SetCurrentDir(AppPath)',
    'TestProject.dpr|  MCPDefaultTransportStdio;',
    'TestProject.dpr|ExitCode := 1;',
    'EngineConfigU.pas|TMCPServer.Instance.ServerName := ''TestProject'';',
    'EngineConfigU.pas|mcp.auth.token is empty',
    'TestProject.dpr|RunAndWait(APort, dotEnv.Env(''mcp.http.host'', ''localhost''))',
    'EngineConfigU.pas|BearerAuthHTTPFilter(',
    'EngineConfigU.pas|StaticBearerTokens([TPair<string, string>.Create(''TestProject'', dotEnv.Env(''mcp.auth.token'', ''''))])',
    'EngineConfigU.pas|TMCPServer.Instance.AllowedOrigins := dotEnv.Env(''mcp.allowed_origins'', '''').Split(['',''])',
    'EngineConfigU.pas|AEngine.Use(AllowedMethodsHTTPFilter([httpPOST, httpDELETE], MCP_ENDPOINT));',
    'EngineConfigU.pas|AEngine.AddController(TMCPSessionController)',
    'EngineConfigU.pas|TMCPServer.Instance.CreatePublishedEndpoint',
    'BootConfigU.pas|if not MCPTransportIsStdio then',
    'bin/.env|mcp.auth.token=', 'bin/.env|mcp.allowed_origins=', 'bin/.env|mcp.http.host=localhost',
    'bin/.mcp.json|"command": ".\\TestProject.exe"', 'bin/.mcp.json|"--transport", "stdio"',
    'bin/opencode.json|"type": "local"', 'bin/opencode.json|"command": [".\\TestProject.exe", "--transport", "stdio"]'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|THomeController', 'EngineConfigU.pas|RegisterFromEngine',
    'TestProject.dpr|Controllers.HomeU', 'bin/.env|mcp.auth.token=' + sLineBreak, 'bin/.mcp.json|{{',
    'bin/opencode.json|{{'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // The checkboxes on a REST project: /mcp next to the controllers, plus the bridge
  LTestCase.Name := 'indydirect_mcp_rest_bridge';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_bridge] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Resources.SampleU.pas', 'Prompts.SampleU.pas',
    'Controllers.HomeU.pas'];
  LTestCase.ForbiddenFiles := ['.mcp.json', 'opencode.json'];
  LTestCase.MustContain := [
    'EngineConfigU.pas|TMCPBridgeOptions.Create.ExcludeMethods([httpDELETE])',
    'EngineConfigU.pas|AEngine.AddController(THomeController)',
    'TestProject.dpr|lServer.RunAndWait(APort);'];
  // stdio is the default only in the "MCP Server" preset
  LTestCase.MustContain := LTestCase.MustContain + ['TestProject.dpr|Resources.SampleU'];
  LTestCase.MustNotContain := ['bin/.env|mcp.http.host', 'TestProject.dpr|MCPDefaultTransportStdio'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // stdio asked for outside the "MCP Server" type: dropped, the console stays the program's own
  LTestCase.Name := 'indydirect_mcp_stdio_needs_the_preset';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Controllers.HomeU.pas'];
  LTestCase.ForbiddenFiles := ['.mcp.json', 'opencode.json'];
  LTestCase.MustNotContain := ['TestProject.dpr|MCPTransportIsStdio', 'TestProject.dpr|RunMCPStdio',
    'TestProject.dpr|MVCFramework.MCP.Stdio', 'BootConfigU.pas|MCPTransportIsStdio'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // HTTP only: no stdio code, no .mcp.json
  LTestCase.Name := 'indydirect_mcp_http_only';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Resources.SampleU.pas', 'Prompts.SampleU.pas'];
  LTestCase.ForbiddenFiles := ['.mcp.json', 'opencode.json', 'bin/.mcp.json', 'bin/opencode.json'];
  LTestCase.MustNotContain := ['TestProject.dpr|MCPTransportIsStdio', 'TestProject.dpr|RunMCPStdio',
    'BootConfigU.pas|MCPTransportIsStdio'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // The other two console hosts
  LTestCase.Name := 'httpsys_mcp';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.MustContain := ['TestProject.dpr|RunMCPStdio', 'TestProject.dpr|CreateHttpSys'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'webbroker_mcp';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_bridge] := True;
  LTestCase.MustContain := ['TestProject.dpr|CreateWebBroker', 'EngineConfigU.pas|RegisterFromEngine'];
  LTestCase.MustNotContain := ['TestProject.dpr|RunMCPStdio'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // The preset on the WebBroker console host
  LTestCase.Name := 'webbroker_mcp_preset';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.ForbiddenFiles := ['Controllers.HomeU.pas'];
  LTestCase.MustContain := ['TestProject.dpr|RunAndWait(APort, dotEnv.Env(''mcp.http.host'', ''localhost''))'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // JWT bearer middleware: it authenticates /mcp, no static token
  LTestCase.Name := 'indydirect_mcp_jwt';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|// the JWT filters below authenticate /mcp', 'EngineConfigU.pas|AEngine.Use(AllowedMethodsHTTPFilter([httpPOST, httpDELETE], MCP_ENDPOINT));',
    'AuthenticationU.pas|MVCFramework.JSONRPC.TMVCJSONRPCPublisher',
    'AuthenticationU.pas|MVCFramework.MCP.Server.TMCPSessionController'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|BearerAuthHTTPFilter', 'bin/.env|mcp.auth.token',
    'TestProject.dpr|mcp.auth.token'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // JWT without MCP: the authentication handler is what it was
  LTestCase.Name := 'indydirect_jwt_no_mcp';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.MustContain := ['AuthenticationU.pas|AuthenticationRequired := False;',
    'EngineConfigU.pas|AEngine.Use(JWTAuthenticationBundle(lJWTOptions));', 'EngineConfigU.pas|MVCFramework.Filters.Authentication,',
    'EngineConfigU.pas|lJWTOptions.Secret := dotEnv.Env(''JWT_SECRET'');',
    'EngineConfigU.pas|lJWTOptions.ClaimsToCheck := [TJWTCheckableClaim.ExpirationTime, TJWTCheckableClaim.NotBefore, TJWTCheckableClaim.IssuedAt];'];
  // a session key named like a claim of the middleware makes every login fail
  LTestCase.MustNotContain := ['EngineConfigU.pas|AddMiddleware(', 'EngineConfigU.pas|MVCFramework.Middleware.JWT',
    'AuthenticationU.pas|TMCPSessionController', 'EngineConfigU.pas|MCP',
    'TestProject.dpr|MCP', 'bin/.env|mcp.', 'AuthenticationU.pas|AddOrSetValue(''username''',
    'AuthenticationU.pas|AddOrSetValue(''roles'''];
  LTestCase.ForbiddenFiles := ['Tools.SampleU.pas', '.mcp.json', 'opencode.json'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // A web app with the JWT cookie: the cookie does not reach /mcp, so the static token stays
  LTestCase.Name := 'indydirect_mcp_webapp_jwt_cookie';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_ssv_templatepro] := True;
  LTestCase.Config.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML';
  LTestCase.Config.B[TConfigKey.webmodule_middleware_jwt] := True;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|BearerAuthHTTPFilter', 'bin/.env|mcp.auth.token=',
    'AuthenticationU.pas|AuthenticationRequired := False;'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Minimal API: /mcp next to the lambda routes; the bridge reads controllers, so it is dropped
  LTestCase.Name := 'indydirect_minimal_api_mcp';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_bridge] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Routes.RootU.pas'];
  LTestCase.MustContain := ['EngineConfigU.pas|AllowedMethodsHTTPFilter'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|RegisterFromEngine'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // HTTPS: the bridge calls plain HTTP, so it is dropped
  LTestCase.Name := 'indydirect_mcp_https_no_bridge';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.program_server_protocol] := 'https';
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_bridge] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|AllowedMethodsHTTPFilter'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|RegisterFromEngine'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // stdio and the logging profiles: fluent with the console only gets a file in stdio mode
  LTestCase.Name := 'mcp_stdio_log_console_only';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.logging_appender_file] := False;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.MustContain := ['BootConfigU.pas|LoggerPro.FileAppender',
    'BootConfigU.pas|if MCPTransportIsStdio then' + sLineBreak + '    lBuilder := lBuilder.WriteToFile'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // JSON profile: a second configuration file without the console appender
  LTestCase.Name := 'mcp_stdio_log_json';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.logging_profile] := TLoggingProfiles.JSON_CONFIG;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.ExpectedFiles := ['bin/loggerpro.json', 'bin/loggerpro.stdio.json'];
  LTestCase.MustContain := ['bin/loggerpro.json|"type": "Console"', 'bin/loggerpro.stdio.json|"type": "File"',
    'BootConfigU.pas|loggerpro.stdio.json'];
  LTestCase.MustNotContain := ['bin/loggerpro.stdio.json|Console'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'mcp_stdio_log_json_console_only';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.logging_profile] := TLoggingProfiles.JSON_CONFIG;
  LTestCase.Config.B[TConfigKey.logging_appender_file] := False;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.MustContain := ['bin/loggerpro.stdio.json|"type": "File"'];
  LTestCase.MustNotContain := ['bin/loggerpro.stdio.json|Console', 'bin/loggerpro.json|"type": "File"'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'mcp_stdio_log_disabled';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.S[TConfigKey.logging_profile] := TLoggingProfiles.DISABLED;
  LTestCase.Config.B[TConfigKey.logging_appender_console] := False;
  LTestCase.Config.B[TConfigKey.logging_appender_file] := False;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // A Windows service has ConfigureEngine, so it gets /mcp; it has no stdin, so no stdio
  LTestCase.Name := 'winservice_indydirect_mcp';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.ExpectedFiles := ['Tools.SampleU.pas', 'Resources.SampleU.pas', 'Prompts.SampleU.pas'];
  LTestCase.ForbiddenFiles := ['.mcp.json', 'opencode.json', 'bin/.mcp.json', 'bin/opencode.json'];
  LTestCase.MustContain := ['TestProject.dpr|Tools.SampleU in ''Tools.SampleU.pas''', 'EngineConfigU.pas|AllowedMethodsHTTPFilter'];
  LTestCase.MustNotContain := ['TestProject.dpr|TransportConf', 'BootConfigU.pas|MCPTransportIsStdio'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // The preset as a Windows service: HTTP only, and still on the address of .env
  LTestCase.Name := 'winservice_indydirect_mcp_preset';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.ForbiddenFiles := ['.mcp.json', 'opencode.json', 'Controllers.HomeU.pas'];
  LTestCase.MustContain := ['ServiceU.pas|fServer.Listen(lPort, dotEnv.Env(''mcp.http.host'', ''localhost''));',
    'bin/.env|mcp.http.host=localhost', 'EngineConfigU.pas|TMCPServer.Instance.ServerName := ''TestProject'';'];
  LTestCase.MustNotContain := ['ServiceU.pas|fServer.Listen(lPort);', 'TestProject.dpr|MCPDefaultTransportStdio',
    'bin/.env|stdin/stdout'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'winservice_httpsys_mcp_preset';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'httpsys';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.MustContain := ['ServiceU.pas|fServer.Listen(lPort, dotEnv.Env(''mcp.http.host'', ''localhost''));'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // Project types configured in a web module: the option is ignored, the output is what it was
  LTestCase.Name := 'isapi_mcp_ignored';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.mcp_generate] := True;
  LTestCase.Config.B[TConfigKey.mcp_stdio] := True;
  LTestCase.Config.B[TConfigKey.mcp_bridge] := True;
  LTestCase.Config.B[TConfigKey.mcp_standalone] := True;
  LTestCase.ExpectedFiles := ['Controllers.HomeU.pas'];
  LTestCase.ForbiddenFiles := ['Tools.SampleU.pas', '.mcp.json', 'opencode.json'];
  LTestCase.MustNotContain := ['TestProject.dpr|MCP', 'WebModuleU.pas|MCP', 'bin/.env|mcp.'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // API Guard: opt-in, off in every preset; an HTTP filter, so the same line in controller and Minimal API projects
  LTestCase.Name := 'indydirect_apiguard_off';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.MustNotContain := ['EngineConfigU.pas|APIGuard'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'indydirect_apiguard';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_cors] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|MVCFramework.Filters.APIGuard,',
    'EngineConfigU.pas|gGuard := TMVCAPIGuard.Create;', 'EngineConfigU.pas|AEngine.Use(APIGuardHTTPFilter(gGuard));',
    'EngineConfigU.pas|gGuard.Scan.Configure', 'EngineConfigU.pas|gGuard.AddWhitelistIP', 'EngineConfigU.pas|gGuard.UseClientIp := True;'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|lGuard'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'indydirect_minimal_api_apiguard';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_server_engine] := 'indydirect';
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
  LTestCase.Config.B[TConfigKey.program_minimal_api] := True;
  LTestCase.Config.B[TConfigKey.controller_index_methods_generate] := False;
  LTestCase.Config.B['controller.main.generate'] := False;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|EnsureProcessState;', 'EngineConfigU.pas|gGuard := TMVCAPIGuard.Create;', 'EngineConfigU.pas|AEngine.Use(APIGuardHTTPFilter(gGuard));',
    'EngineConfigU.pas|gGuard.Scan.Configure', 'EngineConfigU.pas|gGuard.AddWhitelistIP', 'EngineConfigU.pas|gGuard.UseClientIp := True;'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'isapi_apiguard';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  // one guard per process: WebBroker creates one web module (so one engine) per concurrent request
  LTestCase.MustContain := ['WebModuleU.pas|MVCFramework.Filters.APIGuard,',
    'WebModuleU.pas|gGuard := TMVCAPIGuard.Create;', 'WebModuleU.pas|fMVC.Use(APIGuardHTTPFilter(gGuard));',
    'WebModuleU.pas|gGuard.Scan.Configure', 'WebModuleU.pas|gGuard.AddWhitelistIP', 'WebModuleU.pas|gGuard.UseClientIp := True;',
    'WebModuleU.pas|initialization', 'WebModuleU.pas|gGuard := nil;',
    'WebModuleU.pas|EnsureProcessState;', 'WebModuleU.pas|(gGuard as TMVCAPIGuard).Shutdown;'];
  LTestCase.MustNotContain := ['WebModuleU.pas|lGuard'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  LTestCase.Name := 'isapi_apiguard_ratelimit';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  LTestCase.MustContain := ['WebModuleU.pas|fMVC.Use(APIGuardHTTPFilter(gGuard));',
    'WebModuleU.pas|gRateLimitStorage := TMVCInMemoryRateLimitStorage.Create(rlsFixedWindow);',
    'WebModuleU.pas|lRateLimitOptions.Storage := gRateLimitStorage;', 'WebModuleU.pas|gRateLimitStorage := nil;'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);

  // console WebBroker: ConfigureEngine runs once per web module, so the same rule applies to EngineConfigU
  LTestCase.Name := 'webbroker_console_apiguard_ratelimit';
  LTestCase.Config := CreateBaseConfig;
  LTestCase.Config.S[TConfigKey.program_type] := TProgramTypes.HTTP_CONSOLE;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_apiguard] := True;
  LTestCase.Config.B[TConfigKey.webmodule_middleware_ratelimit] := True;
  LTestCase.MustContain := ['EngineConfigU.pas|AEngine.Use(APIGuardHTTPFilter(gGuard));',
    'EngineConfigU.pas|gGuard := TMVCAPIGuard.Create;',
    'EngineConfigU.pas|gRateLimitStorage := TMVCInMemoryRateLimitStorage.Create(rlsFixedWindow);',
    'EngineConfigU.pas|lRateLimitOptions.Storage := gRateLimitStorage;'];
  LTestCase.MustNotContain := ['EngineConfigU.pas|lGuard'];
  ATestCases.Add(LTestCase);
  LTestCase := Default(TTestCase);
end;

procedure PrintSummary;
var
  LResult: TTestResult;
  LPassed, LFailed: Integer;
begin
  Log('');
  Log('========================================');
  Log('TEST SUMMARY');
  Log('========================================');

  LPassed := 0;
  LFailed := 0;

  for LResult in GTestResults do
  begin
    if LResult.GenerationOK and LResult.CompilationOK and LResult.FileCheckOK then
    begin
      Inc(LPassed);
      Log('[PASS] ' + LResult.TestName);
    end
    else
    begin
      Inc(LFailed);
      if not LResult.GenerationOK then
        Log('[FAIL] ' + LResult.TestName + ' - Generation failed: ' + LResult.ErrorMessage)
      else if not LResult.FileCheckOK then
        Log('[FAIL] ' + LResult.TestName + ' - File check failed: ' + LResult.ErrorMessage)
      else
        Log('[FAIL] ' + LResult.TestName + ' - Compilation failed: ' + LResult.ErrorMessage);
    end;
  end;

  Log('');
  Log('Total: ' + IntToStr(LPassed + LFailed) + ' tests');
  Log('Passed: ' + IntToStr(LPassed));
  Log('Failed: ' + IntToStr(LFailed));
  if Length(GMCPNotCompiled) > 0 then
    Log('Generated but NOT compiled (mcp-server-delphi not found): ' + String.Join(', ', GMCPNotCompiled));

  if LFailed > 0 then
    ExitCode := 1
  else
    ExitCode := 0;
end;

function RunDProjAppTypeTest(const AProgramType, AExpectedAppType: string): Boolean;
var
  LConfig: TJSONObject;
  LSource: string;
  LExpectedTag: string;
  LUnexpectedTag: string;
begin
  LConfig := CreateBaseConfig;
  try
    LConfig.S[TConfigKey.program_type] := AProgramType;
    LSource := TTestTemplateEngine.Render('project.dproj.tpro', LConfig);

    LExpectedTag := '<AppType>' + AExpectedAppType + '</AppType>';
    if AExpectedAppType = 'Console' then
      LUnexpectedTag := '<AppType>Library</AppType>'
    else
      LUnexpectedTag := '<AppType>Console</AppType>';

    Result := LSource.Contains(LExpectedTag) and not LSource.Contains(LUnexpectedTag);
    if Result then
      Log(Format('  [PASS] program_type="%s" -> AppType=%s', [AProgramType, AExpectedAppType]))
    else
      Log(Format('  [FAIL] program_type="%s" -> expected AppType=%s, got: %s',
        [AProgramType, AExpectedAppType,
         Copy(LSource, Pos('<AppType>', LSource),
              Pos('</AppType>', LSource) + Length('</AppType>') - Pos('<AppType>', LSource))]));
  finally
    LConfig.Free;
  end;
end;

function RunAllDProjAppTypeTests: Boolean;
begin
  Log('');
  Log('=== project.dproj.tpro AppType tests ===');
  Result := True;
  Result := RunDProjAppTypeTest(TProgramTypes.HTTP_CONSOLE, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.HTTPS_CONSOLE, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.FASTCGI_CONSOLE, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.WINDOWS_SERVICE, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.INDY_DIRECT, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.HTTPSYS, 'Console') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.ISAPI, 'Library') and Result;
  Result := RunDProjAppTypeTest(TProgramTypes.APACHE, 'Library') and Result;
end;

function CraftZip(const AEntries: TArray<string>): TBytes;
var
  LStream: TBytesStream;
  LZip: TZipFile;
  LName: string;
begin
  LStream := TBytesStream.Create;
  try
    LZip := TZipFile.Create;
    try
      LZip.Open(LStream, zmWrite);
      for LName in AEntries do
        LZip.Add(TEncoding.UTF8.GetBytes('// ' + LName), LName);
      LZip.Close;
    finally
      LZip.Free;
    end;
    Result := Copy(LStream.Bytes, 0, LStream.Size);
  finally
    LStream.Free;
  end;
end;

function SHA256Of(const ABytes: TBytes): string;
var
  LHash: THashSHA2;
begin
  LHash := THashSHA2.Create;
  LHash.Update(ABytes);
  Result := LHash.HashAsString;
end;

const
  STALLED_PORT = 8899;

type
  { Accepts the connection and never answers: the download must give up at its deadline }
  TStalledServer = class
    procedure Execute(AContext: TIdContext);
  end;

procedure TStalledServer.Execute(AContext: TIdContext);
begin
  Sleep(100);
end;

{ DMVC.Expert.SwaggerUI without the network: the failure paths must extract
  nothing and leave the README. The success path (real download) is covered
  by the *_openapi generation cases. }
function RunSwaggerUITests: Boolean;
var
  LDir, LErr, LReadme: string;
  LZip: TBytes;
  LRelease: TSwaggerUIRelease;
  LServer: TIdTCPServer;
  LStalled: TStalledServer;
  LWatch: TStopwatch;

  function Check(const AName: string; ACondition: Boolean; const ADetail: string): Boolean;
  begin
    Result := ACondition;
    if Result then
      Log('  [PASS] ' + AName)
    else
      Log('  [FAIL] ' + AName + ' - ' + ADetail);
  end;

begin
  Log('');
  Log('=== DMVC.Expert.SwaggerUI tests ===');
  Result := True;
  LZip := CraftZip(['swagger-ui-9.9.9/dist/index.html', 'swagger-ui-9.9.9/dist/swagger-ui-bundle.js',
    'swagger-ui-9.9.9/dist/swagger-ui.js.map']);

  // wrong hash: nothing extracted, README written
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_hash');
  if TDirectory.Exists(LDir) then
    TDirectory.Delete(LDir, True);
  LRelease.Version := '9.9.9';
  LRelease.SHA256 := StringOfChar('0', 64);
  LErr := InstallSwaggerUIFromZip(LZip, LRelease, LDir, '/openapi.json');
  Result := Check('hash mismatch is refused', LErr.Contains('SHA-256 mismatch'), LErr) and Result;
  Result := Check('hash mismatch extracts nothing',
    not TFile.Exists(TPath.Combine(LDir, 'index.html')) and
    not TFile.Exists(TPath.Combine(LDir, 'swagger-initializer.js')), 'files found') and Result;
  Result := Check('hash mismatch writes the README',
    TFile.Exists(TPath.Combine(LDir, SWAGGER_UI_README)) and
    TFile.ReadAllText(TPath.Combine(LDir, SWAGGER_UI_README)).Contains(SwaggerUIDownloadURL('9.9.9')),
    'README missing or without the URL') and Result;
  { the README is served with the UI: the reason and local paths stay in the IDE warning }
  LReadme := TFile.ReadAllText(TPath.Combine(LDir, SWAGGER_UI_README));
  Result := Check('the README carries no reason and no local path',
    not LReadme.Contains('mismatch') and not LReadme.Contains(LDir) and
    not LReadme.Contains('es-bundle'), LReadme) and Result;

  // right hash: the crafted dist is extracted, .map skipped, initializer written
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_ok');
  if TDirectory.Exists(LDir) then
    TDirectory.Delete(LDir, True);
  LRelease.SHA256 := SHA256Of(LZip);
  LErr := InstallSwaggerUIFromZip(LZip, LRelease, LDir, '/api/doc.json');
  Result := Check('matching hash is extracted', (LErr = '') and
    TFile.Exists(TPath.Combine(LDir, 'index.html')) and
    not TFile.Exists(TPath.Combine(LDir, 'swagger-ui.js.map')) and
    not TFile.Exists(TPath.Combine(LDir, SWAGGER_UI_README)) and
    TFile.ReadAllText(TPath.Combine(LDir, 'swagger-initializer.js')).Contains('url: "/api/doc.json"'), LErr) and Result;

  // zip-slip: one entry escapes the target folder, so nothing is written at all
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_slip');
  if TDirectory.Exists(LDir) then
    TDirectory.Delete(LDir, True);
  if TFile.Exists(TPath.Combine(TPath.GetFullPath(GOutputDir), 'evil.js')) then
    TFile.Delete(TPath.Combine(TPath.GetFullPath(GOutputDir), 'evil.js'));
  LZip := CraftZip(['swagger-ui-9.9.9/dist/index.html', 'swagger-ui-9.9.9/dist/swagger-ui-bundle.js',
    'swagger-ui-9.9.9/dist/../../evil.js']);
  LRelease.SHA256 := SHA256Of(LZip);
  LErr := InstallSwaggerUIFromZip(LZip, LRelease, LDir, '/openapi.json');
  Result := Check('zip-slip entry is rejected', LErr.Contains('Unsafe archive entry'), LErr) and Result;
  Result := Check('zip-slip extracts nothing',
    not TFile.Exists(TPath.Combine(TPath.GetFullPath(GOutputDir), 'evil.js')) and
    not TFile.Exists(TPath.Combine(LDir, 'index.html')) and
    TFile.Exists(TPath.Combine(LDir, SWAGGER_UI_README)), 'files found or README missing') and Result;

  LZip := CraftZip(['swagger-ui-9.9.9/dist/index.html', 'swagger-ui-9.9.9/dist/swagger-ui-bundle.js']);
  LRelease.SHA256 := SHA256Of(LZip);

  // an old README that cannot be deleted does not turn a good install into a failure
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_readonly_readme');
  if TDirectory.Exists(LDir) then
  begin
    if TFile.Exists(TPath.Combine(LDir, SWAGGER_UI_README)) then
      TFile.SetAttributes(TPath.Combine(LDir, SWAGGER_UI_README), [TFileAttribute.faNormal]);
    TDirectory.Delete(LDir, True);
  end;
  TDirectory.CreateDirectory(LDir);
  TFile.WriteAllText(TPath.Combine(LDir, SWAGGER_UI_README), 'old');
  TFile.SetAttributes(TPath.Combine(LDir, SWAGGER_UI_README), [TFileAttribute.faReadOnly]);
  try
    LErr := InstallSwaggerUIFromZip(LZip, LRelease, LDir, '/openapi.json');
  finally
    TFile.SetAttributes(TPath.Combine(LDir, SWAGGER_UI_README), [TFileAttribute.faNormal]);
  end;
  Result := Check('an undeletable old README is not fatal',
    (LErr = '') and TFile.Exists(TPath.Combine(LDir, 'index.html')), LErr) and Result;

  // a write failure after the extraction started says so
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_incomplete');
  if TDirectory.Exists(LDir) then
  begin
    if TFile.Exists(TPath.Combine(LDir, 'swagger-ui-bundle.js')) then
      TFile.SetAttributes(TPath.Combine(LDir, 'swagger-ui-bundle.js'), [TFileAttribute.faNormal]);
    TDirectory.Delete(LDir, True);
  end;
  TDirectory.CreateDirectory(LDir);
  TFile.WriteAllText(TPath.Combine(LDir, 'swagger-ui-bundle.js'), 'locked');
  TFile.SetAttributes(TPath.Combine(LDir, 'swagger-ui-bundle.js'), [TFileAttribute.faReadOnly]);
  try
    LErr := InstallSwaggerUIFromZip(LZip, LRelease, LDir, '/openapi.json');
  finally
    TFile.SetAttributes(TPath.Combine(LDir, 'swagger-ui-bundle.js'), [TFileAttribute.faNormal]);
  end;
  Result := Check('a write failure says the installation is incomplete',
    LErr.StartsWith('Swagger UI installation incomplete'), LErr) and Result;

  // a server that accepts and never answers: the download must stop at the deadline
  LDir := TPath.Combine(TPath.GetFullPath(GOutputDir), '_swaggerui_stalled');
  if TDirectory.Exists(LDir) then
    TDirectory.Delete(LDir, True);
  LStalled := TStalledServer.Create;
  LServer := TIdTCPServer.Create(nil);
  try
    LServer.Bindings.Add.SetBinding('127.0.0.1', STALLED_PORT);
    LServer.OnExecute := LStalled.Execute;
    LServer.Active := True;

    LWatch := TStopwatch.StartNew;
    LErr := InstallSwaggerUI(LDir, '/openapi.json',
      Format('http://127.0.0.1:%d/swagger-ui.zip', [STALLED_PORT]), 2000, nil);
    Result := Check('a stalled server is dropped at the deadline',
      LErr.Contains('no answer within') and (LWatch.ElapsedMilliseconds < 6000) and
      TFile.Exists(TPath.Combine(LDir, SWAGGER_UI_README)),
      Format('%s (after %d ms)', [LErr, LWatch.ElapsedMilliseconds])) and Result;

    LWatch := TStopwatch.StartNew;
    LErr := InstallSwaggerUI(LDir, '/openapi.json',
      Format('http://127.0.0.1:%d/swagger-ui.zip', [STALLED_PORT]), 60000,
      function: Boolean
      begin
        Result := LWatch.ElapsedMilliseconds > 500;
      end);
    Result := Check('cancel stops a stalled download',
      LErr.Contains('cancelled') and (LWatch.ElapsedMilliseconds < 5000),
      Format('%s (after %d ms)', [LErr, LWatch.ElapsedMilliseconds])) and Result;
  finally
    LServer.Active := False;
    LServer.Free;
    LStalled.Free;
  end;
end;

{ DMVC.Expert.AISkills without the network: what an install from a branch zip
  writes, removes and refuses. The real download is covered by the
  *_ai_skills generation cases and by RunAISkillsBatTest. }
function RunAISkillsTests: Boolean;
var
  LDir, LErr: string;
  LZip: TBytes;
  LConfig: TJSONObject;
  LSkills: TArray<string>;

  function Check(const AName: string; ACondition: Boolean; const ADetail: string): Boolean;
  begin
    Result := ACondition;
    if Result then
      Log('  [PASS] ' + AName)
    else
      Log('  [FAIL] ' + AName + ' - ' + ADetail);
  end;

  function MakeZip(const AEntries: array of string): TBytes;
  var
    lStream: TBytesStream;
    lZip: TZipFile;
    lEntry: string;
  begin
    lStream := TBytesStream.Create;
    try
      lZip := TZipFile.Create;
      try
        lZip.Open(lStream, zmWrite);
        for lEntry in AEntries do
          lZip.Add(TEncoding.UTF8.GetBytes('content of ' + lEntry), lEntry);
        lZip.Close;
      finally
        lZip.Free;
      end;
      Result := Copy(lStream.Bytes, 0, lStream.Size);
    finally
      lStream.Free;
    end;
  end;

  function Exists(const ARel: string): Boolean;
  begin
    Result := TFile.Exists(TPath.Combine(LDir, ARel)) or TDirectory.Exists(TPath.Combine(LDir, ARel));
  end;

begin
  Log('');
  Log('=== DMVC.Expert.AISkills ===');
  Result := Check('line and branch from DMVCFRAMEWORK_VERSION',
    (AISkillsLine = '3.5') and (AISkillsRef = 'dmvc-3.5') and AISkillsZipURL.EndsWith('/dmvc-3.5.zip'),
    AISkillsLine + ' ' + AISkillsRef + ' ' + AISkillsZipURL);

  LConfig := CreateBaseConfig;
  try
    LSkills := AISkillsFor(LConfig);
    Result := Check('base project: the ten core skills', string.Join(' ', LSkills) =
      'delphi delphi-code-smells dmvcframework dmvcframework-security dmvcframework-testing delphi-firedac delphi-testing delphi-build delphi-security exewatch-delphi',
      string.Join(' ', LSkills)) and Result;
    LConfig.B[TConfigKey.program_ssv_mustache] := True;
    Result := Check('Mustache views: no TemplatePro web skills', Length(AISkillsFor(LConfig)) = 10,
      string.Join(' ', AISkillsFor(LConfig))) and Result;
    LConfig.B[TConfigKey.mcp_generate] := True;
    LSkills := AISkillsFor(LConfig);
    Result := Check('MCP: + dmvcframework-mcp, listed in AGENTS.md',
      (Length(LSkills) = 11) and (LSkills[10] = 'dmvcframework-mcp') and
      AISkillsMarkdownList(LSkills).Contains('`.claude/skills/dmvcframework-mcp/SKILL.md` - MCP tools'),
      string.Join(' ', LSkills)) and Result;
  finally
    LConfig.Free;
  end;

  LDir := TPath.Combine(TPath.GetTempPath, 'dmvc_aiskills_' + TGUID.NewGuid.ToString);
  try
    LZip := MakeZip(['delphi-ai-skills-dmvc-3.5/README.md',
      'delphi-ai-skills-dmvc-3.5/skills/VERSION',
      'delphi-ai-skills-dmvc-3.5/skills/delphi/SKILL.md',
      'delphi-ai-skills-dmvc-3.5/skills/delphi/reference/memory.md',
      'delphi-ai-skills-dmvc-3.5/skills/dmvcframework/SKILL.md',
      'delphi-ai-skills-dmvc-3.5/skills/htmx-skill/SKILL.md']);
    // a file from an older install that the branch no longer has
    TDirectory.CreateDirectory(TPath.Combine(LDir, '.claude\skills\delphi'));
    TFile.WriteAllText(TPath.Combine(LDir, '.claude\skills\delphi\removed.md'), 'old');
    LErr := InstallAISkillsFromZip(LZip, LDir, ['delphi', 'dmvcframework']);
    Result := Check('install: requested skills, references and VERSION',
      (LErr = '') and Exists('.claude\skills\delphi\SKILL.md') and
      Exists('.claude\skills\delphi\reference\memory.md') and
      Exists('.claude\skills\dmvcframework\SKILL.md') and Exists('.claude\skills\VERSION'), LErr) and Result;
    Result := Check('install: other skills and repo files are not copied',
      not Exists('.claude\skills\htmx-skill') and not Exists('.claude\README.md') and
      not Exists('README.md'), '') and Result;
    Result := Check('update: a file the branch dropped is removed',
      not Exists('.claude\skills\delphi\removed.md'), '') and Result;

    LErr := InstallAISkillsFromZip(LZip, LDir, ['delphi', 'dmvcframework-ui']);
    Result := Check('a skill missing from the branch is reported',
      LErr.Contains('dmvcframework-ui') and LErr.Contains('dmvc-3.5'), LErr) and Result;

    LErr := InstallAISkillsFromZip(MakeZip(['delphi-ai-skills-dmvc-3.5/skills/delphi/../../../evil.txt']),
      LDir, ['delphi']);
    Result := Check('an entry escaping the target is refused',
      LErr.Contains('Unsafe') and not TFile.Exists(TPath.Combine(TPath.GetDirectoryName(LDir), 'evil.txt')),
      LErr) and Result;
    Result := Check('a refused zip leaves the installed skills untouched',
      Exists('.claude\skills\delphi\SKILL.md'), '') and Result;

    LErr := InstallAISkillsFromZip(TEncoding.UTF8.GetBytes('<html>not a zip</html>'), LDir, ['delphi']);
    Result := Check('a non-zip answer is an error, not an exception', LErr.Contains('zip'), LErr) and Result;
  finally
    if TDirectory.Exists(LDir) then
      TDirectory.Delete(LDir, True);
  end;
end;

{ The generated update_ai_skills.bat, run for real (curl + tar against the
  branch on GitHub), must produce the same .claude\skills the wizard's own
  install produced; a wrong branch must fail and leave the skills untouched. }
function RunAISkillsBatTest(const AProjectDir: string): Boolean;
var
  LSkillsDir, LSaved, LBat, LBadBat, LRel: string;
  LExit: Cardinal;
  LBefore, LAfter: TArray<string>;
  LSame: Boolean;
  LA, LB: TBytes;
  I: Integer;

  function RunBat(const ABat: string): Cardinal;
  var
    lStart: TStartupInfo;
    lProc: TProcessInformation;
    lCmd: string;
  begin
    Result := Cardinal(-1);
    FillChar(lStart, SizeOf(lStart), 0);
    lStart.cb := SizeOf(lStart);
    FillChar(lProc, SizeOf(lProc), 0);
    // outer quotes: cmd /c drops the first and the last quote of the line
    lCmd := 'cmd.exe /c ""' + ABat + '" > "' + ABat + '.log" 2>&1"';
    if CreateProcess(nil, PChar(lCmd), nil, nil, False, CREATE_NO_WINDOW, nil,
      PChar(AProjectDir), lStart, lProc) then
    begin
      WaitForSingleObject(lProc.hProcess, 180000);
      GetExitCodeProcess(lProc.hProcess, Result);
      CloseHandle(lProc.hProcess);
      CloseHandle(lProc.hThread);
    end;
  end;

  function Tree(const ADir: string): TArray<string>;
  var
    lFile: string;
  begin
    Result := [];
    for lFile in TDirectory.GetFiles(ADir, '*', TSearchOption.soAllDirectories) do
      Result := Result + [lFile.Substring(Length(ADir))];
    TArray.Sort<string>(Result);
  end;

  function Check(const AName: string; ACondition: Boolean; const ADetail: string): Boolean;
  begin
    Result := ACondition;
    if Result then
      Log('  [PASS] ' + AName)
    else
      Log('  [FAIL] ' + AName + ' - ' + ADetail);
  end;

begin
  Log('');
  Log('=== update_ai_skills.bat (real download) ===');
  LSkillsDir := TPath.Combine(AProjectDir, '.claude\skills');
  LBat := TPath.Combine(AProjectDir, 'update_ai_skills.bat');
  if not (TDirectory.Exists(LSkillsDir) and TFile.Exists(LBat)) then
    Exit(Check('generated project has .claude\skills and the .bat', False, AProjectDir));

  LSaved := AProjectDir + '_wizard_skills';
  if TDirectory.Exists(LSaved) then
    TDirectory.Delete(LSaved, True);
  TDirectory.Move(LSkillsDir, LSaved); // the wizard's install, kept for the comparison
  LBefore := Tree(LSaved);

  LExit := RunBat(LBat);
  Result := Check('the .bat installs from scratch (exit 0)', LExit = 0,
    Format('exit %d, see %s.log', [Integer(LExit), LBat]));
  if not Result then
    Exit;
  LAfter := Tree(LSkillsDir);
  LSame := Length(LBefore) = Length(LAfter);
  if LSame then
    for I := 0 to High(LBefore) do
    begin
      LRel := LBefore[I];
      if LRel = LAfter[I] then
      begin
        LA := TFile.ReadAllBytes(LSaved + LRel);
        LB := TFile.ReadAllBytes(LSkillsDir + LRel);
      end;
      if (LRel <> LAfter[I]) or (Length(LA) <> Length(LB)) or
        ((Length(LA) > 0) and not CompareMem(@LA[0], @LB[0], Length(LA))) then
      begin
        LSame := False;
        Log('    differs: ' + LRel);
        Break;
      end;
    end;
  Result := Check('the .bat produces exactly the wizard''s files',
    LSame, Format('%d files from the wizard, %d from the .bat', [Length(LBefore), Length(LAfter)]));

  TFile.WriteAllText(TPath.Combine(LSkillsDir, 'delphi\stale.md'), 'old');
  Result := Check('a second run refreshes (exit 0, stale file gone)',
    (RunBat(LBat) = 0) and not TFile.Exists(TPath.Combine(LSkillsDir, 'delphi\stale.md')), '') and Result;

  LBadBat := TPath.Combine(AProjectDir, 'update_ai_skills_bad.bat');
  TFile.WriteAllText(LBadBat, TFile.ReadAllText(LBat).Replace('set "REF=' + AISkillsRef + '"',
    'set "REF=dmvc-0.0"'), TEncoding.ASCII);
  LExit := RunBat(LBadBat);
  Result := Check('a missing branch fails (exit 1) and leaves the skills untouched',
    (LExit = 1) and TFile.Exists(TPath.Combine(LSkillsDir, 'dmvcframework\SKILL.md')),
    Format('exit %d', [Integer(LExit)])) and Result;
  TDirectory.Delete(LSaved, True);
end;

{ The People example lives in samples/webapp_htmx_forms: no generated project
  may carry its marker or a link to its pages. }
function RunNoPeopleExampleTest(const ACaseDirs: TArray<string>): Boolean;
var
  LDir, LFile, LText: string;
  LLeft: TArray<string>;
begin
  Log('');
  Log('=== No People example in the generated projects ===');
  LLeft := [];
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*', TSearchOption.soAllDirectories) do
    begin
      if LFile.Contains(PathDelim + '.claude' + PathDelim) or
        not MatchText(ExtractFileExt(LFile), ['.pas', '.dpr', '.dproj', '.html', '.css', '.tpro', '.env', '.md']) then
        Continue;
      LText := TFile.ReadAllText(LFile, TEncoding.UTF8);
      if LText.Contains('PEOPLE-SAMPLE') or LText.Contains('/web/people') or LText.Contains('PeopleSampleU') or
        // the REST and Minimal API People demo
        LText.Contains('Controllers.PeopleU') or LText.Contains('TPeopleController') or
        LText.Contains('IPeopleService') or LText.Contains('TPerson') or LText.Contains('/api/people') or
        LText.Contains('/v1/people') or LText.Contains('EntitiesU') then
        LLeft := LLeft + [LFile];
    end;
  Result := Length(LLeft) = 0;
  if Result then
    Log(Format('  [PASS] %d projects, no reference to the example', [Length(ACaseDirs)]))
  else
    Log('  [FAIL] still referring to the example: ' + string.Join(', ', LLeft));
end;

{ One style in the generated Pascal: lName locals, AName parameters, no blank
  lines or trailing spaces left by the template conditionals. }
function RunCodeStyleTest(const ACaseDirs: TArray<string>): Boolean;
const
  RULES: array [0 .. 7, 0 .. 1] of string = (
    ('(?mi)^[ ]+\S.*;\r?\n(class )?(function|procedure|constructor|destructor) ',
      'no blank line between a section and the routine after it'),
    ('(?ms)^var\r?$((?!^(begin|procedure|function|constructor|destructor|implementation)\b).)*?^var\r?$', 'two var sections in one routine'),
    ('(?m)[ \t]+\r?$', 'trailing whitespace'),
    ('(\r?\n){3,}', 'two blank lines in a row'),
    ('(?mi)^[ ]*(begin|try|var|uses)\r?\n\r?\n', 'blank line after begin/try/var/uses'),
    ('(?mi)\n\r?\n[ ]*(end;|finally|except)\r?$', 'blank line before end;/finally/except'),
    ('\b(?!LDAP\b)L[A-Z]\w*\b', 'local not named lName'),
    ('\ba[A-Z]\w*\b', 'parameter not named AName'));
var
  LDir, LFile, LText, LCode: string;
  LWrong: TArray<string>;
  LMatch: TMatch;
  I, LFiles: Integer;
begin
  Log('');
  Log('=== Style of the generated Pascal sources ===');
  LWrong := [];
  LFiles := 0;
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*', TSearchOption.soTopDirectoryOnly) do
    begin
      if not MatchText(ExtractFileExt(LFile), ['.pas', '.dpr']) then
        Continue;
      Inc(LFiles);
      LText := TFile.ReadAllText(LFile, TEncoding.UTF8);
      // identifiers only: a string literal (the random sqids alphabet) is not code
      LCode := TRegEx.Replace(LText, '''[^'']*''', '''''');
      for I := Low(RULES) to High(RULES) do
      begin
        if I >= 6 then
          LMatch := TRegEx.Match(LCode, RULES[I, 0])
        else
          LMatch := TRegEx.Match(LText, RULES[I, 0]);
        if LMatch.Success then
          LWrong := LWrong + [Format('%s: %s ("%s")', [LFile, RULES[I, 1], LMatch.Value.Trim])];
      end;
    end;
  Result := Length(LWrong) = 0;
  if Result then
    Log(Format('  [PASS] %d sources in %d projects', [LFiles, Length(ACaseDirs)]))
  else
    Log('  [FAIL] ' + string.Join(sLineBreak + '         ', LWrong));
end;

{ The .dproj of every case: one DCCReference per unit of the .dpr (the IDE shows
  and builds what the .dproj lists), DEBUG defined in Debug through DCC_Define
  (<Defines> is ignored by the compiler), and the unit scope names, without which
  a unit that says "uses Classes" (TaurusTLS) does not compile under msbuild. }
function RunDProjTest(const ACaseDirs: TArray<string>): Boolean;
var
  LDir, LDpr, LDproj, LUnit: string;
  LMatch: TMatch;
  LWrong: TArray<string>;
  LUnits, LRefs: Integer;
begin
  Log('');
  Log('=== .dproj of the generated projects ===');
  LWrong := [];
  for LDir in ACaseDirs do
  begin
    if not TFile.Exists(TPath.Combine(LDir, 'TestProject.dproj')) then
      Continue;
    LDpr := TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dpr'));
    LDproj := TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dproj'));
    LUnits := 0;
    for LMatch in TRegEx.Matches(LDpr, '^\s*[\w.]+\s+in\s+''([^'']+)''', [roMultiLine]) do
    begin
      Inc(LUnits);
      LUnit := LMatch.Groups[1].Value;
      if not LDproj.Contains('<DCCReference Include="' + LUnit + '"') then
        LWrong := LWrong + [LDir + ': no DCCReference for ' + LUnit];
    end;
    LRefs := TRegEx.Matches(LDproj, '<DCCReference Include=').Count;
    if LRefs <> LUnits then
      LWrong := LWrong + [Format('%s: %d DCCReference for %d units of the .dpr', [LDir, LRefs, LUnits])];
    if not TRegEx.IsMatch(LDproj,
      '<PropertyGroup Condition="''\$\(Cfg_1\)''!=''''">\s*<DCC_Define>DEBUG;\$\(DCC_Define\)</DCC_Define>') then
      LWrong := LWrong + [LDir + ': Debug does not define DEBUG in DCC_Define'];
    if LDproj.Contains('<Defines>') then
      LWrong := LWrong + [LDir + ': <Defines> (ignored by the compiler)'];
    if not LDproj.Contains('<DCC_Namespace>System;Xml;Data;Datasnap;Web;Soap;Winapi;System.Win;') then
      LWrong := LWrong + [LDir + ': no unit scope names (DCC_Namespace)'];
  end;
  Result := Length(LWrong) = 0;
  if Result then
    Log(Format('  [PASS] %d projects', [Length(ACaseDirs)]))
  else
    Log('  [FAIL] ' + string.Join(sLineBreak + '         ', LWrong));
end;

{ msbuild on one project per preset (and per host kind), on a copy of the case. A
  Debug build must carry the DEBUG-only error text of the framework (the class name
  of the exception in the error response), a Release build must not. }
function RunMSBuildTest: Boolean;
const
  CASES: array [0 .. 13] of string = ('indydirect_openapi_controllers', 'indydirect_jwt_no_mcp',
    'indydirect_minimal_api_openapi', 'indydirect_minimal_api_jwt', 'indydirect_webapp_htmx',
    'indydirect_minimal_api_web', 'indydirect_jsonrpc', 'indydirect_full_featured', 'indydirect_https',
    'mcp_preset', 'isapi_minimal', 'winservice_http_minimal', 'winservice_indydirect_https', 'httpsys_minimal');
  DEBUG_ONLY_TEXT = 'Exception raised of class: ';

  function HasDebugText(const ADir: string): Boolean;
  var
    LExe: string;
  begin
    LExe := TPath.Combine(ADir, 'bin' + PathDelim + 'TestProject.exe');
    if not TFile.Exists(LExe) then
      LExe := TPath.ChangeExtension(LExe, '.dll');
    Result := TEncoding.Unicode.GetString(TFile.ReadAllBytes(LExe)).Contains(DEBUG_ONLY_TEXT);
  end;

var
  LCase, LDir, LOutput: string;
  LFailures: Integer;

  // short folder names: .\Win32\Release\<long unit>.dcu under a deep output dir passes MAX_PATH
  function CopyDir(const ACase: string): string;
  begin
    Result := TPath.GetFullPath(TPath.Combine(GOutputDir, '_mb' + IntToStr(IndexText(ACase, CASES))));
  end;

begin
  Log('');
  Log('=== msbuild of the generated .dproj ===');
  LFailures := 0;
  if GSkipCompile then
  begin
    Log('  SKIPPED (no compilation)');
    Exit(True);
  end;
  for LCase in CASES do
  begin
    LDir := CopyDir(LCase);
    if TDirectory.Exists(LDir) then
      TDirectory.Delete(LDir, True);
    TDirectory.Copy(TPath.GetFullPath(TPath.Combine(GOutputDir, LCase)), LDir);
    if TDirectory.Exists(TPath.Combine(LDir, 'Win32')) then
      TDirectory.Delete(TPath.Combine(LDir, 'Win32'), True);
    if not MSBuildProject(LDir, 'Debug', LOutput) then
    begin
      Log('  [FAIL] ' + LCase + ' (Debug): ' + Copy(LOutput, LOutput.Length - 600, 601));
      Inc(LFailures);
      Continue;
    end;
    if HasDebugText(LDir) then
      Log('  [PASS] ' + LCase + ': Debug builds with DEBUG defined')
    else
    begin
      Log('  [FAIL] ' + LCase + ': Debug build without DEBUG');
      Inc(LFailures);
    end;
  end;
  // one Release build: DEBUG must not leak into it
  LDir := CopyDir(CASES[0]);
  if not MSBuildProject(LDir, 'Release', LOutput) then
  begin
    Log('  [FAIL] ' + CASES[0] + ' (Release): ' + Copy(LOutput, LOutput.Length - 600, 601));
    Inc(LFailures);
  end
  else if HasDebugText(LDir) then
  begin
    Log('  [FAIL] ' + CASES[0] + ': Release build with DEBUG defined');
    Inc(LFailures);
  end
  else
    Log('  [PASS] ' + CASES[0] + ': Release builds without DEBUG');
  Result := LFailures = 0;
end;

{ Project Manager "DMVCFramework" menu (DMVC.Expert.ProjectItems): the same
  functions the menu calls, run against the generated projects. Every controller
  project must accept a new controller and every Minimal API project a new route
  group; a few copies get the new units for real and must compile. }
function RunProjectItemsTests(const ACaseDirs: TArray<string>): Boolean;
var
  LFailures: TArray<string>;

  procedure Check(const AName: string; ACondition: Boolean; const ADetail: string = '');
  begin
    if ACondition then
      Log('  [PASS] ' + AName)
    else
    begin
      Log('  [FAIL] ' + AName + IfThen(ADetail <> '', ' - ' + ADetail, ''));
      LFailures := LFailures + [AName];
    end;
  end;

  function Planned(const ASource: string; const AEdits: TDMVCCodeEdits): string;
  begin
    Result := ApplyEdits(ASource, AEdits);
  end;

  // Copy of a generated case, so the case itself stays as generated
  function CopyCase(const ACase: string): string;
  begin
    Result := TPath.GetFullPath(TPath.Combine(GOutputDir, '_items_' + ACase));
    if TDirectory.Exists(Result) then
      TDirectory.Delete(Result, True);
    TDirectory.Copy(TPath.GetFullPath(TPath.Combine(GOutputDir, ACase)), Result);
  end;

  procedure AddUnit(const ADir: string; const AUnit: TDMVCNewUnit);
  begin
    TFile.WriteAllText(TPath.Combine(ADir, AUnit.FileName), AUnit.Source, TEncoding.UTF8);
  end;

  // Wires AUnit into AHostFile with APlan, writes both, compiles the project
  // AMore: units the new one uses (its model, its service), written beside it
  procedure AddAndCompile(const AName, ACase, AHostFile: string; const AUnit: TDMVCNewUnit;
    const APlan: TFunc<string, TDMVCCodeEdits>; const AExtra: TProc<string> = nil;
    const AMore: TArray<TDMVCNewUnit> = nil);
  var
    LDir, LHost, LSource, LError: string;
    LEdits: TDMVCCodeEdits;
    LMore: TDMVCNewUnit;
  begin
    LDir := CopyCase(ACase);
    LHost := TPath.Combine(LDir, AHostFile);
    LSource := TFile.ReadAllText(LHost, TEncoding.UTF8);
    LEdits := APlan(LSource);
    if Length(LEdits) = 0 then
    begin
      Check(AName, False, 'no insertion point in ' + AHostFile);
      Exit;
    end;
    TFile.WriteAllText(LHost, ApplyEdits(LSource, LEdits), TEncoding.UTF8);
    AddUnit(LDir, AUnit);
    for LMore in AMore do
      AddUnit(LDir, LMore);
    if Assigned(AExtra) then
      AExtra(LDir);
    if GSkipCompile then
      Check(AName + ' (generated, compile skipped)', True)
    else
      Check(AName + ' compiles', CompileProject(LDir, 'TestProject', LError), LError);
  end;

  // What the menu does twice: an HTTP filter, then an endpoint filter, in the same host
  procedure AddFiltersAndCompile(const AName, ACase, AHostFile: string);
  var
    LHTTP, LEndpoint: TDMVCNewUnit;
    LHTTPCall, LEndpointCall: string;
    LWired: Boolean;
  begin
    LHTTP := NewFilter('Timing', False, LHTTPCall);
    LEndpoint := NewFilter('Audit', True, LEndpointCall);
    LWired := False;
    AddAndCompile(AName, ACase, AHostFile, LHTTP,
      function(S: string): TDMVCCodeEdits
      begin
        PlanFilterRegistration(S, LHTTP.UnitName, LHTTPCall, Result);
      end,
      procedure(ADir: string)
      var
        LText: string;
        LEdits: TDMVCCodeEdits;
      begin
        LText := TFile.ReadAllText(TPath.Combine(ADir, AHostFile), TEncoding.UTF8);
        LWired := PlanFilterRegistration(LText, LEndpoint.UnitName, LEndpointCall, LEdits);
        TFile.WriteAllText(TPath.Combine(ADir, AHostFile), ApplyEdits(LText, LEdits), TEncoding.UTF8);
      end, [LEndpoint]);
    Check(AName + ': the endpoint filter registered after the HTTP one', LWired);
  end;

var
  LDir, LFile, LSource, LCallFmt, LView: string;
  LEdits: TDMVCCodeEdits;
  LControllerHosts, LRoutesHosts, LRefused, LWrongKind: Integer;
  LIsMinimal, LHasControllers: Boolean;
  LRest, LRestPlain, LWeb, LRoutes, LRestDoc, LRoutesDoc: TDMVCNewUnit;
  LService, LServicePlain, LRestSvc, LRestSvcDoc: TDMVCNewUnit;
  LModel, LModelAR, LServiceAR: TDMVCNewUnit;
  LIsAR: Boolean;
  LServiceWired: Boolean;
  LDatabase: TDMVCDatabase;
  LDbUnit: TDMVCNewUnit;
  LDmvcSources, LFireDACSources, LDriverIDs: string;
  LSources: string;
  LDocMismatch: Integer;
  LHTTPFilter, LEndpointFilter: TDMVCNewUnit;
  LHTTPCall, LEndpointCall: string;
  LFilterHosts: Integer;
begin
  Log('');
  Log('=== Project Manager menu: new controller, route group, view ===');
  LFailures := [];

  // --- the planner on small sources
  LSource := 'unit A;'#13#10'interface'#13#10'implementation'#13#10#13#10'procedure X(E: TMVCEngine);'#13#10 +
    'begin'#13#10'  E.AddController(TA);'#13#10'end;'#13#10'end.';
  Check('no implementation uses: one is created',
    PlanControllerRegistration(LSource, 'Controllers.BU', 'TBController', LEdits) and
    Planned(LSource, LEdits).Contains('implementation'#13#10#13#10'uses'#13#10'  Controllers.BU;') and
    Planned(LSource, LEdits).Contains('  E.AddController(TA);'#13#10'  E.AddController(TBController);'));
  LSource := 'unit A;'#10'implementation'#10'uses SysUtils, Classes;'#10'procedure X;'#10'begin'#10 +
    '  fMVC.AddController(TA);'#10'end;'#10'end.';
  Check('uses on one line, LF source',
    PlanControllerRegistration(LSource, 'BU', 'TB', LEdits) and
    Planned(LSource, LEdits).Contains('uses BU, SysUtils, Classes;') and
    Planned(LSource, LEdits).Contains('  fMVC.AddController(TB);'#10) and
    not Planned(LSource, LEdits).Contains(#13));
  LSource := 'implementation'#13#10'uses BU;'#13#10'begin'#13#10'  E.AddController(TB);'#13#10'end;';
  Check('already registered: nothing planned',
    not PlanControllerRegistration(LSource, 'BU', 'TB', LEdits) and (Length(LEdits) = 0));
  Check('no AddController at all: nothing planned',
    not PlanControllerRegistration('unit A; implementation end.', 'BU', 'TB', LEdits));
  Check('names: identifiers and paths', IsValidItemName('Orders') and not IsValidItemName('1Orders') and
    not IsValidItemName('Ord ers') and IsValidPathName('orders') and IsValidPathName('admin/orders') and
    not IsValidPathName('../x') and not IsValidPathName('/orders') and not IsValidPathName('a b'));

  // --- views
  LView := NewViewSource('orders/index', 'Orders', False);
  Check('page view extends the layout one folder up',
    LView.Contains('{{extends "../baselayout.html"}}') and LView.Contains('<h1>Orders</h1>'), LView);
  Check('page view at the root extends baselayout.html',
    NewViewSource('orders', 'Orders', False).Contains('{{extends "baselayout.html"}}'));
  LView := NewViewSource('orders/rows', '', True);
  Check('fragment view: no layout', not LView.Contains('extends') and LView.Contains('id="orders-rows"'), LView);

  // --- every generated project accepts the new item
  LControllerHosts := 0;
  LRoutesHosts := 0;
  LRefused := 0;
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
    begin
      LSource := TFile.ReadAllText(LFile, TEncoding.UTF8);
      if LSource.Contains('.AddController(') then
      begin
        Inc(LControllerHosts);
        if not PlanControllerRegistration(LSource, 'Controllers.OrdersU', 'TOrdersController', LEdits) then
        begin
          Inc(LRefused);
          Log('    no controller insertion point: ' + LFile);
        end;
      end;
      if TRegEx.IsMatch(LSource, '(?im)^procedure\s+ConfigureRoutes\b') then
      begin
        Inc(LRoutesHosts);
        if not PlanRoutesRegistration(LSource, 'Routes.OrdersU', 'MapOrdersRoutes(%s)', LEdits) then
        begin
          Inc(LRefused);
          Log('    no routes insertion point: ' + LFile);
        end;
      end;
    end;
  Check(Format('every generated project accepts the item (%d controller hosts, %d route hosts)',
    [LControllerHosts, LRoutesHosts]), (LRefused = 0) and (LControllerHosts > 0) and (LRoutesHosts > 0));

  // --- the menu shows only what the project can take: route groups for the
  // Minimal API projects, controllers for the others
  LWrongKind := 0;
  for LDir in ACaseDirs do
  begin
    LIsMinimal := IsMinimalAPIProject(TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dpr'), TEncoding.UTF8));
    LHasControllers := False;
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
    begin
      // the MCP session controller comes with the library: a Minimal API project with /mcp
      // has it and still has no controllers of its own; the "MCP Server" preset has only it,
      // and takes controllers like any other controller project
      LSource := TFile.ReadAllText(LFile, TEncoding.UTF8);
      if LIsMinimal then
        LSource := LSource.Replace('.AddController(TMCPSessionController)', '');
      if LSource.Contains('.AddController(') then
        LHasControllers := True;
    end;
    if (LIsMinimal <> TFile.Exists(TPath.Combine(LDir, 'Routes.RootU.pas'))) or (LIsMinimal = LHasControllers) then
    begin
      Inc(LWrongKind);
      Log('    wrong project kind: ' + LDir);
    end;
  end;
  Check(Format('project kind from the .dpr matches every generated project (%d)', [Length(ACaseDirs)]),
    LWrongKind = 0);
  LDocMismatch := 0;
  for LDir in ACaseDirs do
  begin
    LSources := TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dpr'), TEncoding.UTF8);
    LIsMinimal := IsMinimalAPIProject(LSources);
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
      LSources := LSources + TFile.ReadAllText(LFile, TEncoding.UTF8);
    if HasOpenAPI(LSources, LIsMinimal) <> (LDir.Contains('openapi') and not LDir.EndsWith('_off')) then
    begin
      Inc(LDocMismatch);
      Log('    OpenAPI detection wrong: ' + LDir);
    end;
  end;
  Check('OpenAPI detected exactly in the *_openapi* projects (not in *_openapi_off)', LDocMismatch = 0);
  LDocMismatch := 0;
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
      if TFile.ReadAllText(LFile, TEncoding.UTF8).Contains('"$ref"') then
      begin
        Inc(LDocMismatch);
        Log('    hand-written schema: ' + LFile);
      end;
  Check('no generated unit carries a hand-written JSON schema', LDocMismatch = 0);

  // --- for real: new units, wired in, compiled
  LModel := NewModel('Orders', 'TOrder', 'orders', False);
  LModelAR := NewModel('Orders', 'TOrder', 'orders', True);
  LRest := NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, False);
  LRestPlain := NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', False, False);
  LWeb := NewWebController('Orders', 'orders', 'TestProject');
  LRoutes := NewRoutesUnit('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, False, LCallFmt);
  // with an OpenAPI document the new model and actions are in it
  LRestDoc := NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, True);
  LRoutesDoc := NewRoutesUnit('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, True, LCallFmt);
  Check('REST controller: Swagger metadata only with OpenAPI',
    LRestDoc.Source.Contains('[MVCSWAGDefaultModel(TOrder, ''Order'', ''Orders'')]') and
    LRestDoc.Source.Contains('SWAGUseDefaultControllerModel, True, True)]') and not LRest.Source.Contains('MVCSwag'));
  // schemas come from the model class, never from a JSON string
  Check('REST controller: no hand-written schema, with and without CRUD',
    not LRestDoc.Source.Contains('$ref') and
    not NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', False, True).Source.Contains('$ref'));
  Check('route group: OpenAPI metadata only with OpenAPI',
    LRoutesDoc.Source.Contains('.Produces<TArray<TOrder>>;') and LRoutesDoc.Source.Contains('.WithTags(''Orders'')') and
    not LRoutes.Source.Contains('.WithTags('));
  // bodies are bound by the framework, never parsed by hand
  Check('REST controller binds bodies with [MVCFromBody]',
    LRest.Source.Contains('function CreateItem([MVCFromBody] Item: TOrder): IMVCResponse;') and
    LRest.Source.Contains('function UpdateItem(ID: Integer; [MVCFromBody] Item: TOrder): IMVCResponse;') and
    not LRest.Source.Contains('Request.Body'));
  Check('route group binds bodies by type',
    LRoutes.Source.Contains('MapPost<TOrder>') and LRoutes.Source.Contains('MapPut<Integer, TOrder>') and
    not LRoutes.Source.Contains('Request.Body'));
  Check('default model class from the name', (DefaultModelClass('Orders') = 'TOrder') and
    (DefaultModelClass('Categories') = 'TCategory') and (DefaultModelClass('Address') = 'TAddressItem') and
    (DefaultModelClass('Stock') = 'TStockItem'), DefaultModelClass('Address'));
  Check('default model class: irregular and -es plurals', (DefaultModelClass('People') = 'TPerson') and
    (DefaultModelClass('SalesPeople') = 'TSalesPerson') and (DefaultModelClass('Children') = 'TChild') and
    (DefaultModelClass('Addresses') = 'TAddress') and (DefaultModelClass('Boxes') = 'TBox') and
    (DefaultModelClass('Wishes') = 'TWish') and (DefaultModelClass('Houses') = 'THouse'),
    DefaultModelClass('People') + ' ' + DefaultModelClass('Addresses') + ' ' + DefaultModelClass('Houses'));
  Check('a web and a REST controller of the same name do not collide',
    (LWeb.UnitName = 'Controllers.OrdersWebU') and (LWeb.TypeName = 'TOrdersWebController') and
    (LRest.UnitName = 'Controllers.OrdersU') and (LRest.TypeName = 'TOrdersController'),
    LWeb.UnitName + ' / ' + LRest.UnitName);
  Check('route call', LCallFmt = 'MapOrdersRoutes(%s.Prefix(''/api/orders''))', LCallFmt);

  AddAndCompile('REST controller (CRUD) in EngineConfigU', 'indydirect_with_crud', 'EngineConfigU.pas', LRest,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRest.UnitName, LRest.TypeName, Result);
    end, nil, [LModel]);
  AddAndCompile('REST controller in a WebModule (Apache)', 'apache_webapp_htmx', 'WebModuleU.pas', LRestPlain,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRestPlain.UnitName, LRestPlain.TypeName, Result);
    end, nil, [LModel]);
  AddAndCompile('web controller + view in a web app', 'indydirect_webapp_htmx', 'EngineConfigU.pas', LWeb,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LWeb.UnitName, LWeb.TypeName, Result);
    end,
    procedure(ADir: string)
    begin
      ForceDirectories(TPath.Combine(ADir, 'bin\templates\orders'));
      TFile.WriteAllText(TPath.Combine(ADir, 'bin\templates\orders\index.html'),
        NewViewSource('orders/index', 'Orders', False), TEncoding.UTF8);
    end);
  AddAndCompile('route group (CRUD) in a Minimal API project', 'indydirect_minimal_api_services', 'Routes.RootU.pas', LRoutes,
    function(S: string): TDMVCCodeEdits
    begin
      PlanRoutesRegistration(S, LRoutes.UnitName, LCallFmt, Result);
    end, nil, [LModel]);
  AddAndCompile('REST controller with Swagger metadata', 'indydirect_openapi_controllers', 'EngineConfigU.pas', LRestDoc,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRestDoc.UnitName, LRestDoc.TypeName, Result);
    end, nil, [LModel]);
  AddAndCompile('route group with OpenAPI metadata', 'indydirect_minimal_api_openapi', 'Routes.RootU.pas', LRoutesDoc,
    function(S: string): TDMVCCodeEdits
    begin
      PlanRoutesRegistration(S, LRoutesDoc.UnitName, LCallFmt, Result);
    end, nil, [LModel]);
  AddAndCompile('route group in a Minimal API web app', 'indydirect_minimal_api_web', 'Routes.RootU.pas', LRoutes,
    function(S: string): TDMVCCodeEdits
    begin
      PlanRoutesRegistration(S, LRoutes.UnitName, LCallFmt, Result);
    end, nil, [LModel]);

  // --- services: the planner on small sources
  LSource := 'unit S;'#13#10'interface'#13#10'procedure RegisterServices(Container: IMVCServiceContainer);'#13#10 +
    'implementation'#13#10'uses'#13#10'  System.SysUtils;'#13#10#13#10 +
    'procedure RegisterServices(Container: IMVCServiceContainer);'#13#10'begin'#13#10 +
    '  Container.RegisterType(TA, IA, TRegistrationType.Transient);'#13#10 +
    '  // Register other services here'#13#10'end;'#13#10'end.';
  Check('service: before the scaffold marker, in the implementation, unit used',
    PlanServiceRegistration(LSource, 'Services.OrdersU', 'TOrdersService', 'IOrdersService', LEdits) and
    Planned(LSource, LEdits).Contains('uses'#13#10'  Services.OrdersU,'#13#10'  System.SysUtils;') and
    Planned(LSource, LEdits).Contains(
      '  Container.RegisterType(TOrdersService, IOrdersService, TRegistrationType.SingletonPerRequest);'#13#10 +
      '  // Register other services here') and
    not Planned(LSource, LEdits).Contains(
      'procedure RegisterServices(Container: IMVCServiceContainer);'#13#10'  Container.'),
    Planned(LSource, LEdits));
  LSource := 'unit S;'#10'implementation'#10'procedure RegisterServices(const C: IMVCServiceContainer);'#10 +
    'begin'#10'    C.RegisterType(TA, IA,'#10'      TRegistrationType.Singleton);'#10'end;'#10'end.';
  Check('service: after a statement on two lines, its indent and receiver, LF source',
    PlanServiceRegistration(LSource, 'BU', 'TB', 'IB', LEdits) and
    Planned(LSource, LEdits).Contains('      TRegistrationType.Singleton);'#10 +
      '    C.RegisterType(TB, IB, TRegistrationType.SingletonPerRequest);'#10'end;') and
    not Planned(LSource, LEdits).Contains(#13), Planned(LSource, LEdits));
  LSource := 'unit S;'#13#10'implementation'#13#10'procedure RegisterServices(Container: IMVCServiceContainer);'#13#10 +
    'begin'#13#10'end;'#13#10'end.';
  Check('service: empty RegisterServices, at the end of the body',
    PlanServiceRegistration(LSource, 'BU', 'TB', 'IB', LEdits) and
    Planned(LSource, LEdits).Contains('begin'#13#10 +
      '  Container.RegisterType(TB, IB, TRegistrationType.SingletonPerRequest);'#13#10'end;'),
    Planned(LSource, LEdits));
  LSource := 'implementation'#13#10'uses BU;'#13#10'procedure RegisterServices(C: IMVCServiceContainer);'#13#10 +
    'begin'#13#10'  C.RegisterType(TB, IB, TRegistrationType.Transient);'#13#10'end;';
  Check('service: already registered, nothing planned',
    not PlanServiceRegistration(LSource, 'BU', 'TB', 'IB', LEdits) and (Length(LEdits) = 0));
  Check('service: no RegisterServices, nothing planned',
    not PlanServiceRegistration('unit A; implementation end.', 'BU', 'TB', 'IB', LEdits) and
    (Length(LEdits) = 0));

  // --- every generated project with a service container accepts a service
  LControllerHosts := 0;
  LRefused := 0;
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
    begin
      LSource := TFile.ReadAllText(LFile, TEncoding.UTF8);
      if TRegEx.IsMatch(LSource, '(?im)^procedure\s+RegisterServices\b') then
      begin
        Inc(LControllerHosts);
        if not PlanServiceRegistration(LSource, 'Services.OrdersU', 'TOrdersService', 'IOrdersService', LEdits) then
        begin
          Inc(LRefused);
          Log('    no service insertion point: ' + LFile);
        end;
      end;
    end;
  Check(Format('every generated service container accepts a service (%d)', [LControllerHosts]),
    (LRefused = 0) and (LControllerHosts > 0));

  // --- service and controller sources
  LService := NewService('Orders', 'TOrder', 'Entities.OrderU', True, False);
  LServiceAR := NewService('Orders', 'TOrder', 'Entities.OrderU', True, True);
  LServicePlain := NewService('Orders', '', '', False, False);
  LRestSvc := NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, False, True);
  LRestSvcDoc := NewRestController('Orders', 'orders', 'TOrder', 'Entities.OrderU', True, True, True);
  // --- the model: its own unit, found when the project declares it
  Check('model unit name', (ModelUnitName('TOrder') = 'Entities.OrderU') and
    (ModelUnitName('Order') = 'Entities.OrderU'), ModelUnitName('TOrder'));
  Check('declared class found, ActiveRecord or not',
    DeclaresClass('type'#13#10'  TOrder = class'#13#10'  end;', 'TOrder', LIsAR) and not LIsAR and
    DeclaresClass('type'#13#10'  [MVCTable(''orders'')]'#13#10'  TOrder = class(TMVCActiveRecord)', 'TOrder', LIsAR) and LIsAR and
    DeclaresClass('type'#10'  TOrder=class(TMyEntity)'#10, 'TOrder', LIsAR) and not LIsAR);
  Check('not a declaration: forward, class reference, another class, a use',
    not DeclaresClass('type'#13#10'  TOrder = class;', 'TOrder', LIsAR) and
    not DeclaresClass('type'#13#10'  TOrder = class of TBase;', 'TOrder', LIsAR) and
    not DeclaresClass('type'#13#10'  TOrderItem = class', 'TOrder', LIsAR) and
    not DeclaresClass('  lOrder := TOrder.Create;', 'TOrder', LIsAR));
  Check('plain model: a class with ID and a required Name',
    (LModel.UnitName = 'Entities.OrderU') and (LModel.TypeName = 'TOrder') and
    LModel.Source.Contains('TOrder = class') and LModel.Source.Contains('property ID: Integer') and
    LModel.Source.Contains('[MVCRequired]') and not LModel.Source.Contains('TMVCActiveRecord'), LModel.Source);
  Check('ActiveRecord model: entity on the table, autogenerated nullable key',
    LModelAR.Source.Contains('[MVCTable(''orders'')]') and
    LModelAR.Source.Contains('TOrder = class(TMVCActiveRecord)') and
    LModelAR.Source.Contains('[MVCTableField(''id'', [foPrimaryKey, foAutoGenerated])]') and
    LModelAR.Source.Contains('fID: NullableInt64;'), LModelAR.Source);

  // --- service and controller: they use the model, never declare it, never touch its fields
  Check('service: unit, interface, class, the model from its unit',
    (LService.UnitName = 'Services.OrdersU') and (LService.TypeName = 'TOrdersService') and
    (ServiceInterfaceName('Orders') = 'IOrdersService') and
    LService.Source.Contains('IOrdersService = interface') and
    LService.Source.Contains('TOrdersService = class(TInterfacedObject, IOrdersService)') and
    LService.Source.Contains('  Entities.OrderU;') and not LService.Source.Contains('TOrder = class') and
    LService.Source.Contains('function Add(const Item: TOrder): string;') and
    TRegEx.IsMatch(LService.Source, '\[''\{[0-9A-F-]{36}\}''\]'), LService.Source);
  Check('service: no HTTP, no model field', not LService.Source.Contains('MVCFramework.Commons') and
    not LService.Source.Contains('HTTP_STATUS') and not LService.Source.Contains('EMVCException') and
    not LService.Source.Contains('Item.ID') and not LService.Source.Contains('Item.Name'));
  Check('ActiveRecord service: CRUD implemented, key from the URL, rows freed',
    LServiceAR.Source.Contains('Result := TMVCActiveRecord.All<TOrder>;') and
    LServiceAR.Source.Contains('Result := TMVCActiveRecord.GetByPK<TOrder>(ID, False);') and
    LServiceAR.Source.Contains('Result := Item.PKAsURLSegment;') and
    LServiceAR.Source.Contains('Item.SetPK(ID);') and LServiceAR.Source.Contains('lItem.Free;') and
    not LServiceAR.Source.Contains('Item.ID'), LServiceAR.Source);
  Check('service without CRUD: no model, one example method, no uses',
    not TRegEx.IsMatch(LServicePlain.Source, '\bTOrder\b') and LServicePlain.Source.Contains('function Hello(') and
    not TRegEx.IsMatch(LServicePlain.Source, '(?m)^uses'), LServicePlain.Source);
  Check('controller through a service: injected, key from the service, 404 on nil',
    LRestSvc.Source.Contains('[MVCInject]') and
    LRestSvc.Source.Contains('constructor Create(const Service: IOrdersService); reintroduce;') and
    LRestSvc.Source.Contains('Services.OrdersU,') and LRestSvc.Source.Contains('  Entities.OrderU;') and
    not LRestSvc.Source.Contains('TOrder = class') and
    LRestSvc.Source.Contains('CreatedResponse(''/api/orders/'' + fService.Add(Item))') and
    LRestSvc.Source.Contains('fService.Replace(ID, Item);') and
    LRestSvc.Source.Contains('Exit(NotFoundResponse);'), LRestSvc.Source);
  Check('controller without a service: the model from its unit, no model field',
    not LRest.Source.Contains('TOrder = class') and LRest.Source.Contains('  Entities.OrderU;') and
    not LRest.Source.Contains('MVCInject') and not LRest.Source.Contains('Services.') and
    not LRest.Source.Contains('Item.ID'), LRest.Source);

  // --- for real: services wired into RegisterServices, compiled
  AddAndCompile('service (CRUD) in a controller project', 'with_service_container', 'ServicesU.pas', LService,
    function(S: string): TDMVCCodeEdits
    begin
      PlanServiceRegistration(S, LService.UnitName, LService.TypeName, 'IOrdersService', Result);
    end, nil, [LModel]);
  AddAndCompile('service (no CRUD) in a Minimal API project', 'indydirect_minimal_api_services', 'ServicesU.pas',
    LServicePlain,
    function(S: string): TDMVCCodeEdits
    begin
      PlanServiceRegistration(S, LServicePlain.UnitName, LServicePlain.TypeName, 'IOrdersService', Result);
    end);
  LServiceWired := False;
  AddAndCompile('REST controller through a service', 'with_service_container', 'EngineConfigU.pas', LRestSvc,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRestSvc.UnitName, LRestSvc.TypeName, Result);
    end,
    procedure(ADir: string)
    var
      LHost, LText: string;
      LServiceEdits: TDMVCCodeEdits;
    begin
      // what the menu does before the controller: the service, registered
      LHost := TPath.Combine(ADir, 'ServicesU.pas');
      LText := TFile.ReadAllText(LHost, TEncoding.UTF8);
      LServiceWired := PlanServiceRegistration(LText, LService.UnitName, LService.TypeName, 'IOrdersService',
        LServiceEdits);
      TFile.WriteAllText(LHost, ApplyEdits(LText, LServiceEdits), TEncoding.UTF8);
    end, [LModel, LService]);
  Check('REST controller through a service: the service registered first', LServiceWired);
  // the project has an ActiveRecord connection: entity model, service implemented with ActiveRecord
  LServiceWired := False;
  AddAndCompile('REST controller through an ActiveRecord service', 'with_activerecord', 'EngineConfigU.pas',
    LRestSvc,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRestSvc.UnitName, LRestSvc.TypeName, Result);
    end,
    procedure(ADir: string)
    var
      LHost, LText: string;
      LServiceEdits: TDMVCCodeEdits;
    begin
      LHost := TPath.Combine(ADir, 'ServicesU.pas');
      LText := TFile.ReadAllText(LHost, TEncoding.UTF8);
      LServiceWired := PlanServiceRegistration(LText, LServiceAR.UnitName, LServiceAR.TypeName, 'IOrdersService',
        LServiceEdits);
      TFile.WriteAllText(LHost, ApplyEdits(LText, LServiceEdits), TEncoding.UTF8);
    end, [LModelAR, LServiceAR]);
  Check('REST controller through an ActiveRecord service: the service registered first', LServiceWired);

  // --- database connection: the table against the real sources
  LDmvcSources := TPath.GetFullPath(TPath.Combine(ExtractFilePath(ParamStr(0)), '..\..\sources'));
  LFireDACSources := '';
  if GDelphiPath <> '' then
    LFireDACSources := TPath.GetFullPath(TPath.Combine(GDelphiPath, '..\source\data\firedac'));
  LDriverIDs := '';
  if TFile.Exists(TPath.Combine(LFireDACSources, 'FireDAC.Stan.Consts.pas')) then
    LDriverIDs := TFile.ReadAllText(TPath.Combine(LFireDACSources, 'FireDAC.Stan.Consts.pas'));
  Check('database: 7 databases', Length(Databases) = 7);
  for LDatabase in Databases do
  begin
    Check('database ' + LDatabase.Caption + ': SQL generator unit exists',
      TFile.Exists(TPath.Combine(LDmvcSources, LDatabase.GeneratorUnit + '.pas')), LDatabase.GeneratorUnit);
    if LFireDACSources <> '' then
    begin
      Check('database ' + LDatabase.Caption + ': FireDAC driver unit exists',
        TFile.Exists(TPath.Combine(LFireDACSources, LDatabase.PhysUnit + '.pas')), LDatabase.PhysUnit);
      Check('database ' + LDatabase.Caption + ': DriverID is a FireDAC S_FD_*Id',
        TRegEx.IsMatch(LDriverIDs, '(?m)^\s*S_FD_\w+Id\s*=\s*''' + LDatabase.DriverID + ''';'), LDatabase.DriverID);
    end;
    LSource := NewDatabaseConfig(LDatabase, 'MainDB').Source;
    Check('database ' + LDatabase.Caption + ': both units, the DriverID, no inline var',
      LSource.Contains('  ' + LDatabase.PhysUnit + ',') and LSource.Contains('  ' + LDatabase.GeneratorUnit + ',') and
      LSource.Contains('FDManager.AddConnectionDef(CON_DEF_NAME, ''' + LDatabase.DriverID + ''', lParams);') and
      not TRegEx.IsMatch(LSource, '(?m)^\s*var\s+\w+\s*:='), LSource);
    Check('database ' + LDatabase.Caption + ': only the parameters the driver has',
      (LSource.Contains('''Server=''') = LDatabase.HasServer) and (LSource.Contains('''Port=''') = LDatabase.HasPort) and
      (LSource.Contains('User_Name=') = not LDatabase.IsSQLite), LSource);
  end;
  for LDatabase in Databases do
    if LDatabase.IsSQLite then
    begin
      LSource := NewDatabaseConfig(LDatabase, 'MainDB').Source;
      Check('database SQLite: static link only from 10.4, file next to the executable, folder created',
        LSource.Contains('{$IF CompilerVersion >= 34}') and LSource.Contains('FireDAC.Phys.SQLiteWrapper.Stat,') and
        LSource.Contains('TPath.Combine(AppPath,') and LSource.Contains('ForceDirectories('), LSource);
      Check('database SQLite: .env without user and password',
        not DatabaseEnvLines(LDatabase).Contains('db.user') and DatabaseEnvLines(LDatabase).Contains('db.database='));
    end
    else if LDatabase.HasPort then
      Check('database ' + LDatabase.Caption + ': .env with port and user',
        DatabaseEnvLines(LDatabase).Contains('db.port=' + LDatabase.DefaultPort) and
        DatabaseEnvLines(LDatabase).Contains('db.user='));

  // --- database connection: the planner on small sources
  LSource := 'unit E;'#13#10'interface'#13#10'implementation'#13#10'uses'#13#10'  MVCFramework.Commons;'#13#10 +
    'procedure ConfigureEngine(AEngine: TMVCEngine);'#13#10'begin'#13#10'  AEngine.AddController(TA);'#13#10 +
    '  // Controllers - END'#13#10#13#10'  // Middleware'#13#10'end;'#13#10'end.';
  Check('database: after the controllers marker, both units used',
    PlanDatabaseRegistration(LSource, 'FDConnectionConfigU', LEdits) and
    Planned(LSource, LEdits).Contains('  // Controllers - END'#13#10 +
      '  // ActiveRecord: the connection of FDConnectionConfigU, one per request'#13#10 +
      '  SetupDatabaseConnection;'#13#10 +
      '  AEngine.AddMiddleware(TMVCActiveRecordMiddleware.Create(CON_DEF_NAME));'#13#10) and
    Planned(LSource, LEdits).Contains('uses'#13#10'  MVCFramework.Middleware.ActiveRecord, FDConnectionConfigU,'#13#10 +
      '  MVCFramework.Commons;'), Planned(LSource, LEdits));
  LSource := 'unit W;'#10'implementation'#10'procedure T.WebModuleCreate;'#10'begin'#10 +
    '  fMVC.AddController(TA);'#10'  fMVC.AddMiddleware(TB.Create);'#10'end;'#10'end.';
  Check('database: no marker, after the last AddController, its receiver, LF source',
    PlanDatabaseRegistration(LSource, 'FDConnectionConfigU', LEdits) and
    Planned(LSource, LEdits).Contains('  fMVC.AddController(TA);'#10 +
      '  // ActiveRecord: the connection of FDConnectionConfigU, one per request'#10 +
      '  SetupDatabaseConnection;'#10'  fMVC.AddMiddleware(TMVCActiveRecordMiddleware.Create(CON_DEF_NAME));'#10 +
      '  fMVC.AddMiddleware(TB.Create);') and not Planned(LSource, LEdits).Contains(#13) and
    // no uses clause in the source: exactly one is created, with both units
    Planned(LSource, LEdits).Contains('uses'#10'  MVCFramework.Middleware.ActiveRecord, FDConnectionConfigU;') and
    (TRegEx.Matches(Planned(LSource, LEdits), '(?m)^uses\b').Count = 1), Planned(LSource, LEdits));
  LSource := 'implementation'#13#10'begin'#13#10'  E.AddController(TA);'#13#10 +
    '  E.AddMiddleware(TMVCActiveRecordMiddleware.Create(''x''));'#13#10'end;';
  Check('database: a project with its ActiveRecord connection is refused',
    not PlanDatabaseRegistration(LSource, 'FDConnectionConfigU', LEdits) and (Length(LEdits) = 0));
  Check('database: no AddController, nothing planned',
    not PlanDatabaseRegistration('unit A; implementation end.', 'FDConnectionConfigU', LEdits) and
    (Length(LEdits) = 0));

  // --- every controller project takes a connection, unless it has one; the wizard's
  // ActiveRecord option comes with the SQLite units its .ini enables
  LControllerHosts := 0;
  LRefused := 0;
  LWrongKind := 0;
  for LDir in ACaseDirs do
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
    begin
      LSource := TFile.ReadAllText(LFile, TEncoding.UTF8);
      if not LSource.Contains('.AddController(') then
        Continue;
      if LSource.Contains('TMVCActiveRecordMiddleware') then
      begin
        if PlanDatabaseRegistration(LSource, 'FDConnectionConfigU', LEdits) then
          Inc(LRefused);
        if not (LSource.Contains('  FireDAC.Phys.SQLite,') and LSource.Contains('  MVCFramework.SQLGenerators.Sqlite,')) or
          not TDirectory.Exists(TPath.Combine(LDir, 'bin\data')) then
        begin
          Inc(LWrongKind);
          Log('    ActiveRecord without the SQLite units or bin\data: ' + LFile);
        end;
      end
      else
      begin
        Inc(LControllerHosts);
        if not PlanDatabaseRegistration(LSource, 'FDConnectionConfigU', LEdits) then
        begin
          Inc(LRefused);
          Log('    no database insertion point: ' + LFile);
        end;
      end;
    end;
  Check(Format('every controller project without ActiveRecord takes a connection (%d), the others refuse it',
    [LControllerHosts]), (LRefused = 0) and (LControllerHosts > 0));
  Check('wizard ActiveRecord option: SQLite driver, SQLite generator and bin\data', LWrongKind = 0);

  // --- for real: one project per database, compiled
  for LDatabase in Databases do
  begin
    LDbUnit := NewDatabaseConfig(LDatabase, 'MainDB');
    AddAndCompile('database ' + LDatabase.Caption, 'indydirect_with_crud', 'EngineConfigU.pas', LDbUnit,
      function(S: string): TDMVCCodeEdits
      begin
        PlanDatabaseRegistration(S, 'FDConnectionConfigU', Result);
      end);
  end;
  AddAndCompile('REST controller through a service, Swagger metadata', 'indydirect_openapi_controllers',
    'EngineConfigU.pas', LRestSvcDoc,
    function(S: string): TDMVCCodeEdits
    begin
      PlanControllerRegistration(S, LRestSvcDoc.UnitName, LRestSvcDoc.TypeName, Result);
    end,
    procedure(ADir: string)
    begin
      // no container in this project: only the units, for the compiler
      TFile.WriteAllText(TPath.Combine(ADir, LService.FileName), LService.Source, TEncoding.UTF8);
      TFile.WriteAllText(TPath.Combine(ADir, LModel.FileName), LModel.Source, TEncoding.UTF8);
    end);

  // --- HTTP and endpoint filters: the units
  LHTTPFilter := NewFilter('Timing', False, LHTTPCall);
  LEndpointFilter := NewFilter('Timing', True, LEndpointCall);
  Check('HTTP filter: unit, function, registration, code before and after ANext()',
    (LHTTPFilter.UnitName = 'HTTPFilters.TimingU') and (LHTTPFilter.TypeName = 'TimingHTTPFilter') and
    (LHTTPCall = 'Use(TimingHTTPFilter())') and LHTTPFilter.Source.Contains('unit HTTPFilters.TimingU;') and
    LHTTPFilter.Source.Contains('function TimingHTTPFilter: TMVCHTTPFilter;') and
    TRegEx.IsMatch(LHTTPFilter.Source, 'StartNew;\s+ANext\(\);\s+//[^\n]*\n\s+AContext\.Response\.SetCustomHeader\(') and
    LHTTPFilter.Source.Contains('Format(''timing;dur=%.1f''') and not LHTTPFilter.Source.Contains('{{'),
    LHTTPFilter.Source);
  Check('endpoint filter: unit, function, registration, the target, the answer of ANext()',
    (LEndpointFilter.UnitName = 'EndpointFilters.TimingU') and (LEndpointFilter.TypeName = 'TimingEndpointFilter') and
    (LEndpointCall = 'Use(TimingEndpointFilter())') and
    LEndpointFilter.Source.Contains('function TimingEndpointFilter: TMVCEndpointFilter;') and
    LEndpointFilter.Source.Contains('AContext.ActionQualifiedName') and
    LEndpointFilter.Source.Contains('Result := ANext();') and not LEndpointFilter.Source.Contains('{{'),
    LEndpointFilter.Source);

  // --- filters: the planner on small sources
  LSource := 'unit E;'#13#10'interface'#13#10'procedure ConfigureEngine(AEngine: TMVCEngine);'#13#10 +
    'implementation'#13#10'uses'#13#10'  MVCFramework.Commons;'#13#10#13#10 +
    'procedure ConfigureEngine(AEngine: TMVCEngine);'#13#10'begin'#13#10'  AEngine.AddController(TA);'#13#10 +
    'end;'#13#10'end.';
  Check('filter: at the end of ConfigureEngine, on its parameter, unit used',
    PlanFilterRegistration(LSource, LHTTPFilter.UnitName, LHTTPCall, LEdits) and
    Planned(LSource, LEdits).Contains('  AEngine.AddController(TA);'#13#10 +
      '  AEngine.Use(TimingHTTPFilter());'#13#10'end;') and
    Planned(LSource, LEdits).Contains('uses'#13#10'  HTTPFilters.TimingU,'#13#10'  MVCFramework.Commons;') and
    not Planned(LSource, LEdits).Contains('TMVCEngine);'#13#10'  AEngine.Use'), Planned(LSource, LEdits));
  LSource := 'unit W;'#10'implementation'#10'procedure TW.WebModuleCreate(Sender: TObject);'#10'begin'#10 +
    '  fMVC := TMVCEngine.Create(Self,'#10'    procedure(AConfig: TMVCConfig)'#10'    begin'#10'    end);'#10 +
    '  fMVC.AddController(TA);'#10'end;'#10#10'procedure TW.WebModuleDestroy(Sender: TObject);'#10'begin'#10 +
    '  fMVC.Free;'#10'end;'#10'end.';
  Check('filter: in a WebModule, at the end of the routine that creates the engine, LF source',
    PlanFilterRegistration(LSource, LEndpointFilter.UnitName, LEndpointCall, LEdits) and
    Planned(LSource, LEdits).Contains('  fMVC.AddController(TA);'#10 +
      '  fMVC.Use(TimingEndpointFilter());'#10'end;'#10#10'procedure TW.WebModuleDestroy') and
    Planned(LSource, LEdits).Contains('uses'#10'  EndpointFilters.TimingU;') and
    not Planned(LSource, LEdits).Contains(#13), Planned(LSource, LEdits));
  Check('filter: refused where the engine goes to ConfigureEngine, when registered already, without an engine',
    not PlanFilterRegistration('implementation'#13#10'procedure TS.Start;'#13#10'begin'#13#10 +
      '  lEngine := TMVCEngine.Create;'#13#10'  ConfigureEngine(lEngine);'#13#10'end;', 'BU', 'Use(BF())',
      LEdits) and (Length(LEdits) = 0) and
    not PlanFilterRegistration('implementation'#13#10'uses BU;'#13#10'procedure ConfigureEngine(E: TMVCEngine);'#13#10 +
      'begin'#13#10'  E.Use(BF());'#13#10'end;', 'BU', 'Use(BF())', LEdits) and
    (Length(LEdits) = 0) and
    not PlanFilterRegistration('unit A; implementation end.', 'BU', 'Use(BF())', LEdits) and
    (Length(LEdits) = 0));

  // --- every generated project takes a filter, in exactly one unit (the menu wires into the first that accepts)
  LWrongKind := 0;
  for LDir in ACaseDirs do
  begin
    LFilterHosts := 0;
    for LFile in TDirectory.GetFiles(LDir, '*.pas') do
      if PlanFilterRegistration(TFile.ReadAllText(LFile, TEncoding.UTF8), LHTTPFilter.UnitName, LHTTPCall, LEdits) then
        Inc(LFilterHosts);
    if LFilterHosts <> 1 then
    begin
      Inc(LWrongKind);
      Log(Format('    %d filter insertion points: %s', [LFilterHosts, LDir]));
    end;
  end;
  Check(Format('every generated project takes a filter in exactly one unit (%d)', [Length(ACaseDirs)]),
    LWrongKind = 0);

  // --- filters for real, compiled; the last copies of these cases, left to be started by hand
  AddFiltersAndCompile('HTTP + endpoint filter in a controller project', 'indydirect_with_crud', 'EngineConfigU.pas');
  AddFiltersAndCompile('HTTP + endpoint filter in a Minimal API project', 'indydirect_minimal_api_services',
    'EngineConfigU.pas');
  AddFiltersAndCompile('HTTP + endpoint filter in a WebModule (Apache)', 'apache_webapp_htmx', 'WebModuleU.pas');

  Result := Length(LFailures) = 0;
end;

{ The MCP option outside the generation cases: the Project Manager item, how
  the menu recognises an MCP project, and the check on the library path. }
function RunMCPTests(const ACaseDirs: TArray<string>): Boolean;
var
  LFailed: Boolean;

  procedure Check(const AName: string; ACondition: Boolean; const ADetail: string = '');
  begin
    if ACondition then
      Log('  [PASS] ' + AName)
    else
    begin
      Log('  [FAIL] ' + AName + ' ' + ADetail);
      LFailed := True;
    end;
  end;

  procedure FakeLibrary(const AFolder, AVersion: string);
  begin
    ForceDirectories(AFolder);
    TFile.WriteAllText(TPath.Combine(AFolder, 'MVCFramework.MCP.Server.pas'), 'unit MVCFramework.MCP.Server;');
    if AVersion <> '' then
      TFile.WriteAllText(TPath.Combine(AFolder, 'MVCFramework.MCP.Types.pas'),
        'const' + sLineBreak + '  MCP_SERVER_LIBRARY_VERSION = ''' + AVersion + ''';');
  end;

var
  LDir, LDpr, LError, LRoot, LFolder, LVersion, LWarning: string;
  LMissing: Boolean;
  LWrong: Integer;
  LUnit: TDMVCNewUnit;
begin
  Log('');
  Log('=== MCP: Project Manager item and library check ===');
  LFailed := False;

  LWrong := 0;
  for LDir in ACaseDirs do
    if IsMCPProject(TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dpr'), TEncoding.UTF8)) <>
      TFile.Exists(TPath.Combine(LDir, 'Tools.SampleU.pas')) then
    begin
      Inc(LWrong);
      Log('    wrong MCP detection: ' + LDir);
    end;
  Check(Format('MCP project detected from the .dpr in every generated project (%d)', [Length(ACaseDirs)]),
    LWrong = 0);

  // the Project Manager menu hides the HTTP API items in a project without controllers
  Check('"MCP Server" projects register no controller of their own',
    not RegistersControllers(TFile.ReadAllText(TPath.Combine(GOutputDir, 'mcp_preset\EngineConfigU.pas'), TEncoding.UTF8)) and
    not RegistersControllers(TFile.ReadAllText(TPath.Combine(GOutputDir, 'webbroker_mcp_preset\EngineConfigU.pas'), TEncoding.UTF8)) and
    not RegistersControllers(TFile.ReadAllText(TPath.Combine(GOutputDir, 'winservice_indydirect_mcp_preset\EngineConfigU.pas'), TEncoding.UTF8)));
  Check('a REST project with MCP registers its controllers',
    RegistersControllers(TFile.ReadAllText(TPath.Combine(GOutputDir, 'indydirect_mcp_rest_bridge\EngineConfigU.pas'), TEncoding.UTF8)));

  LUnit := NewMCPToolProvider('Orders');
  Check('tool provider: unit, class, a tool name of its own, self-registration',
    (LUnit.UnitName = 'Tools.OrdersU') and (LUnit.FileName = 'Tools.OrdersU.pas') and
    (LUnit.TypeName = 'TOrdersTools') and LUnit.Source.Contains('unit Tools.OrdersU;') and
    LUnit.Source.Contains('TOrdersTools = class(TMCPToolProvider)') and
    LUnit.Source.Contains('[MCPTool(''orders_hello'',') and
    LUnit.Source.Contains('TMCPServer.Instance.RegisterToolProvider(TOrdersTools);') and
    not LUnit.Source.Contains('{{'), LUnit.Source);

  // what the IDE does with the new unit: it goes in the .dpr, nothing else changes
  LDir := TPath.GetFullPath(TPath.Combine(GOutputDir, '_mcp_item'));
  if TDirectory.Exists(LDir) then
    TDirectory.Delete(LDir, True);
  TDirectory.Copy(TPath.GetFullPath(TPath.Combine(GOutputDir, 'mcp_preset')), LDir);
  TFile.WriteAllText(TPath.Combine(LDir, LUnit.FileName), LUnit.Source, TEncoding.UTF8);
  LDpr := TFile.ReadAllText(TPath.Combine(LDir, 'TestProject.dpr'), TEncoding.UTF8);
  Check('the generated .dpr has the provider unit to add next to',
    LDpr.Contains('  Tools.SampleU in ''Tools.SampleU.pas'','));
  TFile.WriteAllText(TPath.Combine(LDir, 'TestProject.dpr'),
    LDpr.Replace('  Tools.SampleU in ''Tools.SampleU.pas'',',
      '  Tools.SampleU in ''Tools.SampleU.pas'',' + sLineBreak + '  Tools.OrdersU in ''Tools.OrdersU.pas'','), TEncoding.UTF8);
  if GSkipCompile or (GMCPSources = '') then
    Check('second tool provider (generated, compile skipped)', True)
  else
    Check('second tool provider compiles', CompileProject(LDir, 'TestProject', LError), LError);

  // --- the library path check
  Check('versions', MCPVersionAtLeast('0.9.0', '0.9.0') and MCPVersionAtLeast('0.10.0', '0.9.0') and
    MCPVersionAtLeast('1.0.0', '0.9.0') and MCPVersionAtLeast('0.9.1-beta', '0.9.0') and
    not MCPVersionAtLeast('0.8.9', '0.9.0') and not MCPVersionAtLeast('0.8', '0.9.0') and
    not MCPVersionAtLeast('', '0.9.0'));
  LRoot := TPath.GetFullPath(TPath.Combine(GOutputDir, '_mcp_library'));
  if TDirectory.Exists(LRoot) then
    TDirectory.Delete(LRoot, True);
  FakeLibrary(TPath.Combine(LRoot, 'old'), '0.8.0');
  FakeLibrary(TPath.Combine(LRoot, 'good'), MCP_LIBRARY_MIN_VERSION); // tracks the minimum
  FakeLibrary(TPath.Combine(LRoot, 'noversion'), '');
  ForceDirectories(TPath.Combine(LRoot, 'empty'));

  LWarning := MCPLibraryWarning('C:\nowhere;' + TPath.Combine(LRoot, 'empty'));
  Check('library missing: a warning with where to get it',
    LWarning.Contains('not in the library path') and LWarning.Contains(MCP_LIBRARY_URL), LWarning);
  Check('empty library path: the same warning', MCPLibraryWarning('').Contains(MCP_LIBRARY_URL));
  LWarning := MCPLibraryWarning(TPath.Combine(LRoot, 'empty') + ';' + TPath.Combine(LRoot, 'old'));
  Check('library too old: a warning with the version found',
    LWarning.Contains('0.8.0') and LWarning.Contains(MCP_LIBRARY_MIN_VERSION) and
    LWarning.Contains(MCP_LIBRARY_URL), LWarning);
  Check('library without a readable version: a warning',
    MCPLibraryWarning(TPath.Combine(LRoot, 'noversion')) <> '');
  Check('quoted entries and characters a path cannot have: no exception, the library is still found',
    (MCPLibraryWarning('"' + TPath.Combine(LRoot, 'good') + '"') = '') and
    (MCPLibraryWarning('C:\a<b>|c;"C:\x"y;' + TPath.Combine(LRoot, 'good') + '\') = '') and
    (MCPLibraryWarning('C:\a<b>|c') <> ''));
  Check('library found: no warning',
    MCPLibraryWarning(' ' + TPath.Combine(LRoot, 'empty') + ' ; ' + TPath.Combine(LRoot, 'good') + ' ;') = '');
  SetEnvironmentVariable('DMVC_MCP_TEST_ROOT', PChar(LRoot));
  Check('$(NAME) in the library path is expanded from the environment',
    FindMCPLibrary('$(DMVC_MCP_TEST_ROOT)\good', LFolder, LVersion) and (LVersion = MCP_LIBRARY_MIN_VERSION) and
    (MCPLibraryWarning('$(DMVC_MCP_NOT_SET)\good;$(DMVC_MCP_TEST_ROOT)\good') = ''), LFolder + ' ' + LVersion);
  if GMCPSources <> '' then
    Check('the real library is found and is recent enough', MCPLibraryWarning(GMCPSources) = '',
      MCPLibraryWarning(GMCPSources));

  // --- the note on the wizard's Options page tells missing from too old
  LWarning := MCPLibraryNote(TPath.Combine(LRoot, 'empty'), LMissing);
  Check('Options note, library missing: says so', LMissing and LWarning.Contains('is not in the IDE library path'),
    LWarning);
  LWarning := MCPLibraryNote(TPath.Combine(LRoot, 'old'), LMissing);
  Check('Options note, library too old: names the version found and does not call it missing',
    LMissing and LWarning.Contains('0.8.0') and LWarning.Contains(MCP_LIBRARY_MIN_VERSION) and
    not LWarning.Contains('is not in the IDE library path'), LWarning);
  LWarning := MCPLibraryNote(TPath.Combine(LRoot, 'noversion'), LMissing);
  Check('Options note, library without a version: asks to update, does not call it missing',
    LMissing and not LWarning.Contains('is not in the IDE library path'), LWarning);
  LWarning := MCPLibraryNote(TPath.Combine(LRoot, 'good'), LMissing);
  Check('Options note, library found: not missing, with the version',
    (not LMissing) and LWarning.Contains('found') and LWarning.Contains(MCP_LIBRARY_MIN_VERSION), LWarning);

  Result := not LFailed;
end;

{ ExeWatch: where the SDK is looked for, and what the generated project is told to add to its search path. }
function RunExeWatchTests: Boolean;
var
  LFailed: Boolean;

  procedure Check(const AName: string; ACondition: Boolean; const ADetail: string = '');
  begin
    if ACondition then
      Log('  [PASS] ' + AName)
    else
    begin
      Log('  [FAIL] ' + AName + ' ' + ADetail);
      LFailed := True;
    end;
  end;

  procedure FakeSDK(const AFolder, AVersion: string);
  begin
    ForceDirectories(AFolder);
    TFile.WriteAllText(TPath.Combine(AFolder, 'ExeWatchSDKv1.pas'),
      'unit ExeWatchSDKv1;' + sLineBreak + 'const' + sLineBreak + '  EXEWATCH_SDK_VERSION = ''' + AVersion + ''';');
  end;

var
  LRoot, LLib, LEnv, LEmpty, LNoVersion, LFolder, LVersion, LSaved, LURL: string;
begin
  Log('');
  Log('=== ExeWatch: SDK check ===');
  LFailed := False;
  LRoot := TPath.GetFullPath(TPath.Combine(GOutputDir, '_exewatch_sdk'));
  if TDirectory.Exists(LRoot) then
    TDirectory.Delete(LRoot, True);
  LLib := TPath.Combine(LRoot, 'lib');
  LEnv := TPath.Combine(LRoot, 'env');
  LEmpty := TPath.Combine(LRoot, 'empty');
  LNoVersion := TPath.Combine(LRoot, 'noversion');
  FakeSDK(LLib, '0.25.0');
  FakeSDK(LEnv, '0.24.0');
  FakeSDK(LNoVersion, '');
  ForceDirectories(LEmpty);
  LSaved := GetEnvironmentVariable(EXEWATCH_SDK_ENV);
  try
    SetEnvironmentVariable(PChar(EXEWATCH_SDK_ENV), nil);
    Check('nowhere: not found, no text, nothing to add to the project',
      (FindExeWatchSDK('C:\nowhere;' + LEmpty, LFolder, LVersion) = eslNotFound) and (LFolder = '') and
      (LVersion = '') and (ExeWatchSDKDescription(LEmpty) = '') and (ExeWatchSDKProjectSearchPath(LEmpty) = ''));
    Check('empty library path: not found', FindExeWatchSDK('', LFolder, LVersion) = eslNotFound);
    Check('in the library path: found, version read, the project adds nothing',
      (FindExeWatchSDK(' ' + LEmpty + ' ; "' + LLib + '" ;', LFolder, LVersion) = eslLibraryPath) and
      (LFolder = LLib) and (LVersion = '0.25.0') and (ExeWatchSDKProjectSearchPath(LLib) = '') and
      ExeWatchSDKDescription(LLib).Contains('0.25.0') and ExeWatchSDKDescription(LLib).Contains(LLib), LFolder);
    Check('a version that cannot be read: found all the same',
      (FindExeWatchSDK(LNoVersion, LFolder, LVersion) = eslLibraryPath) and (LVersion = '') and
      (ExeWatchSDKDescription(LNoVersion) <> ''));
    Check('characters a path cannot have: no exception, the SDK is still found',
      (FindExeWatchSDK('C:\a<b>|c;"C:\x"y;' + LLib, LFolder, LVersion) = eslLibraryPath) and
      (FindExeWatchSDK('C:\a<b>|c', LFolder, LVersion) = eslNotFound));

    SetEnvironmentVariable(PChar(EXEWATCH_SDK_ENV), PChar(LEnv));
    Check('only EXEWATCH_SDK: found through it, the project adds $(' + EXEWATCH_SDK_ENV + ')',
      (FindExeWatchSDK(LEmpty, LFolder, LVersion) = eslEnvironment) and (LFolder = LEnv) and (LVersion = '0.24.0') and
      (ExeWatchSDKProjectSearchPath(LEmpty) = '$(EXEWATCH_SDK)') and (ExeWatchSDKDescription(LEmpty) <> ''), LFolder);
    Check('library path and EXEWATCH_SDK: the library path wins, the project adds nothing',
      (FindExeWatchSDK(LLib, LFolder, LVersion) = eslLibraryPath) and (LFolder = LLib) and
      (ExeWatchSDKProjectSearchPath(LLib) = ''));
    Check('$(EXEWATCH_SDK) in the library path counts as the library path',
      (FindExeWatchSDK('$(EXEWATCH_SDK)', LFolder, LVersion) = eslLibraryPath) and (LFolder = LEnv) and
      (ExeWatchSDKProjectSearchPath('$(EXEWATCH_SDK)') = ''));

    SetEnvironmentVariable(PChar(EXEWATCH_SDK_ENV), PChar(LEmpty));
    Check('EXEWATCH_SDK pointing at a folder without the SDK: not found',
      FindExeWatchSDK(LEmpty, LFolder, LVersion) = eslNotFound);

    // is it the newest one? (the request itself is not tested here: it needs the network)
    Check('versions: older, equal, newer, with a suffix, missing',
      ExeWatchVersionIsOlder('0.24.0', '0.25.0') and ExeWatchVersionIsOlder('0.9.0', '0.25.0') and
      ExeWatchVersionIsOlder('0.25.0', '1.0.0') and ExeWatchVersionIsOlder('0.25', '0.25.1') and
      not ExeWatchVersionIsOlder('0.25.0', '0.25.0') and not ExeWatchVersionIsOlder('0.26.0', '0.25.0') and
      not ExeWatchVersionIsOlder('0.25.0-beta', '0.25.0') and not ExeWatchVersionIsOlder('', '0.25.0') and
      not ExeWatchVersionIsOlder('0.25.0', ''));
    Check('the answer of ExeWatch: the version and the address of the setup',
      ParseExeWatchLatest('{"latest":"0.25.0","download_url":"/ui/sdk/delphi/ExeWatchRADStudioSetup.exe","size":2930387}',
        LVersion, LURL) and (LVersion = '0.25.0') and (LURL = EXEWATCH_SETUP_URL), LVersion + ' ' + LURL);
    Check('the answer with no setup to offer: the version, no address',
      ParseExeWatchLatest('{"latest":"0.25.0","download_url":null}', LVersion, LURL) and (LVersion = '0.25.0') and
      (LURL = ''), LVersion + ' ' + LURL);
    Check('an address of another site is never offered',
      ParseExeWatchLatest('{"latest":"0.25.0","download_url":"https://other.example/x.exe"}', LVersion, LURL) and
      (LURL = ''), LURL);
    Check('what is not that answer: no version, no exception',
      not ParseExeWatchLatest('', LVersion, LURL) and not ParseExeWatchLatest('<html>down</html>', LVersion, LURL) and
      not ParseExeWatchLatest('[1,2]', LVersion, LURL) and not ParseExeWatchLatest('{"latest":""}', LVersion, LURL) and
      (LVersion = '') and (LURL = ''));
  finally
    if LSaved = '' then
      SetEnvironmentVariable(PChar(EXEWATCH_SDK_ENV), nil)
    else
      SetEnvironmentVariable(PChar(EXEWATCH_SDK_ENV), PChar(LSaved));
  end;
  if GExeWatchSDK <> '' then
    Check('the real SDK is found', FindExeWatchSDK(GExeWatchSDK, LFolder, LVersion) = eslLibraryPath, GExeWatchSDK);

  Result := not LFailed;
end;

function RunRcCoverageTest: Boolean;
var
  LRc, LFile, LRel, LId: string;
begin
  Result := True;
  LRc := #10 + TFile.ReadAllText(TPath.Combine(TPath.GetDirectoryName(
    ExcludeTrailingPathDelimiter(TTestTemplateEngine.GetTemplatePath)), 'DMVC.Expert.Templates.rc')).ToLower;
  for LFile in TDirectory.GetFiles(TTestTemplateEngine.GetTemplatePath, '*.tpro', TSearchOption.soAllDirectories) do
  begin
    LRel := LFile.Substring(IncludeTrailingPathDelimiter(TTestTemplateEngine.GetTemplatePath).Length);
    // the id TDMVCProjectGenerator.LoadTemplate derives from the template name
    LId := ChangeFileExt(LRel, '').Replace('.', '_').Replace('\', '_').ToLower;
    if not LRc.Contains(#10 + LId + ' rcdata "templates\\' + LRel.Replace('\', '\\').ToLower + '"') then
    begin
      Log('[FAIL] no line "' + LId.ToUpper + ' RCDATA <path>" in DMVC.Expert.Templates.rc (the IDE would not find it): ' + LRel);
      Result := False;
    end;
  end;
  if Result then
    Log('[PASS] every .tpro template has its line in DMVC.Expert.Templates.rc');
end;

procedure ParseCommandLine;
var
  I: Integer;
  LArg: string;
begin
  GOutputDir := '.\output';
  GVerbose := False;
  GSkipCompile := False;

  for I := 1 to ParamCount do
  begin
    LArg := ParamStr(I);
    if LArg.StartsWith('--output-dir=') then
      GOutputDir := LArg.Substring(13)
    else if LArg = '--verbose' then
      GVerbose := True
    else if LArg = '--skip-compile' then
      GSkipCompile := True
    else if LArg.StartsWith('--case=') then
      GCaseFilter := LArg.Substring(7)
    else if LArg = '--exewatch-sdk-only' then
      GExeWatchSDKOnly := True
    else if LArg.StartsWith('--delphi=') then
      GDelphiPath := LArg.Substring(9);
  end;

  GMCPSources := GetEnvironmentVariable('MCP_SERVER_DELPHI');
  if GMCPSources = '' then
    GMCPSources := 'C:\DEV\mcp-server-delphi';
  GMCPSources := TPath.Combine(GMCPSources, 'sources');
  if not TFile.Exists(TPath.Combine(GMCPSources, 'MVCFramework.MCP.Server.pas')) then
    GMCPSources := '';

  GExeWatchSDK := GetEnvironmentVariable(EXEWATCH_SDK_ENV);
  if not TFile.Exists(TPath.Combine(GExeWatchSDK, 'ExeWatchSDKv1.pas')) then
    GExeWatchSDK := '';

  // Auto-detect Delphi if not specified
  if GDelphiPath.IsEmpty and not GSkipCompile then
    GDelphiPath := FindDelphiPath;
end;

var
  LTestCases: TList<TTestCase>;
  LTestCase: TTestCase;
  LDownloadsBefore: Integer;
  LCaseDirs: TArray<string>;
  I: Integer;
begin
  try
    Log('DMVCFramework Template Generator Test Tool');
    Log('==========================================');
    Log('');

    ParseCommandLine;
    if GExeWatchSDKOnly then
    begin
      if not RunExeWatchTests then
        ExitCode := 1;
      Exit;
    end;

    // Set template path to the ideexpert/templates folder
    TTestTemplateEngine.SetTemplatePath(TPath.Combine(
      TPath.GetDirectoryName(TPath.GetDirectoryName(ParamStr(0))),
      'templates'
    ));

    // Try current directory if not found
    if not TDirectory.Exists(TTestTemplateEngine.GetTemplatePath) then
      TTestTemplateEngine.SetTemplatePath(TPath.Combine(GetCurrentDir, 'templates'));

    // Try relative to exe
    if not TDirectory.Exists(TTestTemplateEngine.GetTemplatePath) then
      TTestTemplateEngine.SetTemplatePath(TPath.Combine(ExtractFilePath(ParamStr(0)), 'templates'));

    Log('Template path: ' + TTestTemplateEngine.GetTemplatePath);
    Log('Output path: ' + TPath.GetFullPath(GOutputDir));
    if GSkipCompile then
      Log('Compilation: SKIPPED (--skip-compile)')
    else if GDelphiPath.IsEmpty then
    begin
      Log('Delphi path: NOT FOUND (compilation will be skipped)');
      GSkipCompile := True;
    end
    else
      Log('Delphi path: ' + GDelphiPath);
    Log('');

    if not TDirectory.Exists(TTestTemplateEngine.GetTemplatePath) then
    begin
      Log('ERROR: Template directory not found!');
      Log('Expected: ' + TTestTemplateEngine.GetTemplatePath);
      ExitCode := 1;
      Exit;
    end;

    GTestResults := TList<TTestResult>.Create;
    LTestCases := TList<TTestCase>.Create;
    try
      if not RunAllDProjAppTypeTests then
      begin
        Log('');
        Log('FAIL: project.dproj.tpro AppType tests did not pass.');
        ExitCode := 1;
        Exit;
      end;

      if not RunRcCoverageTest then
      begin
        Log('');
        Log('FAIL: a template is missing from DMVC.Expert.Templates.rc.');
        ExitCode := 1;
        Exit;
      end;

      if not RunSwaggerUITests then
      begin
        Log('');
        Log('FAIL: DMVC.Expert.SwaggerUI tests did not pass.');
        ExitCode := 1;
        Exit;
      end;

      // One real download of the release for the whole run: every case with the
      // option on extracts it through the same InstallSwaggerUIFromZip the
      // wizard uses after its own download.
      LDownloadsBefore := SwaggerUIDownloadCount;
      try
        GSwaggerUIZip := DownloadSwaggerUIZip(SwaggerUIDownloadURL(SWAGGER_UI_RELEASE.Version),
          SWAGGER_UI_DEADLINE_MS, nil);
      except
        on E: Exception do
          Log('Swagger UI download failed: ' + E.Message); // the *_openapi cases then fail
      end;
      TDMVCProjectGenerator.SwaggerUIInstaller :=
        function(ATargetFolder, ADocumentURL: string): string
        begin
          Result := InstallSwaggerUIFromZip(GSwaggerUIZip, SWAGGER_UI_RELEASE,
            ATargetFolder, ADocumentURL);
        end;

      if not RunAISkillsTests then
      begin
        Log('');
        Log('FAIL: DMVC.Expert.AISkills tests did not pass.');
        ExitCode := 1;
        Exit;
      end;
      // One real download of the skills branch for the whole run, as for Swagger UI
      try
        GAISkillsZip := DownloadSwaggerUIZip(AISkillsZipURL, AI_SKILLS_DEADLINE_MS, nil);
      except
        on E: Exception do
          Log('AI skills download failed: ' + E.Message); // the *_ai_skills cases then fail
      end;
      // what the IDE process has: $(DMVC) (the generated projects use it) and $(BDS)
      SetEnvironmentVariable('DMVC', PChar(TPath.GetFullPath(TPath.Combine(ExtractFilePath(ParamStr(0)), '..\..'))));
      if GDelphiPath <> '' then
        SetEnvironmentVariable('BDS', PChar(ExcludeTrailingPathDelimiter(TPath.GetDirectoryName(
          ExcludeTrailingPathDelimiter(GDelphiPath)))));
      TDMVCProjectGenerator.AISkillsInstaller :=
        function(AProjectFolder: string; ASkills: TArray<string>): string
        begin
          Result := InstallAISkillsFromZip(GAISkillsZip, AProjectFolder, ASkills);
        end;

      CreateTestCases(LTestCases);

      for I := LTestCases.Count - 1 downto 0 do
        if (GCaseFilter <> '') and not LTestCases[I].Name.Contains(GCaseFilter) then
        begin
          LTestCases[I].Config.Free;
          LTestCases.Delete(I);
        end;

      for LTestCase in LTestCases do
      begin
        if not CheckAcceptedByTheForm(LTestCase.Config) then
        begin
          Log('FAIL: ' + LTestCase.Name + ': logging without an appender, which the wizard form refuses');
          ExitCode := 1;
        end;
        RunTest(LTestCase);
        LTestCase.Config.Free;
      end;

      Log(Format('Swagger UI release downloads during the generation cases: %d',
        [SwaggerUIDownloadCount - LDownloadsBefore]));
      PrintSummary;
      LCaseDirs := [];
      for LTestCase in LTestCases do
        LCaseDirs := LCaseDirs + [TPath.GetFullPath(TPath.Combine(GOutputDir, LTestCase.Name))];
      if not RunNoPeopleExampleTest(LCaseDirs) then
      begin
        Log('');
        Log('FAIL: a generated project still refers to the People example.');
        ExitCode := 1;
      end;
      if not RunCodeStyleTest(LCaseDirs) then
      begin
        Log('');
        Log('FAIL: a generated source breaks the code style.');
        ExitCode := 1;
      end;
      if GCaseFilter <> '' then
      begin
        Log('--case given: the Project Manager, msbuild, MCP and ExeWatch checks are skipped');
        Exit;
      end;
      if not RunProjectItemsTests(LCaseDirs) then
      begin
        Log('');
        Log('FAIL: Project Manager menu tests did not pass.');
        ExitCode := 1;
      end;
      // the units the menu adds follow the same style
      if not RunCodeStyleTest(TDirectory.GetDirectories(TPath.GetFullPath(GOutputDir), '_items_*')) then
      begin
        Log('');
        Log('FAIL: a unit added by the Project Manager menu breaks the code style.');
        ExitCode := 1;
      end;
      if not RunDProjTest(LCaseDirs) then
      begin
        Log('');
        Log('FAIL: a generated .dproj does not match its program.');
        ExitCode := 1;
      end;
      if not RunMSBuildTest then
      begin
        Log('');
        Log('FAIL: a generated project does not build with msbuild.');
        ExitCode := 1;
      end;
      if not RunMCPTests(LCaseDirs) then
      begin
        Log('');
        Log('FAIL: MCP tests did not pass.');
        ExitCode := 1;
      end;
      if not RunExeWatchTests then
      begin
        Log('');
        Log('FAIL: ExeWatch tests did not pass.');
        ExitCode := 1;
      end;
      if not RunAISkillsBatTest(TPath.GetFullPath(TPath.Combine(GOutputDir, 'indydirect_ai_skills_rest'))) then
      begin
        Log('');
        Log('FAIL: update_ai_skills.bat test did not pass.');
        ExitCode := 1;
      end;
    finally
      LTestCases.Free;
      GTestResults.Free;
    end;

  except
    on E: Exception do
    begin
      Writeln('FATAL ERROR: ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
