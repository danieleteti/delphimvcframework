program DMVCFrameworkTests;

{$IFDEF CONSOLE_TESTRUNNER}
{$APPTYPE CONSOLE}
{$ENDIF}
{$STRONGLINKTYPES ON}


uses
  System.SysUtils,
  System.IOUtils,
  MVCFramework.Logger,
  DUnitX.TestFramework,
  DUnitX.Loggers.XML.NUnit,
  {$IFDEF CONSOLE_TESTRUNNER}
  DUnitX.Loggers.Console,
  {$ENDIF }
  {$IFDEF TESTINSIGHT}
  TestInsight.DUnitX,
  {$ENDIF }
  FrameworkTestsU in 'FrameworkTestsU.pas',
  LiveServerTestU in 'LiveServerTestU.pas',
  BOs in 'BOs.pas',
  TestServerControllerU in '..\TestServer\TestServerControllerU.pas',
  RESTAdapterTestsU in 'RESTAdapterTestsU.pas',
  MVCFramework.Tests.RESTClient in '..\RESTClient\MVCFramework.Tests.RESTClient.pas',
  MVCFramework.Tests.AppController in '..\RESTClient\MVCFramework.Tests.AppController.pas',
  BusinessObjectsU in '..\..\..\samples\commons\BusinessObjectsU.pas',
  MVCFramework.SystemJSONUtils in '..\..\..\sources\MVCFramework.SystemJSONUtils.pas',
  MVCFramework.Serializer.Commons in '..\..\..\sources\MVCFramework.Serializer.Commons.pas',
  MVCFramework.Patches in '..\..\..\sources\MVCFramework.Patches.pas',
  JSONRPCTestsU in 'JSONRPCTestsU.pas',
  MVCFramework.JSONRPC in '..\..\..\sources\MVCFramework.JSONRPC.pas',
  RandomUtilsU in '..\..\..\samples\commons\RandomUtilsU.pas',
  MVCFramework.Serializer.JsonDataObjects in '..\..\..\sources\MVCFramework.Serializer.JsonDataObjects.pas',
  JsonDataObjects in '..\..\..\sources\JsonDataObjects.pas',
  Serializers.JsonDataObjectsTestU in 'Serializers.JsonDataObjectsTestU.pas',
  MVCFramework.Tests.Serializer.Entities in '..\..\common\MVCFramework.Tests.Serializer.Entities.pas',
  MVCFramework.Tests.Serializer.EntitiesModule in '..\..\common\MVCFramework.Tests.Serializer.EntitiesModule.pas' {EntitiesModule: TDataModule},
  MVCFramework.Tests.Serializer.Intf in '..\..\common\MVCFramework.Tests.Serializer.Intf.pas',
  MVCFramework.Serializer.JsonDataObjects.OptionalCustomTypes in '..\..\..\sources\MVCFramework.Serializer.JsonDataObjects.OptionalCustomTypes.pas',
  ActiveRecordTestsU in 'ActiveRecordTestsU.pas',
  ActiveRecordConnectionAdapterTestsU in 'ActiveRecordConnectionAdapterTestsU.pas',
{$IF Defined(TEST_UNIDAC)}
  ActiveRecordUniDACTestsU in 'ActiveRecordUniDACTestsU.pas',
{$ENDIF}
  TestConstsU in 'TestConstsU.pas',
  MVCFramework.RESTClient.Indy in '..\..\..\sources\MVCFramework.RESTClient.Indy.pas',
  MVCFramework.RESTClient.Intf in '..\..\..\sources\MVCFramework.RESTClient.Intf.pas',
  MVCFramework.RESTClient.Commons in '..\..\..\sources\MVCFramework.RESTClient.Commons.pas',
  MVCFramework.RESTClient in '..\..\..\sources\MVCFramework.RESTClient.pas',
  PGUtilsU in 'PGUtilsU.pas',
  MariaDBUtilsU in 'MariaDBUtilsU.pas',
  MVCFramework.ActiveRecord in '..\..\..\sources\MVCFramework.ActiveRecord.pas',
  MVCFramework.ActiveRecordController in '..\..\..\sources\MVCFramework.ActiveRecordController.pas',
  ActiveRecordControllerTestU in 'ActiveRecordControllerTestU.pas',
  ActiveRecordQuickWinsTestsU in 'ActiveRecordQuickWinsTestsU.pas',
  ActiveRecordAssignTestsU in 'ActiveRecordAssignTestsU.pas',
  SQLGeneratorRegistryTestsU in 'SQLGeneratorRegistryTestsU.pas',
  FDConnectionConfigU in '..\..\common\FDConnectionConfigU.pas',
  StandaloneServerTestU in 'StandaloneServerTestU.pas',
  StandAloneServerWebModuleTest in 'webmodules\StandAloneServerWebModuleTest.pas' {TestWebModule2: TWebModule},
  MVCFramework.Commons in '..\..\..\sources\MVCFramework.Commons.pas',
  MVCFramework.Serializer.JsonDataObjects.CustomTypes in '..\..\..\sources\MVCFramework.Serializer.JsonDataObjects.CustomTypes.pas',
  MVCFramework.SQLGenerators.Firebird in '..\..\..\sources\MVCFramework.SQLGenerators.Firebird.pas',
  MVCFramework.Utils in '..\..\..\sources\MVCFramework.Utils.pas',
  MVCFramework.SQLGenerators.Interbase in '..\..\..\sources\MVCFramework.SQLGenerators.Interbase.pas',
  MVCFramework.SQLGenerators.MSSQL in '..\..\..\sources\MVCFramework.SQLGenerators.MSSQL.pas',
  MVCFramework.SQLGenerators.MySQL in '..\..\..\sources\MVCFramework.SQLGenerators.MySQL.pas',
  MVCFramework.SQLGenerators.MariaDB in '..\..\..\sources\MVCFramework.SQLGenerators.MariaDB.pas',
  MVCFramework.SQLGenerators.PostgreSQL in '..\..\..\sources\MVCFramework.SQLGenerators.PostgreSQL.pas',
  MVCFramework.SQLGenerators.Sqlite in '..\..\..\sources\MVCFramework.SQLGenerators.Sqlite.pas',
  MVCFramework.RQL.AST2FirebirdSQL in '..\..\..\sources\MVCFramework.RQL.AST2FirebirdSQL.pas',
  MVCFramework.RQL.AST2InterbaseSQL in '..\..\..\sources\MVCFramework.RQL.AST2InterbaseSQL.pas',
  MVCFramework.RQL.AST2MSSQL in '..\..\..\sources\MVCFramework.RQL.AST2MSSQL.pas',
  MVCFramework.RQL.AST2MySQL in '..\..\..\sources\MVCFramework.RQL.AST2MySQL.pas',
  MVCFramework.RQL.AST2PostgreSQL in '..\..\..\sources\MVCFramework.RQL.AST2PostgreSQL.pas',
  MVCFramework.RQL.AST2SQLite in '..\..\..\sources\MVCFramework.RQL.AST2SQLite.pas',
  MVCFramework.RQL.Parser in '..\..\..\sources\MVCFramework.RQL.Parser.pas',
  Entities in 'Entities.pas',
  EntitiesProcessors in 'EntitiesProcessors.pas',
  MVCFramework.Nullables in '..\..\..\sources\MVCFramework.Nullables.pas',
  IntfObjectPoolTestU in 'IntfObjectPoolTestU.pas',
  ObjectPoolTestU in 'ObjectPoolTestU.pas',
  MVCFramework.DotEnv.Parser in '..\..\..\sources\MVCFramework.DotEnv.Parser.pas',
  MVCFramework.DotEnv in '..\..\..\sources\MVCFramework.DotEnv.pas',
  InjectorTestU in 'InjectorTestU.pas',
  MVCFramework.Container in '..\..\..\sources\MVCFramework.Container.pas',
  TestDataSetCSVSerializer in 'TestDataSetCSVSerializer.pas',
  MVCFramework.Serializer.CSV in '..\..\..\sources\MVCFramework.Serializer.CSV.pas',
  TestObjectCSVSerializer in 'TestObjectCSVSerializer.pas',
  MVCFramework.BloomFilter in '..\..\..\sources\MVCFramework.BloomFilter.pas',
  TestsBloomFilterU in 'TestsBloomFilterU.pas',
  DotEnvTestU in 'DotEnvTestU.pas',
  WebSocketTestsU in 'WebSocketTestsU.pas',
  MVCFramework.WebSocket in '..\..\..\sources\MVCFramework.WebSocket.pas',
  MVCFramework.WebSocket.Client in '..\..\..\sources\MVCFramework.WebSocket.Client.pas',
  MVCFramework.WebSocket.ConnectionManager in '..\..\..\sources\MVCFramework.WebSocket.ConnectionManager.pas',
  MVCFramework.WebSocket.RateLimiter in '..\..\..\sources\MVCFramework.WebSocket.RateLimiter.pas',
  ValidationTestsU in 'ValidationTestsU.pas',
  OpenAPI3FormBodyTestsU in 'OpenAPI3FormBodyTestsU.pas',
  MVCFramework.Validation in '..\..\..\sources\MVCFramework.Validation.pas',
  MVCFramework.ValidationEngine in '..\..\..\sources\MVCFramework.ValidationEngine.pas',
  MVCFramework.Validators in '..\..\..\sources\MVCFramework.Validators.pas',
  LoggerTestsU in 'LoggerTestsU.pas',
  JWTCookieMiddlewareTestsU in 'JWTCookieMiddlewareTestsU.pas',
  JWTSignersTestU in 'JWTSignersTestU.pas',
  SSETestsU in 'SSETestsU.pas',
  MVCFramework.SSE in '..\..\..\sources\MVCFramework.SSE.pas',
  MVCFramework.SSEClient in '..\..\..\sources\MVCFramework.SSEClient.pas',
  RangeMediaMiddlewareTestsU in 'RangeMediaMiddlewareTestsU.pas',
  SecuritySwitchesTestsU in 'SecuritySwitchesTestsU.pas',
  RequestGuardFiltersTestsU in 'RequestGuardFiltersTestsU.pas',
  EndpointFilterSupportU in '..\TestServer\EndpointFilterSupportU.pas',
  EndpointFilterTestsU in 'EndpointFilterTestsU.pas',
  HTTPFilterSupportU in '..\TestServer\HTTPFilterSupportU.pas',
  HTTPFilterTestsU in 'HTTPFilterTestsU.pas',
  RuntimeFixesTestsU in 'RuntimeFixesTestsU.pas',
  SwaggerFixesTestsU in 'SwaggerFixesTestsU.pas',
  CSRFMiddlewareTestsU in 'CSRFMiddlewareTestsU.pas',
  MVCFramework.Middleware.CSRF in '..\..\..\sources\MVCFramework.Middleware.CSRF.pas',
  APIGuardFilterTestsU in 'APIGuardFilterTestsU.pas',
  MVCFramework.Filters.APIGuard in '..\..\..\sources\MVCFramework.Filters.APIGuard.pas',
  SwaggerMiddlewareTestsU in 'SwaggerMiddlewareTestsU.pas',
  MultiAuthTestsU in 'MultiAuthTestsU.pas',
  AuthFilterSupportU in '..\TestServer\AuthFilterSupportU.pas',
  AuthFiltersTestsU in 'AuthFiltersTestsU.pas',
  MVCFramework.Middleware.RangeMedia in '..\..\..\sources\MVCFramework.Middleware.RangeMedia.pas',
  MVCFramework.Server.Intf in '..\..\..\sources\MVCFramework.Server.Intf.pas',
  MVCFramework.Server.Indy in '..\..\..\sources\MVCFramework.Server.Indy.pas',
  MVCFramework.Indy.Request in '..\..\..\sources\MVCFramework.Indy.Request.pas',
  MVCFramework.Indy.Response in '..\..\..\sources\MVCFramework.Indy.Response.pas',
  MVCFramework.WebBroker.Request in '..\..\..\sources\MVCFramework.WebBroker.Request.pas',
  MVCFramework.WebBroker.Response in '..\..\..\sources\MVCFramework.WebBroker.Response.pas',
  ServerAbstractionTestU in 'ServerAbstractionTestU.pas',
  SerializerPrecedenceSupportU in '..\TestServer\SerializerPrecedenceSupportU.pas',
  SerializerPrecedenceTestsU in 'SerializerPrecedenceTestsU.pas',
  IndyDirectSingleFlushTestU in 'IndyDirectSingleFlushTestU.pas',
  TestMinimalWebApiU in 'TestMinimalWebApiU.pas',
  MVCFramework.JWT.RefreshToken in '..\..\..\sources\MVCFramework.JWT.RefreshToken.pas',
  MVCFramework.JWT.RefreshToken.Filters in '..\..\..\sources\MVCFramework.JWT.RefreshToken.Filters.pas',
  MVCFramework.JWT.RefreshToken.ActiveRecord in '..\..\..\sources\MVCFramework.JWT.RefreshToken.ActiveRecord.pas',
  MVCFramework.Tests.RefreshTokenStore in 'MVCFramework.Tests.RefreshTokenStore.pas';

{$R *.RES}

{$IFDEF CONSOLE_TESTRUNNER}


procedure MainConsole();
var
  runner: ITestRunner;
  results: IRunResults;
  logger: ITestLogger;
  OutputNUnitFolder: String;
begin
  try
    // Check command line options, will exit if invalid
    TDUnitX.CheckCommandLine;
    // Create the test runner
    runner := TDUnitX.CreateRunner;
    // Tell the runner to use RTTI to find Fixtures
    runner.UseRTTI := True;
    // tell the runner how we will log things
    // Log to the console window
    logger := TDUnitXConsoleLogger.Create(True);
    runner.AddLogger(logger);

    // Generate an NUnit compatible XML File
    if TDUnitX.Options.XMLOutputFile.IsEmpty then
    begin
      OutputNUnitFolder := TPath.Combine(
        TDirectory.GetParent(TDirectory.GetParent(TDirectory.GetParent(AppPath))), 'UnitTestReports');
      TDirectory.CreateDirectory(OutputNUnitFolder);
      {$if defined(win32)}
      TDUnitX.Options.XMLOutputFile := TPath.Combine(OutputNUnitFolder,'dmvcframework_nunit_win32.xml');
      {$endif}
      {$if defined(win64)}
      TDUnitX.Options.XMLOutputFile := TPath.Combine(OutputNUnitFolder, 'dmvcframework_nunit_win64.xml');
      {$endif}
      {$if defined(linux64)}
      TDUnitX.Options.XMLOutputFile := TPath.Combine(OutputNUnitFolder, 'dmvcframework_nunit_linux64.xml');
      {$endif}
    end;

    runner.AddLogger(TDUnitXXMLNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile));
    runner.FailsOnNoAsserts := False; // When true, Assertions must be made during tests;

    // Run tests
    results := runner.Execute;
    if not results.AllPassed then
      System.ExitCode := EXIT_ERRORS;

{$IFNDEF CI}
    // We don't want this happening when running under CI.
    if TDUnitX.Options.ExitBehavior = TDUnitXExitBehavior.Pause then
    begin
      System.Write('Done.. press <Enter> key to quit.');
      System.Readln;
    end;
{$ENDIF}
  except
    on E: Exception do
      System.Writeln(E.ClassName, ': ', E.Message);
  end;
end;
{$ENDIF}


begin
  ReportMemoryLeaksOnShutdown := True;
  UseConsoleLogger := False;
  TMVCSqids.SQIDS_ALPHABET := 'axDlw8dRnsPCrbZIAEMFG4TQ6gc3iWtOy9v5NBz0LfSmuKV71JHkUhYpej2Xqo';
  TMVCSqids.SQIDS_MIN_LENGTH := 6;

{$IF Defined(CONSOLE_TESTRUNNER)}
  MainConsole();
{$ELSE}
{$IF Defined(TESTINSIGHT)}
  TestInsight.DUnitX.RunRegisteredTests();
{$ELSE}
  raise Exception.Create('No Runner defined');
{$ENDIF}
{$ENDIF}

end.
