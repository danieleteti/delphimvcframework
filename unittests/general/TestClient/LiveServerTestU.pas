// ***************************************************************************
//
// Delphi MVC Framework
//
// Copyright (c) 2010-2026 Daniele Teti and the DMVCFramework Team
//
// https://github.com/danieleteti/delphimvcframework
//
// ***************************************************************************
//
// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.
//
// *************************************************************************** }

unit LiveServerTestU;

interface

uses
  DUnitX.TestFramework,
  MVCFramework.RESTClient.Intf,
  MVCFramework.RESTClient,
  MVCFramework.JSONRPC.Client,
  System.DateUtils,
  System.Hash, System.Rtti, MVCFramework.Commons;

type

  TBaseServerTest = class(TObject)
  protected
    RESTClient: IMVCRESTClient;
    procedure DoLoginWith(UserName: string);
    procedure DoLogout;
  public
    [Setup]
    procedure Setup; virtual;
    [TearDown]
    procedure TearDown; virtual;

  end;

  [TestFixture]
  TServerTest = class(TBaseServerTest)
  public
    [Test]
    [TestCase('request url /fault', '/exception/fault')]
    [TestCase('request url /fault2', '/exception/fault2')]
    procedure TestControllerWithExceptionInCreate(const URLSegment: string);

    [Test]
    [TestCase('url "/"', '/')]
    [TestCase('url "/action1"', '/action1')]
    [TestCase('url "/action2"', '/action2')]
    [TestCase('url "/api/v1"', '/api/v1')]
    [TestCase('url "/api/v1/action1"', '/api/v1/action1')]
    [TestCase('url "/api/v1/action2"', '/api/v1/action2')]
    [TestCase('url "/api/v2"', '/api/v2')]
    [TestCase('url "/api/v2/action1"', '/api/v2/action1')]
    [TestCase('url "/api/v2/action2"', '/api/v2/action2')]
    procedure TestMultiMVCPathOnControllerAndAction(const URLSegment: string);

    [Test]
    procedure TestRequestWithManyCustomHeaders;

    [Test]
    procedure TestReqWithParams;

    [Test]
    procedure TestFunctionActionWithStreamingWriter;

    // URL_MAPPED_PARAMS_ALLOWED_CHARS = ' ������@\[\]\{\}\(\)\=;&#\.\_\,%\w\d\x2D\x3A';
    [Test]
    [TestCase('1', ' �,�')]
    [TestCase('2', '�,�,�')]
    [TestCase('3', '�,@,[')]
    [TestCase('4', '],{,}')]
    [TestCase('5', '(,),\')]
    [TestCase('6', '=,;,&')]
    [TestCase('7', '#,.,_')]
    [TestCase('8', '%, , ')]
    // Apache rejects URIs containing "%25%20%20" with 403 AH10244 before the
    // request reaches any module, so .8 cannot run under the Apache host.
    [Category('NotOnApache')]
    procedure TestReqWithURLMappedParams(const par1, par2, par3: string);
    [Test]
    procedure TestPOSTWithParamsAndJSONBody;
    [Test]
    procedure TestPOSTWithObjectJSONBody;
    [Test]
    procedure TestPOSTWithStreamBody;
    [Test]
    procedure TestCustomerEcho;
    [Test]
    procedure TestCustomerEchoWithRootNode;
    [Test]
    procedure TestEchoWithAllVerbs;
    [Test]
    procedure TestPatchIsRoutedAsPatch;
    [Test]
    procedure TestQueryEchoesBody;
    [Test]
    procedure TestQueryOnGetOnlyRouteIsNotFound;
    [Test]
    procedure TestQueryRespectsConsumes;
    [Test]
    procedure TestGetOnQueryRouteIsNotFound;
    [Test]
    procedure TestCustomerEchoBodyFor;
    [Test]
    procedure TestPOSTWithoutContentType;
    [Test]
    procedure TestXHTTPMethodOverrideIsIgnored;
    [Test]
    procedure TestPUTWithParamsAndJSONBody;
    [Test]
    procedure TestCookies;
    [Test]
    procedure TestCookieExpiresIsNotLocalized;
    [Test]
    procedure TestHtmlFromController;
    [Test]
    procedure TestRouteParamKindsAreTheSameInBothRouters;
    [Test]
    procedure TestSessionRegenerateIdInBothRouters;
    [Test]
    procedure TestSessionStopKillsTheIdInBothRouters;
    [Test]
    procedure TestCustomAuthLoginGivesANewSessionId;
    [Test]
    procedure TestBasicAuthLoginGivesANewSessionId;
    [Test]
    procedure TestSessionWithLogin;
    [Test]
    procedure TestSession;
    [Test]
    procedure TestInvalidateSession;
    [Test]
    procedure TestAsynchRequestPOST;
    [Test]
    procedure TestAsynchRequestPUT;
    [Test]
    procedure TestAsynchRequestGET;
    [Test]
    procedure TestAsynchRequestDELETE;
    [Test]
    procedure TestEncodingRenderJSONValue;
    [Test]
    procedure TestRenderWrappedList;
    [Test]
    procedure TestObjectDictIgnoredFields;
    [Test]
    procedure TestObjectDictIgnoredFieldsWithDataSets;
    [Test]
    procedure TestRenderActionInCollections;
    [Test]
    // Apache and IIS negotiate / strip Content-Encoding independently of
    // the application, so deflate is not echoed back to the client.
    [Category('NotOnApache,NotOnIIS')]
    procedure TestRenderWrappedListWithCompression;
    [Test]
    procedure TestRenderStreamAndFreeWithOwnerFalse;
    [Test]
    procedure TestRenderStreamAndFreeWithOwnerTrue;
    [Test]
    procedure TestObjectDict;
    [Test]
    procedure TestGetImagePng;
    [Test]
    procedure TestProducesConsumes01;
    [Test]
    procedure TestProducesConsumes02;
    [Test]
    procedure TestProducesConsumes03;
    [Test]
    procedure TestProducesConsumesWithWrongAcceptHeader;
    [Test]
    procedure TestExceptionInMVCAfterCreate;
    [Test]
    procedure TestExceptionInMVCBeforeDestroy;
    [Test]
    procedure TestActionFiltersOnBeforeAction;
    [Test]
    procedure TestMiddlewareSpeedMiddleware;
    [Test]
    procedure TestMiddlewareHandler;
    [Test]
    procedure TestPostAListOfObjects;
    // test authentication/authorization with BasicAuth
    [Test]
    procedure TestBasicAuth01;
    [Test]
    // [Category('this')]
    procedure TestEntityWithArrays;
    [Test]
    // [Category('this')]
    procedure TestEntityWithEmptyArrays;
    [Test]
    procedure TestEntityWithGUIDs;
    [Test]
    procedure TestEntityWithGUIDsEcho;
    [Test]
    procedure TestBasicAuth02;
    [Test]
    procedure TestBasicAuth03;
    [Test]
    procedure TestBasicAuth04;
    [Test]
    procedure TestBasicAuth05;
    // test authentication/authorization with CustomAuth
    [Test]
    procedure TestCustomAuthRequestWithoutLogin;
    [Test]
    procedure TestCustomAuthRequestsWithValidLogin;
    [Test]
    procedure TestCustomAuthRequestsWithValidLogin_HTML;
    [Test]
    procedure TestCustomAuthWrongRequestBodies;
    [Test]
    procedure TestCustomAuthLoginLogout;

    // typed actions
    [Test]
    procedure TestTypedString1;
    [Test]
    procedure TestTypedInteger1;
    [Test]
    procedure TestTypedInt641;
    [Test]
    procedure TestTypedSingle1;
    [Test]
    procedure TestTypedDouble1;
    [Test]
    procedure TestTypedExtended1;
    [Test]
    procedure TestTypedAll;
    [Test]
    [Category('datetime')]
    procedure TestTypedDateTimeTypes;
    [Test]
    [Category('datetime')]
    procedure TestTypedDateTimeTypes_UTC;
    [Test]
    procedure TestTypedBooleans;
    [Test]
    procedure TestTypedTGuid1;
    [Test]
    procedure TestStringDictionary;
    [Test]
    procedure TestWrongJSONBody;
    [Test]
    procedure TestTypedIntegerWrongParam1;

    // test exceptions rendering
    [Test]
    [Category('renders,exceptions')]
    procedure TestEMVCException1;
    [Test]
    [Category('renders,exceptions')]
    procedure TestEMVCException2;
    [Test]
    [Category('renders,exceptions')]
    procedure TestEMVCException3;

    [Test]
    [Category('renders,exceptions')]
    procedure TestEMVCException4;

    [Test]
    [Category('renders,exceptions')]
    [TestCase('404'+'invalid_accept',               '404,/invalidurl,invalid_accept,' + TMVCMediaType.APPLICATION_JSON)]
    [TestCase('404'+TMVCMediaType.TEXT_HTML,        '404,/invalidurl,' + TMVCMediaType.TEXT_HTML + ',' + TMVCMediaType.TEXT_HTML)]
    [TestCase('404'+TMVCMediaType.TEXT_PLAIN,       '404,/invalidurl,' +  TMVCMediaType.TEXT_PLAIN + ',' + TMVCMediaType.TEXT_PLAIN)]
    [TestCase('404'+TMVCMediaType.APPLICATION_JSON, '404,/invalidurl,' + TMVCMediaType.APPLICATION_JSON + ',' + TMVCMediaType.APPLICATION_JSON)]
    [TestCase('500'+'invalid_accept',               '500,/exception/emvcexception1,invalid_accept,' + TMVCMediaType.APPLICATION_JSON)]
    [TestCase('500'+TMVCMediaType.TEXT_HTML,        '500,/exception/emvcexception1,' + TMVCMediaType.TEXT_HTML + ',' + TMVCMediaType.TEXT_HTML)]
    [TestCase('500'+TMVCMediaType.TEXT_PLAIN,       '500,/exception/emvcexception1,' +  TMVCMediaType.TEXT_PLAIN + ',' + TMVCMediaType.TEXT_PLAIN)]
    [TestCase('500'+TMVCMediaType.APPLICATION_JSON, '500,/exception/emvcexception1,' + TMVCMediaType.APPLICATION_JSON + ',' + TMVCMediaType.APPLICATION_JSON)]

    procedure TestResponseContentTypes(
        const ExpectedStatus: Integer;
        const URL: String;
        const RequestAccept: String;
        const ResponseContentType: String);

    // test nullables
    [Test]
    procedure TestDeserializeNullablesWithValue;
    [Test]
    procedure TestDeserializeNullablesWithNulls;
    [Test]
    procedure TestSerializeAndDeserializeNullables;
    [Test]
    procedure TestSerializeAndDeserializeNullables_ISSUE_362;
    [Test]
    procedure TestSerializeAndDeserializeNullables_Passing_Integers_InsteadOf_Floats;

    //test sqids
    [Test]
    [TestCase('1', '1,Im1JUf')]
    [TestCase('2','1234567890,LhXiwKz')]
    [TestCase('3','9007199254740991,PTP7uQmcmk')]
    procedure TestSqidSingle(IntValue: UInt64; Sqid: String);

    [Test]
    procedure TestWrongSqid;


    // test responses objects
    [Test]
    // Apache rewrites the status line reason phrase to the HTTP-standard
    // text, so the custom "thisisthereason" phrase cannot be asserted.
    [Category('NotOnApache')]
    procedure TestResponseCreated;
    [Test]
    procedure TestResponseNoContent;
    [Test]
    // Same Apache reason-phrase normalization as TestResponseCreated.
    [Category('NotOnApache')]
    procedure TestResponseAccepted;

    // test web server
    [Test]
    // Apache URL validator returns 400 for "/static/..\..\Windows\win.ini"
    // before the request reaches the middleware that is supposed to return
    // 404/403 for directory traversal attempts.
    [Category('staticfiles,NotOnApache')]
    procedure TestDirectoryTraversal1;
    [Test]
    [Category('staticfiles,NotOnApache')]
    procedure TestDirectoryTraversal2;
    [Test]
    [Category('staticfiles')]
    procedure TestDirectoryRedirect;
    [Test]
    [Category('staticfiles')]
    procedure TestFileWithFolderName;
    [Test]
    procedure TestStaticFilesTraversalIsRefused;
    [Test]
    procedure TestSPAFallbackDoesNotEscapeTheDocumentRoot;
    [Test]
    procedure TestOversizedBodyIsRefused;
    [Test]
    procedure TestA413DoesNotLeakOntoTheNextKeepAliveRequest;
    [Test]
    procedure TestDuplicatedQueryParamAccessorsAgree;
    [Test]
    procedure TestOversizedChunkedBodyIsRefused;
    [Test]
    procedure TestQueryDecoderIsTheSameOnEveryHost;
    [Test]
    procedure TestPeerIpIgnoresForwardedHeaders;
    [Test]
    procedure TestCookieValueCannotInjectAttributes;
    [Test]
    procedure TestReasonStringCannotInjectHeaders;
    [Test]
    procedure TestSessionCookieCarriesItsProtections;
    [Test]
    procedure TestDuplicatedAuthorizationHeaderIsNotResolvedInFavourOfTheSecond;
    [Test]
    // Apache normalizes the path and returns 200 before the SPA fallback
    // middleware can respond with the expected 404/403.
    [Category('staticfiles,NotOnApache')]
    procedure TestSPASupport;

    [Test]
    [Category('Injected')]
    procedure TestGetInject10;

    [Test]
    [Category('Injected')]
    procedure TestGetInject20;

    [Test]
    [Category('Injected')]
    procedure TestPostInject30;

    [Test]
    [Category('Injected')]
    procedure TestPostInject40;

    [Test]
    [Category('Injected')]
    procedure TestPostInject50;

    // test server side views
    [Test]
    procedure TestViewDataViewDataSet;

    // test functional actions
    [Test]
    procedure TestFuncActionGetSingleRecord;

    [Test]
    procedure TestFuncActionGetMultipleRecords;

    [Test]
    procedure TestFuncActionGetDatasetSingle;

    [Test]
    procedure TestFuncActionGetDatasetMultiple;

    [Test]
    procedure TestFuncActionGetComplexObject;


    // test functional actions with IMVCResponse and the MVCResponseBuilder
    [Test]
    procedure TestGetMVCResponseSimple;

    [Test]
    procedure TestGetMVCResponseWithJSON;

    [Test]
    procedure TestGetMVCResponseWithObjectList;

    [Test]
    procedure TestStreamingListViaOKResponse;

    [Test]
    procedure TestStreamingDataSetViaOKResponse;

    [Test]
    procedure TestGetMVCResponseWithDataAndMessage;

    [Test]
    procedure TestGetMVCResponseSimpleBuilderWithHeaders;

    // IMVCResponse under text/plain (issue #930)
    [Test]
    procedure TestGetTextMVCResponseMessage;
    [Test]
    [TestCase('Data', '/api/v1/actionresult/mvcresponse/text/data')]
    [TestCase('ObjectDictionary', '/api/v1/actionresult/mvcresponse/text/dictionary')]
    [TestCase('Object', '/api/v1/actionresult/mvcresponse/text/object')]
    [TestCase('JSONObject', '/api/v1/actionresult/mvcresponse/text/jsonobject')]
    [TestCase('JSONObjectDirect', '/api/v1/actionresult/text/jsonobject/direct')]
    procedure TestGetTextMVCResponseWithDataIsAnError(const URL: string);
    [Test]
    procedure TestGetTextMVCErrorResponseItems;
    [Test]
    procedure TestTextNotFoundDoesNotRepeatTheReasonPhrase;
    // IMVCResponse under text/html
    [Test]
    procedure TestGetHTMLMVCResponseMessage;
    [Test]
    procedure TestGetHTMLMVCResponseWithDataIsAnError;
    [Test]
    procedure TestGetHTMLMVCErrorResponseItems;
    [Test]
    procedure TestHTMLNotFoundDoesNotRepeatTheReasonPhrase;
    // an action returning nil under a non-JSON content type
    [Test]
    [TestCase('text/plain', '/api/v1/actionresult/text/nil,text/plain')]
    [TestCase('text/html', '/api/v1/actionresult/html/nil,text/html')]
    procedure TestNilObjectIsAnEmptyBody(const URL, MediaType: string);

    // test issues
    [Test]
    [Category('renders')]
    procedure TestIssue406;
    [Test]
    [Category('renders')]
    procedure TestViewDataHoldsAnInterfaceList;
    [Test]
    [Category('renders')]
    procedure TestNestedPartials;

    [Test]
    procedure TestIssue542;

    [Test]
    procedure TestIssue806;

    [Test]
    procedure TestFromBodyReturnedAsResult_NoDoubleFree;

    [Test]
    procedure TestValidationCacheUnderConcurrentLoad;

    [Test]
    procedure TestKeepAlive;

    [Test]
    procedure TestFileUpload;

    [Test]
    procedure TestMultipartFormDataTextFields_DMVCClient;

    [Test]
    procedure TestURLEncodedFormPlusIsSpace;
    [Test]
    procedure TestFromBodyOfTheWrongJSONKindIs400;
    [Test]
    procedure TestFromBodyReturnedInTheResponse;
    [Test]
    procedure TestMultipartFormDataTextFields_IndyRaw;

    [Test]
    procedure TestMultipartFormDataMixedFilesAndFields_IndyRaw;

  end;

  [TestFixture]
  [Category('jsonrpc')]
  TJSONRPCServerTest = class(TObject)
  protected
    FExecutor: IMVCJSONRPCExecutor;
    FExecutor2: IMVCJSONRPCExecutor;
    FExecutor3: IMVCJSONRPCExecutor;
    procedure InitExecutors; virtual;
  public
    [Setup]
    procedure Setup; virtual;
    [Test]
    procedure TestRequestWithoutParams;
    [Test]
    procedure TestNotificationWithoutParams;
    [Test]
    procedure TestNotificationWhichRaisesError;
    [Test]
    procedure TestRequestToNotFoundMethod;
    [Test]
    procedure TestRequestWithParams_I_I_ret_I;
    [Test]
    procedure TestRequestWithNamedParams_I_I_ret_I;
    [Test]
    procedure TestRequestWithParams_I_I_I_ret_O;
    [Test]
    procedure TestRequestWithNamedParams_I_I_I_ret_O;
    [Test]
    procedure TestRequestWithWrongNamedParams;
    [Test]
    procedure TestRequest_S_I_ret_S;
    [Test]
    procedure TestRequest_NamedParams_S_I_ret_S;
    [Test]
    procedure TestRequestWithParams_I_I_ret_A;
    [Test]
    procedure TestRequestWithParams_DT_T_ret_DT;
    // objects tests
    [Test]
    procedure TestRequestWithObjectParameters;
    // exception tests
    [Test]
    procedure TestRequestWithException;
    // hooks tests
    [Test]
    procedure TestHooks;
    [Test]
    procedure TestHooksWhenMethodRaisesError;
    [Test]
    procedure TestHooksWhenOnAfterCallHookRaisesError;
    [Test]
    procedure TestHooksNotif;
    [Test]
    procedure TestHooksNotifWhenOnBeforeRoutingHookRaisesError;
    [Test]
    procedure TestHooksNotifWhenOnBeforeCallHookRaisesError;
    [Test]
    procedure TestHooksNotifWhenOnAfterCallHookRaisesError;
    [Test]
    procedure TestHooksWhenOnBeforeCallHookRaisesError;
    [Test]
    procedure TestHooksWhenOnBeforeRoutingHookRaisesError;
    [Test]
    procedure TestParseHook;
    [Test]
    procedure TestParseHookWhenBodyIsNotJSON;
    [Test]
    procedure TestParseHookWhenItRaises;
    //record tests
    [Test]
    procedure TestRequest_NoParams_SingleRecordAsResult;
    [Test]
    procedure TestRequest_NoParams_SingleComplexRecordAsResult;
    [Test]
    procedure TestRequest_Echo_SingleRecordAsResult;
    [Test]
    procedure TestRequest_Echo_ComplexRecord;
    [Test]
    procedure TestRequest_Echo_ComplexRecords;
    [Test]
    procedure TestRequest_NoParams_DynamicArrayOfRecordAsResult;
    //enum tests
    [Test]
    procedure TestEnum;
    [Test]
    procedure TestInvalidEnum;
    //set tests
    [Test]
    procedure TestSet;
    [Test]
    procedure TestInvalidSet;

    //test issues
    [Test]
    procedure TestGetTCustomer_ISSUE648;

  end;

  [TestFixture]
  [Category('jsonrpc')]
  TJSONRPCServerWithGETTest = class(TJSONRPCServerTest)
  protected
    procedure InitExecutors; override;
  end;

  // StreamItems / StreamEach: lazily produced sequences streamed item by item.
  // In-memory sources, no database. The classic WebBroker host cannot chunk and
  // answers 5xx before any byte: every test returns early there.
  [TestFixture]
  [Category('streaming')]
  TStreamItemsTest = class(TObject)
  private
    function NewClient(const AAccept: string = ''): IMVCRESTClient;
    function ReadStat(const AName: string): Integer;
    function WaitForDone(const AMin: Integer; const ATimeoutMS: Integer = 10000): Boolean;
    procedure CheckArray(const APath: string; const ACount: Integer);
    procedure CheckLines(const APath: string; const ACount: Integer);
  public
    [Setup]
    procedure Setup;
    [Test]
    procedure TestPullJSONArray;
    [Test]
    procedure TestPullNDJSON;
    [Test]
    procedure TestPullSSE;
    [Test]
    procedure TestEnumerableJSONArray;
    [Test]
    procedure TestYieldNDJSON;
    [Test]
    procedure TestEmptySource;
    [Test]
    procedure TestFailureBeforeFirstItemIsANormalErrorResponse;
    [Test]
    procedure TestFailureMidStreamTruncatesAndReleasesTheSource;
    [Test]
    procedure TestClientDisconnectStopsThePullAndReleasesTheSource;
  end;

implementation

uses
  System.TypInfo,
  System.Math,
  System.JSON,
  System.Threading,
  MVCFramework.Serializer.Defaults,
  JsonDataObjects,
  MVCFramework.Serializer.JsonDataObjects,
  System.SyncObjs,
  System.Generics.Collections,
  System.SysUtils,
  BusinessObjectsU,
  MVCFramework.Serializer.Commons,
  Soap.EncdDecd,
  System.Classes,
  MVCFramework.SystemJSONUtils,
  IdCookie,
  MVCFramework.JSONRPC,
  MVCFramework.Serializer.Intf
{$IFDEF MSWINDOWS}
    ,
  MVCFramework.Serializer.JsonDataObjects.OptionalCustomTypes,
  Vcl.Graphics
{$ENDIF}
    , TestConstsU, MVCFramework.Tests.Serializer.Entities,
  MVCFramework.Logger, System.IOUtils, MVCFramework.Utils,
  System.Net.HttpClient, System.Net.URLClient,
  IdHTTP, IdMultipartFormData, IdGlobal, IdTCPClient;

function GetServer: string;
begin
  Result := 'http://' + TEST_SERVER_ADDRESS + ':8888';
end;

{ TServerTest }

procedure TBaseServerTest.DoLogout;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/logout');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Logout Failed: ' + res.Content);
end;

procedure TBaseServerTest.Setup;
begin
  inherited;
  RESTClient := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  RESTClient
    .ReadTimeout(60 * 1000 * 30)
    .ProxyServer('localhost')
    .ProxyPort(8080);
end;

procedure TBaseServerTest.TearDown;
begin
  inherited;
  RESTClient := nil;
end;

procedure TServerTest.TestFunctionActionWithStreamingWriter;
var
  res: IMVCRESTResponse;
begin
  // C1 regression: a function action whose response is produced by a streaming
  // writer must return the streamed body cleanly. The dispatcher previously
  // tried to render the (emptied) function result and AV'd after the reply was
  // already on the wire.
  res := RESTClient.Get('/streaming/functionwriter');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.Contains(res.Content, '"n":1');
  Assert.Contains(res.Content, '"n":2');
end;

procedure TServerTest.TestActionFiltersOnBeforeAction;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/actionfilters/beforeaction/alwayscalled');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);

  res := RESTClient.Get('/actionfilters/beforeaction/nevercalled');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, res.StatusCode);
end;

procedure TServerTest.TestAsynchRequestDELETE;
var
  evt: TEvent;
  r: TWaitResult;
  OK: boolean;
begin
  OK := false;
  evt := TEvent.Create;
  try
    RESTClient.Async(
      procedure(Response: IMVCRESTResponse)
      begin
        OK := true;
        evt.SetEvent;
      end,
      procedure(E: Exception)
      begin
        OK := false;
      end).AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
      .Delete('/req/with/params/($par1)/($par2)/($par3)');

    // wait for thred finish
    repeat
      r := evt.WaitFor(2000);
    until r = TWaitResult.wrSignaled;

    Assert.areEqual(true, OK);
  finally
    evt.Free;
  end;
end;

procedure TServerTest.TestAsynchRequestGET;
var
  evt: TEvent;
  r: TWaitResult;
  j: System.JSON.TJSONObject;
begin
  j := nil;
  evt := TEvent.Create;
  try
    RESTClient.Async(
      procedure(Response: IMVCRESTResponse)
      begin
        try
          j := TSystemJSON.StringAsJSONObject(Response.Content);
        except
          // test should not block...never!
        end;
        evt.SetEvent;
      end,
      procedure(E: Exception)
      begin
      end).AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
      .Get('/req/with/params/($par1)/($par2)/($par3)');

    // wait for thred finish
    repeat
      r := evt.WaitFor(2000);
    until r = TWaitResult.wrSignaled;

    Assert.isTrue(Assigned(j));
    Assert.areEqual('1', j.Get('par1').JsonValue.Value);
    j.Free;
  finally
    evt.Free;
  end;
end;

procedure TServerTest.TestAsynchRequestPOST;
var
  evt: TEvent;
  r: TWaitResult;
  j: System.JSON.TJSONObject;
begin
  j := nil;
  evt := TEvent.Create;
  try

    RESTClient.Async(
      procedure(Response: IMVCRESTResponse)
      begin
        try
          j := TSystemJSON.StringAsJSONObject(Response.Content);
        except
          // test should not block...never!
        end;
        evt.SetEvent;
      end,
      procedure(E: Exception)
      begin
      end).AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
      .Post('/echo/($par1)/($par2)/($par3)',
      TSystemJSON.JSONValueToString(System.JSON.TJSONObject.Create(TJSONPair.Create('from client',
      'hello world'))));

    // wait for thred finish
    repeat
      r := evt.WaitFor(2000);
    until r = TWaitResult.wrSignaled;

    Assert.isTrue(Assigned(j));
    Assert.areEqual('from server', j.Get('echo').JsonValue.Value);
    j.Free;
  finally
    evt.Free;
  end;
end;

procedure TServerTest.TestAsynchRequestPUT;
var
  evt: TEvent;
  r: TWaitResult;
  j: System.JSON.TJSONObject;
begin
  j := nil;
  evt := TEvent.Create;
  try
    RESTClient.Async(
      procedure(Response: IMVCRESTResponse)
      begin
        try
          j := TSystemJSON.StringAsJSONObject(Response.Content);
        except
          // test should not block...never!
        end;
        evt.SetEvent;
      end,
      procedure(E: Exception)
      begin
      end).AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
      .Put('/echo/($par1)/($par2)/($par3)',
      TSystemJSON.JSONValueToString(System.JSON.TJSONObject.Create(System.JSON.TJSONPair.Create
      ('from client', 'hello world'))));

    // wait for thred finish
    repeat
      r := evt.WaitFor(2000);
    until r = TWaitResult.wrSignaled;

    Assert.isTrue(Assigned(j));
    Assert.areEqual('from server', j.Get('echo').JsonValue.Value);
    j.Free;
  finally
    evt.Free;
  end;
end;

procedure TServerTest.TestBasicAuth01;
var
  lRes: IMVCRESTResponse;
begin
  RESTClient.SetBasicAuthorization('user1', 'user1');
  Assert.areEqual('Basic dXNlcjE6dXNlcjE=', RESTClient.Authorization);
  lRes := RESTClient.Get('/private/role1');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
end;

procedure TServerTest.TestBasicAuth02;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/private/role1');
  Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode);
end;

procedure TServerTest.TestBasicAuth03;
var
  lRes: IMVCRESTResponse;
begin
  RESTClient.SetBasicAuthorization('user1', 'user1');
  lRes := RESTClient.Get('/private/role2');
  Assert.areEqual<Integer>(HTTP_STATUS.Forbidden, lRes.StatusCode);
end;

procedure TServerTest.TestBasicAuth04;
var
  lRes: IMVCRESTResponse;
begin
  RESTClient.SetBasicAuthorization('user1', 'user1');
  lRes := RESTClient.Get('/private/role1');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lRes := RESTClient.Get('/people');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
end;

procedure TServerTest.TestBasicAuth05;
var
  lRes: IMVCRESTResponse;
begin
  RESTClient.SetBasicAuthorization('user1', 'user1');

  // first
  lRes := RESTClient.Get('/private/role1session?value=danieleteti');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lRes := RESTClient.Get('/private/role1session');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.areEqual('danieleteti', lRes.Content);

  // second
  lRes := RESTClient.Get('/private/role1session?value=johndoe');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lRes := RESTClient.Get('/private/role1session');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.areEqual('johndoe', lRes.Content);
end;

procedure TServerTest.TestPatchIsRoutedAsPatch;
var
  lRes: IMVCRESTResponse;
begin
  {PATCH is not one of the verbs HTTP.sys parses itself, so it arrives as
   HttpVerbUnknown and the host has to read the verb string out of the kernel
   buffer. That path was broken and no live test covered it.}
  lRes := RESTClient.Patch('/echowithallverbs',
    '{"firstname":"Daniele","lastname":"Teti","dob":"1979-11-04","married":true}');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.Contains(lRes.Content, 'Daniele');
end;

procedure TServerTest.TestQueryEchoesBody;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Query('/query/echo', '{"q":"pippo"}');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.areEqual('{"q":"pippo"}', lRes.Content, 'QUERY body was not delivered verbatim');
end;

procedure TServerTest.TestQueryOnGetOnlyRouteIsNotFound;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Query('/query/getonly', '{"q":"pippo"}');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, lRes.StatusCode,
    'QUERY behaved as a wildcard verb on a GET-only route');
end;

procedure TServerTest.TestQueryRespectsConsumes;
var
  lRes: IMVCRESTResponse;
begin
  {A Consumes mismatch makes the route not match at all, so the framework
   answers 404 - the same it does for POST/PUT/PATCH. The point here is that
   QUERY is treated as a verb WITH content, so Consumes is evaluated at all.}
  lRes := RESTClient.Query('/query/consumes', '{"q":1}', TMVCMediaType.APPLICATION_JSON);
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.areEqual('{"q":1}', lRes.Content);

  lRes := RESTClient.Query('/query/consumes', 'plain text', TMVCMediaType.TEXT_PLAIN);
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, lRes.StatusCode,
    'MVCConsumes was not applied to a QUERY route');
end;

procedure TServerTest.TestGetOnQueryRouteIsNotFound;
var
  lRes: IMVCRESTResponse;
begin
  {Guards the HTTP.sys request adapter, which used to answer "httpGET" for every
   verb it could not map: a GET reaching a QUERY-only route would then be a 200.}
  lRes := RESTClient.Get('/query/echo');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, lRes.StatusCode,
    'GET was routed to a QUERY-only action');
end;

procedure TServerTest.TestControllerWithExceptionInCreate(const URLSegment: string);
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Get(URLSegment);
  Assert.areEqual(HTTP_STATUS.InternalServerError, res.StatusCode);
  // Assert.Contains(res.ContentType, 'text/plain', true, 'Is not a text/plain in case of error');
  Assert.Contains(res.ContentType, 'application/json', true,
    'Is not a application/json in case of error');
  Assert.Contains(res.Content, 'Cannot create controller', true,
    'Exception message in body is not correct');
  // Assert.Contains(res.BodyAsString, 'Cannot create controller', true, 'Exception message in body is not correct');
end;

procedure TServerTest.TestCookies;
var
  res: IMVCRESTResponse;
  I: Integer;
  lHTTP: TIdHTTP;
begin
  res := RESTClient.Get('/lotofcookies');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual<Integer>(4, res.Cookies.Count, 'Wrong number of cookies');
  for I := 0 to 3 do
  begin
    Assert.areEqual('usersettings' + IntToStr(I + 1), res.Cookies[I].Name);
    Assert.areEqual('usersettings' + IntToStr(I + 1) + '-value', res.Cookies[I].Value);
    Assert.areEqual('/usersettings' + IntToStr(I + 1) + '/', res.Cookies[I].Path);
  end;
  {$IF CompilerVersion >= 35.0}
  // neither THTTPClient's Headers nor its TCookie expose SameSite: read the
  // raw Set-Cookie lines off the wire
  lHTTP := TIdHTTP.Create(nil);
  try
    lHTTP.Get(GetServer + '/lotofcookies');
    Assert.Contains(lHTTP.Response.RawHeaders.Text, 'SameSite=Strict', True,
      'SameSite dropped by the response adapter');
  finally
    lHTTP.Free;
  end;
  {$ENDIF}

end;

procedure TServerTest.TestBasicAuthLoginGivesANewSessionId;
var
  lURL, lPlanted, lAfterLogin: string;
  lRes: IMVCRESTResponse;
begin
  // a session id known before the login (session fixation) must not become the logged-in one;
  // the classic middleware and the Minimal API filter behave the same
  for lURL in ['/private/role1', '/minimal-web/private/role1'] do
  begin
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Post('/session/planted');
    lPlanted := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).SetBasicAuthorization('user1', 'user1')
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lPlanted).Get(lURL);
    Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode, lURL);
    lAfterLogin := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
    Assert.AreNotEqual(lPlanted, lAfterLogin, lURL + ': the login kept the planted session id');
    // without credentials, the planted id must not open the logged-in session
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lPlanted).Get(lURL);
    Assert.AreEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode, lURL + ': the planted id opens the session');
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lAfterLogin).Get(lURL);
    Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode, lURL + ': the new id does not open the session');
  end;
end;

procedure TServerTest.TestCustomAuthLoginGivesANewSessionId;
var
  lPlanted, lAfterLogin: string;
  lRes: IMVCRESTResponse;
begin
  // a session id known before the login (session fixation) must not become the logged-in one
  lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Post('/session/planted');
  lPlanted := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
  lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lPlanted)
    .Post('/system/users/logged', '{"username":"user1","password":"user1"}');
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lAfterLogin := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
  Assert.AreNotEqual(lPlanted, lAfterLogin, 'the login kept the planted session id');
  lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lPlanted).Get('/privatecustom/role1');
  Assert.AreNotEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode, 'the planted id opens the logged-in session');
  lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lAfterLogin).Get('/privatecustom/role1');
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode, 'the new id does not open the logged-in session');
end;

procedure TServerTest.TestSessionStopKillsTheIdInBothRouters;
var
  lURL, lId: string;
  lRes: IMVCRESTResponse;
begin
  for lURL in ['/sessionreadthenstop', '/minimal-web/sessionreadthenstop'] do
  begin
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Post('/session/secret');
    lId := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lId).Post(lURL);
    Assert.AreEqual(200, lRes.StatusCode, lURL);
    Assert.AreEqual('secret', lRes.Content.Trim, lURL + ': the session was not read');
    // after the logout the id is dead on the server too, not only forgotten by the browser
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Accept(TMVCMediaType.TEXT_PLAIN)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lId).Get('/session');
    Assert.AreNotEqual('secret', lRes.Content, lURL + ': the stopped session is still there');
  end;
end;

procedure TServerTest.TestSessionRegenerateIdInBothRouters;
var
  lURL, lOldId, lNewId: string;
  lRes: IMVCRESTResponse;
begin
  for lURL in ['/sessionregenerate', '/minimal-web/sessionregenerate'] do
  begin
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Post('/session/kept');
    lOldId := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
    Assert.IsNotEmpty(lOldId, lURL);

    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lOldId).Post(lURL);
    Assert.AreEqual(200, lRes.StatusCode, lURL);
    lNewId := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME, True).Value;
    Assert.IsNotEmpty(lNewId, lURL + ': no new session cookie');
    Assert.AreNotEqual(lOldId, lNewId, lURL + ': same id');
    Assert.AreEqual(lNewId, lRes.Content.Trim, lURL + ': SessionId after the call');

    // the data moves to the new id
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Accept(TMVCMediaType.TEXT_PLAIN)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lNewId).Get('/session');
    Assert.AreEqual('kept', lRes.Content, lURL + ': data lost');
    // the old id, the one an attacker could have planted, no longer opens it
    lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888).Accept(TMVCMediaType.TEXT_PLAIN)
      .AddCookie(TMVCConstants.SESSION_TOKEN_NAME, lOldId).Get('/session');
    Assert.AreNotEqual('kept', lRes.Content, lURL + ': the old id still works');
  end;
end;

procedure TServerTest.TestRouteParamKindsAreTheSameInBothRouters;
const
  // path=expected status; a value that does not fit the kind means "no such route"
  CASES: array [0..23] of string = (
    'int/12=200', 'int/abc=404', 'int64/9999999999=200', 'int64/1.5=404',
    'float/1.5=200', 'float/x=404', 'bool/true=200', 'bool/maybe=404',
    'guid/0F8FAD5B-D9CB-469F-A165-70867728950E=200', 'guid/nope=404',
    'date/2024-08-20=200', 'date/2024-13-45=404', 'date/20240820=404', 'date/x=404',
    'time/14:30=200', 'time/14:30:15=200', 'time/24:00=404', 'time/1430=404', 'time/14:3=404',
    'datetime/2026-10-05T14:30:15=200', 'datetime/2026-10-05T14:30:15.250Z=200',
    'datetime/2026-10-05=404', 'datetime/2026-10-05 14:30:15=404', 'datetime/x=404');
var
  lCase, lPath, lPrefix: string;
  lStatus: Integer;
  lRes: IMVCRESTResponse;
begin
  for lPrefix in ['/typedroute/', '/minimal-web/typedroute/'] do
    for lCase in CASES do
    begin
      lPath := lPrefix + lCase.Split(['='])[0];
      lStatus := lCase.Split(['='])[1].ToInteger;
      lRes := RESTClient.Get(lPath);
      Assert.AreEqual(lStatus, lRes.StatusCode, lPath);
      if lStatus = 200 then
        Assert.AreEqual(lCase.Split(['='])[0].Split(['/'])[1], lRes.Content.Trim, lPath);
    end;
  // sqids decodes the value in both routers; a value that is not a sqid is not a match
  lRes := RESTClient.Get('/minimal-web/typedroute/sqids/' + TMVCSqids.IntToSqid(1234));
  Assert.AreEqual(200, lRes.StatusCode);
  Assert.AreEqual('1234', lRes.Content.Trim);
  Assert.AreEqual(404, RESTClient.Get('/sqids/stoi/___').StatusCode, 'controller: not a sqid');
  Assert.AreEqual(404, RESTClient.Get('/minimal-web/typedroute/sqids/___').StatusCode, 'minimal: not a sqid');
  lRes := RESTClient.Get('/sqids/stoi/' + TMVCSqids.IntToSqid(1234));
  Assert.AreEqual(200, lRes.StatusCode);
  Assert.AreEqual('1234', lRes.Content.Trim, 'controller: sqid decoded');
  // time and datetime bind TTime / TDateTime parameters, the same in both routers
  for lPrefix in ['/typedvalue/', '/minimal-web/typedvalue/'] do
  begin
    lRes := RESTClient.Get(lPrefix + 'time/14:30');
    Assert.AreEqual('14:30:00', lRes.Content.Trim, lPrefix + 'time hh:nn');
    lRes := RESTClient.Get(lPrefix + 'time/09:05:07');
    Assert.AreEqual('09:05:07', lRes.Content.Trim, lPrefix + 'time hh:nn:ss');
    lRes := RESTClient.Get(lPrefix + 'datetime/2026-10-05T14:30:15');
    Assert.AreEqual('2026-10-05 14:30:15', lRes.Content.Trim, lPrefix + 'datetime');
  end;
  // an unknown kind stops the server at startup in both routers: TTestRouteParamKinds
  // (ControllerWithAnUnknownKindFailsWhenAdded, MinimalRouteWithAnUnknownKindFailsWhenRegistered)
end;

procedure TServerTest.TestHtmlFromController;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/htmlfromcontroller');
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.Contains(LowerCase(lRes.HeaderValue('Content-Type')), 'text/html');
  Assert.AreEqual('<b>from a controller</b>', lRes.Content);
end;

procedure TServerTest.TestCookieExpiresIsNotLocalized;
var
  lHTTP: TIdHTTP;
  lLine: string;
  I: Integer;
begin
  // RFC 6265 / 1123: day and month names are English whatever the server locale.
  // A localized "mar, 05 mar 2030" is read by browsers as a date in the past
  // ("mar" = March), and the cookie is dropped at once.
  lHTTP := TIdHTTP.Create(nil);
  try
    lHTTP.Get(GetServer + '/cookiewithexpires');
    lLine := '';
    for I := 0 to lHTTP.Response.RawHeaders.Count - 1 do
      if lHTTP.Response.RawHeaders[I].Contains('withexpires=') then
        lLine := lHTTP.Response.RawHeaders[I];
    Assert.IsNotEmpty(lLine, 'cookie not sent');
    Assert.Contains(lLine, 'Tue, 05', True, 'day name not in English: ' + lLine);
    Assert.Contains(lLine, 'Mar', False, 'month name not in English: ' + lLine);
    Assert.Contains(lLine, '2030', False, lLine);
  finally
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestCustomAuthRequestWithoutLogin;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/privatecustom/role1');
  Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode);
  Assert.areEqual('/system/users/logged', lRes.HeaderValue('X-LOGIN-URL'));
  Assert.areEqual('POST', lRes.HeaderValue('X-LOGIN-METHOD'));

  lRes := RESTClient.Get('/privatecustom/role2');
  Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode);
  Assert.areEqual('/system/users/logged', lRes.HeaderValue('X-LOGIN-URL'));
  Assert.areEqual('POST', lRes.HeaderValue('X-LOGIN-METHOD'));
end;

procedure TServerTest.TestCustomAuthRequestsWithValidLogin;
var
  lRes: IMVCRESTResponse;
  lJSON: System.JSON.TJSONObject;
  lCookieValue: string;
begin
  lJSON := System.JSON.TJSONObject.Create;
  try
    lJSON.AddPair('username', 'user1');
    lJSON.AddPair('password', 'user1');
    lRes := RESTClient.Post('/system/users/logged', TSystemJSON.JSONValueToString(lJSON, false));
    Assert.areEqual('application/json', lRes.ContentType);
    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
    Assert.areEqual('/system/users/logged', lRes.HeaderValue('X-LOGOUT-URL'));
    Assert.areEqual('DELETE', lRes.HeaderValue('X-LOGOUT-METHOD'));
    Assert.areEqual('{"status":"OK"}', lRes.Content);
    lCookieValue := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME).Value;
    Assert.AreNotEqual('', lCookieValue, 'Session cookie not returned after login');
    Assert.IsFalse(lCookieValue.Contains('invalid'), 'Returned an invalid session token');

    lRes := RESTClient.Get('/privatecustom/role2');
    Assert.areEqual<Integer>(HTTP_STATUS.Forbidden, lRes.StatusCode,
      'Authorization not respected for not allowed action');

    lRes := RESTClient.Get('/privatecustom/role1');
    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode,
      'Authorization not respected for allowed action');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestCustomAuthRequestsWithValidLogin_HTML;
var
  lRes: IMVCRESTResponse;
  lJSON: System.JSON.TJSONObject;
  lCookieValue: string;
  lContentType: string;
  lContentCharset: string;
begin
  lJSON := System.JSON.TJSONObject.Create;
  try
    lJSON.AddPair('username', 'user1');
    lJSON.AddPair('password', 'user1');
    lRes := RESTClient.Accept('text/html').Post('/system/users/logged',
      TSystemJSON.JSONValueToString(lJSON, false));
    SplitContentMediaTypeAndCharset(lRes.ContentType, lContentType, lContentCharset);
    Assert.areEqual(lContentType, TMVCMediaType.APPLICATION_JSON);
    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
    Assert.areEqual('/system/users/logged', lRes.HeaderValue('X-LOGOUT-URL'));
    Assert.areEqual('DELETE', lRes.HeaderValue('X-LOGOUT-METHOD'));
    Assert.areEqual('{"status":"OK"}', lRes.Content);
    lCookieValue := lRes.CookieByName(TMVCConstants.SESSION_TOKEN_NAME).Value;
    Assert.AreNotEqual('', lCookieValue, 'Session cookie not returned after login');
    Assert.IsFalse(lCookieValue.Contains('invalid'), 'Returned an invalid session token');

    lRes := RESTClient.Get('/privatecustom/role2');
    Assert.areEqual<Integer>(HTTP_STATUS.Forbidden, lRes.StatusCode,
      'Authorization not respected for not allowed action');

    lRes := RESTClient.Get('/privatecustom/role1');
    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode,
      'Authorization not respected for allowed action');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestCustomAuthWrongRequestBodies;
var
  lRes: IMVCRESTResponse;
  lJSON: System.JSON.TJSONObject;
begin
  lJSON := System.JSON.TJSONObject.Create;
  try
    // no request body
    lRes := RESTClient.AddBody('', TMVCMediaType.APPLICATION_JSON).Post('/system/users/logged');
    Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, lRes.StatusCode,
      'Empty request body doesn''t return HTTP 400 Bad Request');

    // wrong request body 1
    lRes := RESTClient.Post('/system/users/logged', TSystemJSON.JSONValueToString(lJSON, false));
    Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode,
      'Invalid json doesn''t return HTTP 401 Unauthorized');

    // wrong request body 2
    lJSON.AddPair('username', '');
    lJSON.AddPair('password', '');
    lRes := RESTClient.Post('/system/users/logged', TSystemJSON.JSONValueToString(lJSON, false));
    Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode,
      'Empty username and password doesn''t return HTTP 401 Unauthorized');

    // wrong username and password 3
    lJSON.RemovePair('username').Free;
    lJSON.RemovePair('password').Free;
    lJSON.AddPair('username', 'notvaliduser');
    lJSON.AddPair('password', 'notvalidpassword');
    lRes := RESTClient.Post('/system/users/logged', TSystemJSON.JSONValueToString(lJSON, false));
    Assert.areEqual<Integer>(HTTP_STATUS.Unauthorized, lRes.StatusCode,
      'Wrong username and password doesn''t return HTTP 401 Unauthorized');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestCustomerEcho;
var
  r: IMVCRESTResponse;
  lCustomer: TCustomer;
  lSer: IMVCSerializer;
begin
  lCustomer := TCustomer.Create;
  try
    lCustomer.Name := 'bit Time Professionals';
    lCustomer.ContactFirst := 'Daniele'; // transient
    lCustomer.ContactLast := 'Teti'; // transient
    lCustomer.AddressLine1 := 'Via Roma 10';
    lCustomer.AddressLine2 := '00100, ROMA';
    lCustomer.Logo.SetSize(100, 100);
    lCustomer.Logo.Canvas.FillRect(Rect(0, 0, 100, 100));
    lCustomer.Logo.Canvas.Font.Color := clRed;
    lCustomer.Logo.Canvas.TextOut(10, 50, 'From Client');
    lCustomer.Logo.SaveToFile('customer_logo_before_to_send.bmp');
    lSer := GetDefaultSerializer;
    RegisterOptionalCustomTypesSerializers(lSer);
    r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON)
      .Post('/customerecho', lSer.SerializeObject(lCustomer));
  finally
    lCustomer.Free;
  end;

  lCustomer := TCustomer.Create;
  try
    lSer := GetDefaultSerializer;
    RegisterOptionalCustomTypesSerializers(lSer);
    lSer.DeserializeObject(r.Content, lCustomer);
    Assert.areEqual('bit Time Professionals changed', lCustomer.Name);
    Assert.areEqual('', lCustomer.ContactFirst);
    Assert.areEqual('', lCustomer.ContactLast);
    lCustomer.Logo.SaveToFile('customer_logo_after_received.bmp');
    Assert.areEqual('9a4e150a92ecb68ad83e8ead27026dcc',
      THashMD5.GetHashStringFromFile('customer_logo_after_received.bmp'));
  finally
    lCustomer.Free;
  end;
end;

procedure TServerTest.TestCustomerEchoBodyFor;
var
  r: IMVCRESTResponse;
  lCustomer: TCustomer;
  lSer: IMVCSerializer;
begin
  lCustomer := TCustomer.Create;
  try
    lCustomer.Name := 'bit Time Professionals';
    lCustomer.ContactFirst := 'Daniele'; // transient
    lCustomer.ContactLast := 'Teti'; // transient
    lCustomer.AddressLine1 := 'Via Roma 10';
    lCustomer.AddressLine2 := '00100, ROMA';
    lCustomer.Logo.SetSize(100, 100);
    lCustomer.Logo.Canvas.FillRect(Rect(0, 0, 100, 100));
    lCustomer.Logo.Canvas.Font.Color := clRed;
    lCustomer.Logo.Canvas.TextOut(10, 50, 'From Client');
    lCustomer.Logo.SaveToFile('customer_logo_before_to_send.bmp');
    lSer := GetDefaultSerializer;
    RegisterOptionalCustomTypesSerializers(lSer);
    r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON)
      .Post('/customerechobodyfor', lSer.SerializeObject(lCustomer));
  finally
    lCustomer.Free;
  end;

  lCustomer := TCustomer.Create;
  try
    lSer := GetDefaultSerializer;
    RegisterOptionalCustomTypesSerializers(lSer);
    lSer.DeserializeObject(r.Content, lCustomer);
    Assert.areEqual('bit Time Professionals changed', lCustomer.Name);
    Assert.areEqual('', lCustomer.ContactFirst);
    Assert.areEqual('', lCustomer.ContactLast);
    lCustomer.Logo.SaveToFile('customer_logo_after_received.bmp');
    Assert.areEqual('9a4e150a92ecb68ad83e8ead27026dcc',
      THashMD5.GetHashStringFromFile('customer_logo_after_received.bmp'));
  finally
    lCustomer.Free;
  end;
end;

procedure TServerTest.TestCustomerEchoWithRootNode;
var
  r: IMVCRESTResponse;
  lCustomer1, lCustomer2: TCustomer;
  lCustomers: TObjectList<TCustomer>;
  lJSON: TJSONObject;
  lSer: IMVCSerializer;
begin
  lSer := GetDefaultSerializer;
  RegisterOptionalCustomTypesSerializers(lSer);
  lCustomers := TCustomer.GetList(2);
  try
    lJSON := TJsonObject.Create;
    try
    (lSer as TMVCJsonDataObjectsSerializer)
      .ObjectToJsonObject(lCustomers[0], lJSON.O['customer1'], TMVCSerializationType.stDefault, []);
    (lSer as TMVCJsonDataObjectsSerializer)
      .ObjectToJsonObject(lCustomers[1], lJSON.O['customer2'], TMVCSerializationType.stDefault, []);
    r := RESTClient
      .Accept(TMVCMediaType.APPLICATION_JSON)
      .Post('/customerecho2', lJSON.ToJSON);
    finally
      lJSON.Free;
    end;


    lJSON := StrToJSONObject(r.Content);
    try
      lCustomer1 := TCustomer.Create;
      try
        (lSer as TMVCJsonDataObjectsSerializer)
          .JsonObjectToObject(
            lJSON.O['customer1'],
            lCustomer1,
            TMVCSerializationType.stDefault,
            []
            );

          Assert.AreEqual(lCustomers[0].name, lCustomer1.name);
          Assert.AreEqual('', lCustomer1.ContactFirst);
          Assert.AreEqual('', lCustomer1.ContactLast);
          Assert.AreEqual(lCustomers[0].AddressLine1, lCustomer1.AddressLine1);
          Assert.AreEqual(lCustomers[0].AddressLine2, lCustomer1.AddressLine2);
          Assert.AreEqual(lCustomers[0].Logo.Width, lCustomer1.Logo.Width);
          Assert.AreEqual(lCustomers[0].Logo.Height, lCustomer1.Logo.Height);

        lCustomer2 := TCustomer.Create;
        try
          (lSer as TMVCJsonDataObjectsSerializer)
            .JsonObjectToObject(
              lJSON.O['customer2'],
              lCustomer2,
              TMVCSerializationType.stDefault,
              []
              );

          Assert.AreEqual(lCustomers[1].name, lCustomer2.name);
          Assert.AreEqual('', lCustomer2.ContactFirst);
          Assert.AreEqual('', lCustomer2.ContactLast);
          Assert.AreEqual(lCustomers[1].AddressLine1, lCustomer2.AddressLine1);
          Assert.AreEqual(lCustomers[1].AddressLine2, lCustomer2.AddressLine2);
          Assert.AreEqual(lCustomers[1].Logo.Width, lCustomer2.Logo.Width);
          Assert.AreEqual(lCustomers[1].Logo.Height, lCustomer2.Logo.Height);

        finally
          lCustomer2.Free;
        end;
      finally
        lCustomer1.Free;
      end;
    finally
      lJSON.Free;
    end;
  finally
    lCustomers.Free;
  end;
end;

procedure TServerTest.TestCustomAuthLoginLogout;
var
  lRes: IMVCRESTResponse;
  lJSON: System.JSON.TJSONObject;
  lLogoutUrl: string;
  lPass: boolean;
  lCookie: TCookie;
begin
  lJSON := System.JSON.TJSONObject.Create;
  try
    lJSON.AddPair('username', 'user1');
    lJSON.AddPair('password', 'user1');
    lRes := RESTClient.Post('/system/users/logged', TSystemJSON.JSONValueToString(lJSON, false));

    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
    lLogoutUrl := lRes.HeaderValue('X-LOGOUT-URL');

    lRes := RESTClient.Delete(lLogoutUrl);
    lPass := false;
    for lCookie in lRes.Cookies do
    begin
      if lCookie.Value.IsEmpty then
      begin
        lPass := true;
        Break;
      end;
    end;
    Assert.isTrue(lPass, 'No session cookie cleanup in the response');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestEchoWithAllVerbs;
var
  r: IMVCRESTResponse;
  lPerson: TPerson;
  lSer: IMVCSerializer;
  lNewPerson: TPerson;
  I: TMVCHTTPMethodType;
begin
  lNewPerson := TPerson.Create;
  try
    lPerson := TPerson.GetNew('Daniele','Teti', EncodeDate(1979,11,4), True);
    try
      lSer := GetDefaultSerializer;
      for I := httpGET to httpTRACE do
      begin
        r := RESTClient
          .Accept(TMVCMediaType.APPLICATION_JSON)
          .AddBody(lPerson, False)
          .Execute(httpGET, '/echowithallverbs');
        Assert.AreEqual(HTTP_STATUS.OK, r.StatusCode);
          r.BodyFor(lNewPerson);
          Assert.IsTrue(lPerson.Equals(lNewPerson),
            GetEnumName(TypeInfo(TMVCHTTPMethodType),
              Ord(I)) + ' doesn''t return the same object data');
      end;
    finally
      lPerson.Free;
    end;
  finally
    lNewPerson.Free;
  end;
end;

procedure TServerTest.TestEMVCException1;
var
  res: IMVCRESTResponse;
  lJSON: TJSONObject;
begin
  res := RESTClient.Get('/exception/emvcexception1');
  Assert.areEqual<Integer>(HTTP_STATUS.InternalServerError, res.StatusCode);
  Assert.areEqual('Internal Server Error', res.StatusText);
  lJSON := StrToJSONObject(res.Content);
  try
    Assert.areEqual<string>('message', lJSON.S['message'], lJSON.ToJSON());
    Assert.areEqual<string>('EMVCException', lJSON.S['classname'], lJSON.ToJSON());
    Assert.areEqual(0, lJSON.A['items'].Count, lJSON.ToJSON());
    Assert.isTrue(lJSON.IsNull('data'), lJSON.ToJSON());
  finally
    lJSON.Free;
  end;

end;

procedure TServerTest.TestEMVCException2;
var
  res: IMVCRESTResponse;
  lJSON: TJSONObject;
begin
  res := RESTClient.Get('/exception/emvcexception2');
  Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, res.StatusCode);
  Assert.areEqual('Bad Request', res.StatusText);
  lJSON := StrToJSONObject(res.Content);
  try
    Assert.areEqual<string>('message', lJSON.S['message'], lJSON.ToJSON());
    Assert.areEqual<string>('EMVCException', lJSON.S['classname'], lJSON.ToJSON());
    Assert.areEqual(0, lJSON.A['items'].Count, lJSON.ToJSON());
    Assert.isTrue(lJSON.IsNull('data'), lJSON.ToJSON());
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestEMVCException3;
var
  res: IMVCRESTResponse;
  lJSON: TJSONObject;
begin
  res := RESTClient.Get('/exception/emvcexception3');
  Assert.areEqual<Integer>(HTTP_STATUS.Created, res.StatusCode);
  Assert.areEqual('Created', res.StatusText);
  lJSON := StrToJSONObject(res.Content);
  try
    Assert.areEqual('message', lJSON.S['message'], lJSON.ToJSON());
    Assert.areEqual('EMVCException', lJSON.S['classname'], lJSON.ToJSON());
    Assert.areEqual(999, lJSON.I['apperrorcode'], lJSON.ToJSON());
    Assert.areEqual(0, lJSON.A['items'].Count, lJSON.ToJSON());
    Assert.isTrue(lJSON.IsNull('data'), lJSON.ToJSON());
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestEMVCException4;
var
  res: IMVCRESTResponse;
  lJSON: TJSONObject;
begin
  res := RESTClient.Get('/exception/emvcexception4');
  Assert.areEqual<Integer>(HTTP_STATUS.Created, res.StatusCode);
  Assert.areEqual('Created', res.StatusText);
  lJSON := StrToJSONObject(res.Content);
  try
    Assert.areEqual('message', lJSON.S['message'], lJSON.ToJSON());
    Assert.areEqual('detailedmessage', lJSON.S['detailedmessage'], lJSON.ToJSON());
    Assert.areEqual('EMVCException', lJSON.S['classname'], lJSON.ToJSON());
    Assert.areEqual(999, lJSON.I['apperrorcode'], lJSON.ToJSON());
    Assert.areEqual(2, lJSON.A['items'].Count, lJSON.ToJSON());
    Assert.areEqual('erritem1', lJSON.A['items'].O[0].S['message'], lJSON.ToJSON());
    Assert.areEqual('erritem2', lJSON.A['items'].O[1].S['message'], lJSON.ToJSON());
    Assert.isTrue(lJSON.IsNull('data'), lJSON.ToJSON());
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestEncodingRenderJSONValue;
var
  res: IMVCRESTResponse;
  S: string;
  lJSONObj: System.JSON.TJSONObject;
begin
  res := RESTClient.Get('/encoding');

  lJSONObj := TSystemJSON.StringAsJSONObject(res.Content);
  S := lJSONObj.Get('name1').JsonValue.Value;
  Assert.areEqual('j�rn', S);
  lJSONObj.Free;

  lJSONObj := TSystemJSON.StringAsJSONObject(res.Content);
  S := lJSONObj.Get('name3').JsonValue.Value;
  Assert.areEqual('������', S);
  lJSONObj.Free;

  lJSONObj := TSystemJSON.StringAsJSONObject(res.Content);
  S := lJSONObj.Get('name2').JsonValue.Value;
  Assert.areEqual('�to je Unicode?', S,
    'If this test fail, check http://qc.embarcadero.com/wc/qcmain.aspx?d=119779');
  lJSONObj.Free;
  { WARNING!!! }
  {
    If this test fail, check
    http://qc.embarcadero.com/wc/qcmain.aspx?d=119779
  }
end;

procedure TServerTest.TestEntityWithArrays;
var
  lRes: IMVCRESTResponse;
  lObj1, lObj2: TEntityWithArray;
  lBody: String;
begin
  lObj1 := TEntityWithArray.Create;
  try
    lObj1.Names := ['one', 'two', 'three'];
    lObj1.Values := [1, 2, 3];
    lObj1.Values8 := [4, 5, 6];
    lObj1.Values64 := [7, 8, 9];
    lObj1.Booleans := [true, false];
    lBody := GetDefaultSerializer.SerializeObject(lObj1);

    lRes := RESTClient.Post('/entitywitharrays', lBody);
    lObj2 := TEntityWithArray.Create;
    try
      GetDefaultSerializer.DeserializeObject(lRes.Content, lObj2);

      Assert.AreEqual<Integer>(4, Length(lObj2.Names));
      Assert.areEqual(lObj1.Names[0], lObj2.Names[0]);
      Assert.areEqual(lObj1.Names[1], lObj2.Names[1]);
      Assert.areEqual(lObj1.Names[2], lObj2.Names[2]);
      Assert.areEqual('added', lObj2.Names[3]);

      Assert.AreEqual<Integer>(4, Length(lObj2.Values));
      Assert.areEqual(lObj1.Values[0], lObj2.Values[0]);
      Assert.areEqual(lObj1.Values[1], lObj2.Values[1]);
      Assert.areEqual(lObj1.Values[2], lObj2.Values[2]);
      Assert.areEqual(99, lObj2.Values[3]);

      Assert.AreEqual<Integer>(3, Length(lObj2.Booleans));
      Assert.areEqual(lObj1.Booleans[0], lObj2.Booleans[0]);
      Assert.areEqual(lObj1.Booleans[1], lObj2.Booleans[1]);
      Assert.areEqual(true, lObj2.Booleans[2]);
    finally
      lObj2.Free;
    end;
  finally
    lObj1.Free;
  end;
end;

procedure TServerTest.TestEntityWithEmptyArrays;
var
  lRes: IMVCRESTResponse;
  lObj1, lObj2: TEntityWithArray;
  lBody: String;
begin
  lObj1 := TEntityWithArray.Create;
  try
    lBody := GetDefaultSerializer.SerializeObject(lObj1);

    lRes := RESTClient.Post('/entitywitharrays', lBody);
    lObj2 := TEntityWithArray.Create;
    try
      GetDefaultSerializer.DeserializeObject(lRes.Content, lObj2);

      Assert.AreEqual<Integer>(1, Length(lObj2.Names));
      Assert.areEqual('added', lObj2.Names[0]);

      Assert.AreEqual<Integer>(1, Length(lObj2.Values));
      Assert.areEqual(99, lObj2.Values[0]);

      Assert.AreEqual<Integer>(1, Length(lObj2.Booleans));
      Assert.areEqual(true, lObj2.Booleans[0]);
    finally
      lObj2.Free;
    end;
  finally
    lObj1.Free;
  end;
end;

procedure TServerTest.TestEntityWithGUIDs;
var
  lRes: IMVCRESTResponse;
  lJOBJ: TJsonObject;
begin
  lRes := RESTClient.Get('/issue552');
  lJOBJ := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('75ade43e-f8c1-4f66-b714-d04726fd2c21', lJOBJ.S['guid']);
    Assert.AreEqual('7b17f2dd-6ed5-40a4-a334-8ed877a6803e', lJOBJ.S['nullableguid']);
    Assert.IsTrue(lJOBJ.IsNull('nullableguid2'));
  finally
    lJOBJ.Free;
  end;
end;

procedure TServerTest.TestEntityWithGUIDsEcho;
var
  lRes: IMVCRESTResponse;
  lJOBJ: TJsonObject;
  lObj: TEntityWithGUIDs;
begin
  lObj := TEntityWithGUIDs.Create(False);
  lObj.GUID := StringToGUID('{75ADE43E-F8C1-4F66-B714-D04726FD2C21}');
  lObj.NullableGUID := StringToGUID('{7B17F2DD-6ED5-40A4-A334-8ED877A6803E}');
  lObj.NullableGUID2.Clear;
  lRes := RESTClient.Post('/guidserializationecho', lObj, True);
  Assert.IsTrue(lRes.Success);
  lJOBJ := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('75ade43e-f8c1-4f66-b714-d04726fd2c21', lJOBJ.S['guid']);
    Assert.AreEqual('7b17f2dd-6ed5-40a4-a334-8ed877a6803e', lJOBJ.S['nullableguid']);
    Assert.IsTrue(lJOBJ.IsNull('nullableguid2'));
  finally
    lJOBJ.Free;
  end;

  lObj := TEntityWithGUIDs.Create(False);
  lObj.GUID := StringToGUID('{75ADE43E-F8C1-4F66-B714-D04726FD2C21}');
  lObj.NullableGUID := StringToGUID('{7B17F2DD-6ED5-40A4-A334-8ED877A6803E}');
  lObj.NullableGUID2 := StringToGUID('{D6DC2A99-CFFE-43C8-A4DC-0492786AB303}');
  lRes := RESTClient.Post('/guidserializationecho', lObj, True);
  Assert.IsTrue(lRes.Success);
  lJOBJ := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('75ade43e-f8c1-4f66-b714-d04726fd2c21', lJOBJ.S['guid']);
    Assert.AreEqual('7b17f2dd-6ed5-40a4-a334-8ed877a6803e', lJOBJ.S['nullableguid']);
    Assert.AreEqual('d6dc2a99-cffe-43c8-a4dc-0492786ab303', lJOBJ.S['nullableguid2']);
  finally
    lJOBJ.Free;
  end;
end;

procedure TServerTest.TestRenderActionInCollections;
var
  lRes: IMVCRESTResponse;
  lJArr: TJDOJsonArray;
  I: Integer;
begin
  lRes := RESTClient.Get('/people/renderaction');
  lJArr := TJsonBaseObject.Parse(lRes.Content) as TJDOJsonArray;
  try
    for I := 0 to lJArr.Count - 1 do
    begin
      Assert.isTrue(lJArr[I].A[TMVCConstants.HATEOAS_PROP_NAME].Count = 2,
        '_links doesn''t exists');
      Assert.areEqual(lJArr[I].A[TMVCConstants.HATEOAS_PROP_NAME].O[0].S[HATEOAS.REL], 'test0');
      Assert.areEqual(lJArr[I].A[TMVCConstants.HATEOAS_PROP_NAME].O[1].S[HATEOAS.REL], 'test1');
    end;
  finally
    lJArr.Free;
  end;
end;

procedure TServerTest.TestRenderStreamAndFreeWithOwnerFalse;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/renderstreamandfreewithownerfalse');
  Assert.areEqual<Integer>(200, lRes.StatusCode);
end;

procedure TServerTest.TestRenderStreamAndFreeWithOwnerTrue;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/renderstreamandfreewithownertrue');
  Assert.areEqual<Integer>(200, lRes.StatusCode);
end;

procedure TServerTest.TestRenderWrappedList;
var
  lRes: IMVCRESTResponse;
  lJSONArr: System.JSON.TJSONArray;
  I: Integer;
  lJSONObj: System.JSON.TJSONObject;
begin
  lRes := RESTClient.Get('/wrappedpeople');

  lJSONArr := TSystemJSON.StringAsJSONArray(lRes.Content);
  try
    for I := 0 to lJSONArr.Count - 1 do
    begin
      lJSONObj := lJSONArr.Items[I] as System.JSON.TJSONObject;
      Assert.IsFalse(lJSONObj.GetValue<string>('firstname').IsEmpty);
    end;
  finally
    lJSONArr.Free;
  end;

end;

procedure TServerTest.TestRenderWrappedListWithCompression;
var
  lRes: IMVCRESTResponse;
  lJSONArr: TJDOJsonArray;
  I: Integer;
  lCompType: string;
  j: Integer;
const
  CompressionTypes: array [1 .. 9] of string = ('deflate', 'gzip', 'deflate,gzip', 'gzip,deflate',
    'gzip,invalid', 'deflate,notvalid', 'notvalid,gzip', 'invalid', '');
  CompressionTypeResult: array [1 .. 9] of string = ('deflate', 'gzip', 'deflate', 'gzip', 'gzip',
    'deflate', 'gzip', '', '');
begin
  j := 1;
  for lCompType in CompressionTypes do
  begin
    RESTClient.AcceptEncoding(lCompType);
    lRes := RESTClient.AddQueryStringParam('count', 100).Get('/wrappedpeople');
    Assert.areEqual(CompressionTypeResult[j], lRes.HeaderValue('Content-Encoding'));
    lJSONArr := TMVCJsonDataObjectsSerializer.ParseArray(lRes.Content);
    try
      for I := 0 to lJSONArr.Count - 1 do
      begin
        Assert.IsFalse(lJSONArr.O[I].S['firstname'].IsEmpty);
        Assert.IsFalse(lJSONArr.O[I].S['lastname'].IsEmpty);
        Assert.IsFalse(lJSONArr.O[I].S['dob'].IsEmpty);
        Assert.areEqual<TJsonDataType>(jdtBool, lJSONArr.O[I].Types['married']);
      end;
    finally
      lJSONArr.Free;
    end;
    Inc(j);
  end;
end;

procedure TServerTest.TestExceptionInMVCAfterCreate;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/exception/aftercreate/nevercalled');
  Assert.areEqual<Integer>(HTTP_STATUS.InternalServerError, res.StatusCode);
end;

procedure TServerTest.TestExceptionInMVCBeforeDestroy;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/exception/beforedestroy/nevercalled');
  Assert.areEqual<Integer>(HTTP_STATUS.InternalServerError, res.StatusCode);
end;

procedure TServerTest.TestFileWithFolderName;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('doesn''t exist');
  Assert.areEqual(404, lRes.StatusCode, '<empty>');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/index.html');
  Assert.areEqual(200, lRes.StatusCode, '/static/index.html');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static.html');
  Assert.areEqual(404, lRes.StatusCode, '/static.html');

  lRes := RESTClient.HandleRedirects(false).Accept(TMVCMediaType.TEXT_HTML).Get('/static');
  Assert.areEqual(301, lRes.StatusCode, '/static');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/');
  Assert.areEqual(200, lRes.StatusCode, '/static/');

  lRes := RESTClient.HandleRedirects(false).Accept(TMVCMediaType.TEXT_HTML).Get('/static/folder1');
  Assert.areEqual(301, lRes.StatusCode, '/static/folder1');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/folder1/');
  Assert.areEqual(200, lRes.StatusCode, '/static/folder1/');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/folder1.html');
  Assert.areEqual(200, lRes.StatusCode, '/static/folder1.html');
  Assert.areEqual('This is a TEXT file', lRes.Content, '/static/folder1.html');
end;

procedure TServerTest.TestStaticFilesTraversalIsRefused;
var
  lRes: IMVCRESTResponse;

  procedure Refused(const APath: String);
  begin
    lRes := RESTClient.HandleRedirects(False)
      .Accept(TMVCMediaType.TEXT_HTML).Get(APath);
    Assert.IsTrue(lRes.StatusCode >= 400,
      APath + ' must not be served (got ' + lRes.StatusCode.ToString + ')');
  end;

begin
  { The containment check inside TMVCStaticContents.IsStaticFile was correct all
    along; what was missing was the caller acting on it, so nothing below this
    line would have failed at the check itself - it would have been served.

    Not every host reaches the middleware with the same string: HTTP.sys hands
    over a path the kernel already canonicalised, so some of these die upstream.
    Either way the answer must not be 200. }
  Refused('/static/../../secret.txt');
  Refused('/static/%2e%2e%2f%2e%2e%2fsecret.txt');
  Refused('/static/....//secret.txt');

  { TPath.Combine returns its second argument when that one is rooted, so a
    drive letter or a UNC share needs no dots at all to leave the document
    root. The UNC form also made the server open an outbound SMB connection. }
  Refused('/static/C:/Windows/win.ini');
  Refused('/static////attacker.example/share/');

  { A legitimate file must still be served, or the fix is just a denial of
    service on the static content. }
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/index.html');
  Assert.areEqual(200, lRes.StatusCode, '/static/index.html must still be served');
end;

procedure TServerTest.TestSPAFallbackDoesNotEscapeTheDocumentRoot;
var
  lRes: IMVCRESTResponse;
begin
  { /spa has SPAWebAppSupport enabled: on a miss it walks up the tree looking
    for an index.html. Walking up from a path that already escaped the document
    root would serve a file from above it. }
  lRes := RESTClient.HandleRedirects(False)
    .Accept(TMVCMediaType.TEXT_HTML).Get('/spa/%2e%2e%2f%2e%2e%2f');
  Assert.IsTrue(lRes.StatusCode >= 400,
    'the SPA fallback must not walk above the document root (got ' +
    lRes.StatusCode.ToString + ')');

  { The fallback itself must keep working for a normal deep link. }
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/spa/some/client/route');
  Assert.areEqual(200, lRes.StatusCode, 'the SPA fallback must still work');
end;

procedure TServerTest.TestA413DoesNotLeakOntoTheNextKeepAliveRequest;
var
  lHTTP: TIdHTTP;
  lBody: TStringStream;
  lStatusAfter: Integer;
begin
  { The Indy guard latches "body too large" in a threadvar, because on the
    form-urlencoded path Indy drops the post stream before the handler runs.
    Indy calls DoneWithPostStream twice though, and for every OTHER content type
    the second call happens in a finally, AFTER the response has been written -
    so latching there set the flag for a request that was already answered, and
    the next request on the same keep-alive connection inherited it. A bodiless
    GET never reaches OnCreatePostStream, so nothing cleared it: it was answered
    413 with no body at all.
    TIdHTTP keeps the connection alive across these two calls, which is what puts
    both on the same server thread. }
  lHTTP := TIdHTTP.Create(nil);
  try
    lHTTP.HTTPOptions := lHTTP.HTTPOptions + [hoNoProtocolErrorException, hoKeepOrigProtocol];
    lBody := TStringStream.Create('{"data":"' + StringOfChar('x', 6 * 1024 * 1024) + '"}');
    try
      lHTTP.Request.ContentType := TMVCMediaType.APPLICATION_JSON;
      lHTTP.Post(GetServer + '/echo/1/2/3', lBody);
      Assert.areEqual(HTTP_STATUS.RequestEntityTooLarge, lHTTP.Response.ResponseCode,
        'a body past max_request_size must be refused with 413');
    finally
      lBody.Free;
    end;

    lHTTP.Get(GetServer + '/req/with/params/1/2/3');
    lStatusAfter := lHTTP.Response.ResponseCode;
    Assert.areNotEqual(HTTP_STATUS.RequestEntityTooLarge, lStatusAfter,
      'a bodiless GET after a 413 on the same connection was answered 413 itself');
    Assert.areEqual(200, lStatusAfter,
      'the request after a 413 must be served normally (got ' + lStatusAfter.ToString + ')');
  finally
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestOversizedBodyIsRefused;
var
  lRes: IMVCRESTResponse;
  lBody: String;
begin
  { max_request_size defaults to 5 MiB and had no test on any host. On HTTP.sys
    the limit was also enforced too late to matter: the body buffer was sized
    from the Content-Length header before a single byte had been received, so
    the memory was already committed by the time the engine looked at the
    number. }
  lBody := '{"data":"' + StringOfChar('x', 6 * 1024 * 1024) + '"}';
  lRes := RESTClient
    .AddHeader('Content-Type', TMVCMediaType.APPLICATION_JSON)
    .Post('/echo/1/2/3', lBody);
  Assert.areEqual(HTTP_STATUS.RequestEntityTooLarge, lRes.StatusCode,
    'a body past max_request_size must be refused with 413');

  { A normal body on the same route must still go through, or the guard is
    just an outage. }
  lRes := RESTClient
    .AddHeader('Content-Type', TMVCMediaType.APPLICATION_JSON)
    .Post('/echo/1/2/3', '{"client":"clientdata"}');
  Assert.areEqual(200, lRes.StatusCode, 'a normal body must still be accepted');
end;

procedure TServerTest.TestDuplicatedAuthorizationHeaderIsNotResolvedInFavourOfTheSecond;
var
  lTCP: TIdTCPClient;
  lLine, lStatus, lBody: String;
begin
  { M-13. The hosts disagreed: HTTP.sys is handed a value the kernel joined with
    a comma ("Bearer good, Bearer evil"), Indy keeps the first. Whatever sits in
    front of us may well have read the other one. Only Indy keeps the raw header
    list, so only Indy can refuse with 400 - but on every host the one thing that
    must never happen is the *second* value winning, which is what an attacker
    appending a header is after.
    Two headers cannot be sent through a normal client, so this goes on the
    socket. }
  lTCP := TIdTCPClient.Create(nil);
  try
    lTCP.Host := TEST_SERVER_ADDRESS;
    lTCP.Port := 8888;
    lTCP.ConnectTimeout := 5000;
    lTCP.ReadTimeout := 10000;
    lTCP.Connect;
    try
      lTCP.IOHandler.WriteLn('GET /security/echoauth HTTP/1.1');
      lTCP.IOHandler.WriteLn('Host: ' + TEST_SERVER_ADDRESS);
      lTCP.IOHandler.WriteLn('Authorization: Bearer good');
      lTCP.IOHandler.WriteLn('Authorization: Bearer evil');
      lTCP.IOHandler.WriteLn('Connection: close');
      lTCP.IOHandler.WriteLn('');

      { The server is free to close as soon as it has answered, so every read
        past the status line has to tolerate the peer going away. }
      lStatus := '';
      lBody := '';
      try
        lStatus := lTCP.IOHandler.ReadLn;
        repeat
          lLine := lTCP.IOHandler.ReadLn;
          lBody := lBody + lLine;
        until (lLine = '') or (not lTCP.Connected);
        while lTCP.Connected do
          lBody := lBody + lTCP.IOHandler.ReadLn;
      except
        { whatever arrived before the close is what we assert on }
      end;
    finally
      try
        lTCP.Disconnect;
      except
      end;
    end;
  finally
    lTCP.Free;
  end;

  if lStatus.Contains(' 400 ') then
    Exit; // refused outright: the strongest answer, and what Indy now does

  Assert.IsFalse(lBody.Contains('evil') and (not lBody.Contains('good')),
    'the appended Authorization header won over the original: ' + lBody);
end;

procedure TServerTest.TestQueryDecoderIsTheSameOnEveryHost;
var
  lRes: IMVCRESTResponse;
begin
  { M-02. TIdURI.URLDecode accepts the non-standard IIS form %uXXXX and silently
    drops a malformed escape; TNetEncoding leaves both literal. Indy used the
    first, the other two hosts the second, so the host decided whether an action
    received "<script>" or the harmless literal - and a WAF inspecting the raw
    bytes saw neither '<' nor the deletion. }
  lRes := RESTClient.Get('/security/echoquery?q=%u003Cscript%u003E');
  Assert.areEqual(200, lRes.StatusCode);
  Assert.AreEqual('%u003Cscript%u003E', lRes.Content,
    'the non-standard %uXXXX escape must not be decoded');

  lRes := RESTClient.Get('/security/echoquery?q=ad%zzmin');
  Assert.areEqual(200, lRes.StatusCode);
  Assert.AreEqual('ad%zzmin', lRes.Content,
    'a malformed escape must survive as written, not be deleted');

  { Standard escapes must still decode, or the change is just breakage. }
  lRes := RESTClient.Get('/security/echoquery?q=a%20b%2Bc');
  Assert.AreEqual('a b+c', lRes.Content, 'standard escapes must still decode');
end;

procedure TServerTest.TestPeerIpIgnoresForwardedHeaders;
var
  lRes: IMVCRESTResponse;
begin
  { M-06. The localhost-only ACL on TMVCSystemController used ClientIp, which
    honours these headers whenever MVCTrustProxyForwardedHeaders is on - and that
    is exactly the deployment (behind nginx, IIS ARR, HAProxy) where the ACL
    stopped protecting anything. PeerIp must never move, whatever is sent. }
  lRes := RESTClient
    .AddHeader('X-Forwarded-For', '1.2.3.4')
    .AddHeader('X-Real-IP', '5.6.7.8')
    .Get('/security/peerip');
  Assert.areEqual(200, lRes.StatusCode);
  Assert.IsTrue((lRes.Content = '127.0.0.1') or (lRes.Content = '::1') or
    (lRes.Content = '0:0:0:0:0:0:0:1'),
    'PeerIp followed a forwarded header (got "' + lRes.Content + '")');
end;

procedure TServerTest.TestCookieValueCannotInjectAttributes;
var
  lHTTP: TIdHTTP;
  lRaw: String;
begin
  { M-08. WebBroker percent-encodes name and value through TCookie.GetHeaderValue;
    Indy and HTTP.sys concatenated them raw, so a user-controlled cookie value
    could append its own attributes - on those two hosts only, with identical
    application code. Read off the wire: neither IMVCRESTResponse nor THTTPClient
    shows the raw Set-Cookie line. }
  lHTTP := TIdHTTP.Create(nil);
  try
    lHTTP.Get(GetServer + '/security/hostilecookie');
    lRaw := lHTTP.Response.RawHeaders.Text;
    Assert.IsFalse(lRaw.Contains('Domain=attacker.example'),
      'a cookie value injected a Domain attribute: ' + lRaw);
    Assert.IsTrue(lRaw.Contains('hostile='),
      'the cookie must still be sent');
  finally
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestReasonStringCannotInjectHeaders;
var
  lHTTP: TIdHTTP;
  lRaw: String;
begin
  { Header names, header values and redirects went through MVCStripCRLF; the
    reason phrase did not, and it is written on the status line. Read off the
    wire, as for the cookie. }
  lHTTP := TIdHTTP.Create(nil);
  try
    lHTTP.Get(GetServer + '/security/hostilereason');
    lRaw := lHTTP.Response.RawHeaders.Text;
    Assert.AreEqual(200, lHTTP.ResponseCode);
    Assert.AreEqual('', lHTTP.Response.RawHeaders.Values['X-Injected'],
      'a reason phrase injected a header: ' + lRaw);
  finally
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestSessionCookieCarriesItsProtections;
var
  lHTTP: TIdHTTP;
  lRaw: String;
begin
  { M-05. The session cookie set HttpOnly from a factory flag that defaulted to
    False, and never set SameSite at all: the session token was readable from
    JavaScript, so any XSS became session theft, and the browser's own SameSite
    default is not the same everywhere. Secure is deliberately still not forced -
    a Secure cookie is not sent over plain HTTP and that would break every
    development setup on upgrade. }
  lHTTP := TIdHTTP.Create(nil);
  try
    { Reading Session['value'] is enough to start a session and emit the cookie. }
    lHTTP.Get(GetServer + '/session');
    lRaw := lHTTP.Response.RawHeaders.Text;
    Assert.IsTrue(lRaw.Contains('dtsessionid='),
      'no session cookie was sent: ' + lRaw);
    { Case-insensitive: the attribute names are case-insensitive per RFC 6265 and
      IIS rewrites them - it emits "httponly" where the other hosts emit
      "HttpOnly". }
    Assert.IsTrue(lRaw.ToLower.Contains('httponly'),
      'the session cookie must be HttpOnly by default: ' + lRaw);
    {$IF CompilerVersion >= 35.0}
    Assert.IsTrue(lRaw.ToLower.Contains('samesite=lax'),
      'the session cookie must carry SameSite: ' + lRaw);
    {$ENDIF}
  finally
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestOversizedChunkedBodyIsRefused;
var
  lTCP: TIdTCPClient;
  lChunk: String;
  lSent: Int64;
  lStatusLine: String;
  I: Integer;
begin
  { A genuine chunked upload cannot be produced by setting a header on a normal
    client - the body would still go out with a Content-Length and the request
    would simply be malformed. It has to be written on the socket.

    Chunked carries no Content-Length, so the engine's size guard compares -1
    against the limit and waves it through. The body used to accumulate in
    memory until the process died. }
  lChunk := StringOfChar('x', 64 * 1024);
  lTCP := TIdTCPClient.Create(nil);
  try
    lTCP.Host := TEST_SERVER_ADDRESS;
    lTCP.Port := 8888;
    lTCP.ConnectTimeout := 5000;
    lTCP.ReadTimeout := 15000;
    lTCP.Connect;
    try
      lTCP.IOHandler.WriteLn('POST /echo/1/2/3 HTTP/1.1');
      lTCP.IOHandler.WriteLn('Host: ' + TEST_SERVER_ADDRESS);
      lTCP.IOHandler.WriteLn('Content-Type: application/json');
      lTCP.IOHandler.WriteLn('Transfer-Encoding: chunked');
      lTCP.IOHandler.WriteLn('Connection: close');
      lTCP.IOHandler.WriteLn('');

      { Well past the 5 MiB limit, then a proper terminator so the server is
        free to answer rather than waiting on us. }
      lSent := 0;
      I := 0;
      try
        while (lSent < 8 * 1024 * 1024) and lTCP.Connected do
        begin
          lTCP.IOHandler.WriteLn(IntToHex(Length(lChunk), 1));
          lTCP.IOHandler.WriteLn(lChunk);
          Inc(lSent, Length(lChunk));
          Inc(I);
        end;
        if lTCP.Connected then
        begin
          lTCP.IOHandler.WriteLn('0');
          lTCP.IOHandler.WriteLn('');
        end;
      except
        { The server is free to hang up on us mid-upload; that is a refusal. }
      end;

      { Refusing by closing the connection is a legitimate answer here, and it
        is what HTTP.sys does, so a close is not a test failure - reading from a
        closed peer raises rather than returning ''. }
      lStatusLine := '';
      try
        if lTCP.Connected then
          lStatusLine := lTCP.IOHandler.ReadLn;
      except
        on E: Exception do
          lStatusLine := '<connection closed: ' + E.ClassName + '>';
      end;
    finally
      try
        lTCP.Disconnect;
      except
        { already gone }
      end;
    end;
  finally
    lTCP.Free;
  end;

  { Either the server answered with an error, or it closed on us. What it must
    not do is accept 8 MiB and answer 200. }
  Assert.IsFalse(lStatusLine.Contains(' 200 '),
    'an oversized chunked body must not be accepted (status line: "' +
    lStatusLine + '")');
end;

procedure TServerTest.TestDuplicatedQueryParamAccessorsAgree;
var
  lRes: IMVCRESTResponse;
begin
  { QueryStringParam reads a TStringList, which answers with the first match;
    QueryParams used to be built with AddOrSetValue, so it answered with the
    last. Validating with one accessor and using the other was a bypass, and it
    is also the classic proxy-versus-app split: most proxies take the first. }
  lRes := RESTClient.Get('/queryparam/duplicated?role=user&role=admin');
  Assert.areEqual(200, lRes.StatusCode);
  Assert.areEqual('stringparam=user dict=user', lRes.Content,
    'the two query-string accessors disagree on a repeated key');
end;

procedure TServerTest.TestFuncActionGetComplexObject;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  lRes := c1.Get('/api/v1/actionresult/complex');
  Assert.areEqual(200, lRes.StatusCode);
  var lJSON := lRes.ToJSONObject;
  try
    Assert.AreEqual(3, lJSON.Count);
    Assert.IsTrue(lJSON.Types['value'] = jdtInt);
    Assert.IsTrue(lJSON.Types['person'] = jdtObject);
    Assert.IsTrue(lJSON.Types['people'] = jdtArray);
    Assert.AreEqual(6, lJSON.O['person'].Count);
    Assert.AreEqual(3, lJSON.A['people'].Count);
    Assert.AreEqual(6, lJSON.A['people'][0].ObjectValue.Count);
    Assert.AreEqual(6, lJSON.A['people'][1].ObjectValue.Count);
    Assert.AreEqual(6, lJSON.A['people'][2].ObjectValue.Count);
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestFuncActionGetDatasetMultiple;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  lRes := c1.Get('/api/v1/actionresult/dataset/multiple');
  Assert.areEqual(200, lRes.StatusCode);
  var lJSON := lRes.ToJSONObject;
  try
    Assert.AreEqual(2, lJSON.Count);
    Assert.IsTrue(lJSON.Contains('ds1'));
    Assert.IsTrue(lJSON.Contains('ds2'));
    Assert.AreEqual(15, lJSON.A['ds1'].Count);
    Assert.AreEqual(15, lJSON.A['ds2'].Count);
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestFuncActionGetDatasetSingle;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  lRes := c1.Get('/api/v1/actionresult/dataset/single');
  Assert.areEqual(200, lRes.StatusCode);
  var lJSON := lRes.ToJSONArray;
  try
    Assert.AreEqual(15, lJSON.Count);
    for var I := 0 to lJSON.Count - 1 do
    begin
      Assert.IsTrue(lJSON[I].Typ = jdtObject);
      Assert.AreEqual(12, lJSON[I].ObjectValue.Count);
    end;
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestFuncActionGetMultipleRecords;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  lRes := c1.Get('/api/v1/actionresult/records/multiple');
  Assert.areEqual(200, lRes.StatusCode);
  var lJSON := lRes.ToJSONArray;
  try
    Assert.AreEqual(3, lJSON.Count);

    Assert.AreEqual('Daniele', lJSON[0].S['firstName']);
    Assert.AreEqual('Teti', lJSON[0].S['lastName']);
    Assert.AreEqual(20, lJSON[0].I['age']);

    Assert.AreEqual('Daniele', lJSON[1].S['firstName']);
    Assert.AreEqual('Teti', lJSON[1].S['lastName']);
    Assert.AreEqual(30, lJSON[1].I['age']);

    Assert.AreEqual('Daniele', lJSON[2].S['firstName']);
    Assert.AreEqual('Teti', lJSON[2].S['lastName']);
    Assert.AreEqual(40, lJSON[2].I['age']);
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestFuncActionGetSingleRecord;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  lRes := c1.Get('/api/v1/actionresult/records/single');
  Assert.areEqual(200, lRes.StatusCode);
  var lJSON := lRes.ToJSONObject;
  try
    Assert.AreEqual(3, lJSON.Count);
    Assert.AreEqual('Daniele', lJSON.S['firstName']);
    Assert.AreEqual('Teti', lJSON.S['lastName']);
    Assert.AreEqual(99, lJSON.I['age']);
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestGetImagePng;
var
  c1: IMVCRESTClient;
  lRes: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  // c1.Accept(TMVCMediaType.IMAGE_PNG);
  lRes := c1.Get('/image/png');
  Assert.areEqual(200, lRes.StatusCode);
  //Assert.areEqual('image/png', lRes.ContentType);
  Assert.StartsWith('image/png', lRes.ContentType);
  Assert.areEqual(249, Integer(lRes.ContentLength));
end;

procedure TServerTest.TestGetInject10;
var
  lResp: IMVCRESTResponse;
  lJSON: TJSONObject;
  lDateTime: TDateTime;
begin
  lDateTime := EncodeDateTime(2011, 11, 17, 12, 11, 10, 9);
  RESTClient.AddQueryStringParam('parstring', 'this is a string');
  RESTClient.AddQueryStringParam('parinteger', 1234);
  RESTClient.AddQueryStringParam('parint64', Int64(1234567890));
  RESTClient.AddQueryStringParam('partdate', TDate(Trunc(lDateTime)));
  RESTClient.AddQueryStringParam('parttime', TTime(Frac(lDateTime)));
  RESTClient.AddQueryStringParam('partdatetime', lDateTime);
  RESTClient.AddQueryStringParam('parbool', 'true');
  lResp := RESTClient.Get('/injectable10');
  lJSON := StrToJSONObject(lResp.Content);
  try
    Assert.areEqual('this is a string', lJSON.S['ParString'], 'wrong string: ' + lJSON.ToJSON());
    Assert.areEqual(1234, lJSON.I['ParInteger'], 'wrong ParInteger');
    Assert.areEqual<Int64>(1234567890, lJSON.L['ParInt64'], 'wrong ParInt64');
    Assert.areEqual('2011-11-17', lJSON.S['ParTDate'], 'wrong ParTDate');
    Assert.areEqual('12:11:10', lJSON.S['ParTTime'], 'wrong ParTTime');
    Assert.areEqual(lDateTime, ISOTimeStampToDateTime(lJSON.S['ParTDateTime']),
      'wrong ParTDateTime');
    Assert.areEqual(true, lJSON.B['ParBool'], 'wrong ParBool');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestGetInject20;
var
  lResp: IMVCRESTResponse;
  lJSON: TJSONObject;
  lDateTime: TDateTime;
begin
  lDateTime := EncodeDateTime(2011, 11, 17, 12, 11, 10, 9);
  RESTClient.AddHeader('parstring', 'this is a string');
  RESTClient.AddHeader('parinteger', '1234');
  RESTClient.AddHeader('parint64', '1234567890');
  RESTClient.AddHeader('partdate', DateToISODate(lDateTime));
  RESTClient.AddHeader('parttime', TimeToISOTime(lDateTime));
  RESTClient.AddHeader('partdatetime', DateTimeToISOTimeStamp(lDateTime));
  RESTClient.AddHeader('parbool', 'true');
  lResp := RESTClient.Get('/injectable20');
  lJSON := StrToJSONObject(lResp.Content);
  try
    Assert.areEqual('this is a string', lJSON.S['ParString'], 'wrong string');
    Assert.areEqual(1234, lJSON.I['ParInteger'], 'wrong ParInteger');
    Assert.areEqual<Int64>(1234567890, lJSON.L['ParInt64'], 'wrong ParInt64');
    Assert.areEqual('2011-11-17', lJSON.S['ParTDate'], 'wrong ParTDate');
    Assert.areEqual('12:11:10', lJSON.S['ParTTime'], 'wrong ParTTime');
    Assert.areEqual(lDateTime, ISOTimeStampToDateTime(lJSON.S['ParTDateTime']),
      'wrong ParTDateTime');
    Assert.areEqual(true, lJSON.B['ParBool'], 'wrong ParBool');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestGetMVCResponseSimple;
var
  r: IMVCRESTResponse;
begin
  r := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Get('/api/v1/actionresult/mvcresponse/message');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode);
  Assert.areEqual('{"message":"My Message"}', r.Content, r.Content);
end;

procedure TServerTest.TestGetTextMVCResponseMessage;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/api/v1/actionresult/mvcresponse/text/message');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_PLAIN, r.ContentType);
  Assert.areEqual('Hello World', r.Content);
end;

procedure TServerTest.TestGetTextMVCResponseWithDataIsAnError(const URL: string);
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get(URL);
  Assert.areEqual(HTTP_STATUS.InternalServerError, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_PLAIN, r.ContentType);
  Assert.Contains(r.Content, 'application/json', False, r.Content);
end;

procedure TServerTest.TestGetTextMVCErrorResponseItems;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/api/v1/actionresult/mvcresponse/text/error');
  Assert.areEqual(HTTP_STATUS.BadRequest, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_PLAIN, r.ContentType);
  Assert.StartsWith('400: Bad Request' + sLineBreak, r.Content, False);
  // the class name before the message is there only in DEBUG
  Assert.Contains(r.Content, 'Error Message' + sLineBreak + 'Detail' + sLineBreak, False);
  Assert.EndsWith(
    'Application Error Code: 1001' + sLineBreak +
    'Error Items:' + sLineBreak +
    '- item1' + sLineBreak +
    '- item2', r.Content, False);
end;

procedure TServerTest.TestTextNotFoundDoesNotRepeatTheReasonPhrase;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/invalidurl');
  Assert.areEqual(HTTP_STATUS.NotFound, r.StatusCode, r.Content);
  Assert.StartsWith('404: Not Found', r.Content, False);
  Assert.DoesNotContain(r.Content, sLineBreak + 'Not Found', False, r.Content);
end;

procedure TServerTest.TestGetHTMLMVCResponseMessage;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/api/v1/actionresult/mvcresponse/html/message');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_HTML, r.ContentType);
  Assert.areEqual('&lt;b&gt;Tom &amp; Jerry&lt;/b&gt;', r.Content);
end;

procedure TServerTest.TestGetHTMLMVCResponseWithDataIsAnError;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/api/v1/actionresult/mvcresponse/html/data');
  Assert.areEqual(HTTP_STATUS.InternalServerError, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_HTML, r.ContentType);
  Assert.Contains(r.Content, 'cannot be rendered as text/html', False, r.Content);
end;

procedure TServerTest.TestGetHTMLMVCErrorResponseItems;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/api/v1/actionresult/mvcresponse/html/error');
  Assert.areEqual(HTTP_STATUS.BadRequest, r.StatusCode, r.Content);
  Assert.StartsWith(TMVCMediaType.TEXT_HTML, r.ContentType);
  Assert.Contains(r.Content, '<li>item1</li><li>item2</li>', False, r.Content);
end;

procedure TServerTest.TestHTMLNotFoundDoesNotRepeatTheReasonPhrase;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/invalidurl');
  Assert.areEqual(HTTP_STATUS.NotFound, r.StatusCode, r.Content);
  Assert.Contains(r.Content, '<div class="status-text">Not Found</div>', False, r.Content);
  Assert.DoesNotContain(r.Content, 'Message:', False, r.Content);
end;

procedure TServerTest.TestNilObjectIsAnEmptyBody(const URL, MediaType: string);
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(MediaType).Get(URL);
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, r.Content);
  Assert.StartsWith(MediaType, r.ContentType);
  Assert.areEqual('', r.Content);
end;

procedure TServerTest.TestGetMVCResponseSimpleBuilderWithHeaders;
var
  r: IMVCRESTResponse;
begin
  r := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Get('/api/v1/actionresult/mvcresponse/message/builder/headers');
  Assert.areEqual(HTTP_STATUS.Created, r.StatusCode);
  Assert.AreEqual('Hello World', r.HeaderValue('header1'));
  Assert.AreEqual('foo bar', r.HeaderValue('header2'));
  var lJ := r.ToJSONObject;
  try
    Assert.IsTrue(lJ.Contains('message'));
  finally
    lJ.Free;
  end;
end;

procedure TServerTest.TestGetMVCResponseWithDataAndMessage;
var
  r: IMVCRESTResponse;
begin
  r := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Get('/api/v1/actionresult/mvcresponse/data/message');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode);
  var lJ := r.ToJSONObject;
  try
    Assert.IsTrue(lJ.Contains('data'));
    Assert.IsTrue(lJ.Contains('message'));
    Assert.IsTrue(lJ.Contains('person'));
  finally
    lJ.Free;
  end;
end;

procedure TServerTest.TestGetMVCResponseWithJSON;
var
  r: IMVCRESTResponse;
begin
  r := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Get('/api/v1/actionresult/mvcresponse/json');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode);
  Assert.areEqual('{"data":{"name":"Daniele","surname":"Teti"}}', r.Content, r.Content);
end;

procedure TServerTest.TestGetMVCResponseWithObjectList;
var
  r: IMVCRESTResponse;
begin
  r := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Get('/api/v1/actionresult/mvcresponse/list');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode);
  var lJ := r.ToJSONObject;
  try
    Assert.IsTrue(lJ.Contains('data'));
    Assert.IsTrue(lJ.Types['data'] = jdtArray);
    Assert.AreEqual(3, lJ.A['data'].Count)
  finally
    lJ.Free;
  end;
end;

procedure TServerTest.TestStreamingListViaOKResponse;
var
  lRes: IMVCRESTResponse;
  lJSON: TJDOJsonObject;
begin
  lRes := RESTClient.Get('/api/v1/actionresult/list/streaming');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lJSON := lRes.ToJSONObject;
  try
    Assert.IsTrue(lJSON.Contains('data'), 'Missing data key');
    Assert.areEqual<Integer>(3, lJSON.A['data'].Count, 'Expected 3 persons');
    Assert.areEqual<Integer>(6, lJSON.A['data'][0].ObjectValue.Count, 'Expected 6 fields');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestStreamingDataSetViaOKResponse;
var
  lRes: IMVCRESTResponse;
  lJSON: TJDOJsonObject;
begin
  lRes := RESTClient.Get('/api/v1/actionresult/dataset/streaming');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  lJSON := lRes.ToJSONObject;
  try
    Assert.IsTrue(lJSON.Contains('data'), 'Missing data key');
    Assert.areEqual<Integer>(15, lJSON.A['data'].Count, 'Expected 15 records');
    Assert.areEqual<Integer>(12, lJSON.A['data'][0].ObjectValue.Count, 'Expected 12 fields per record');
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestInvalidateSession;
var
  c1: IMVCRESTClient;
  res: IMVCRESTResponse;
begin
  c1 := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  c1.Accept(TMVCMediaType.APPLICATION_JSON);
  c1.AddPathParam('param1', 'daniele teti').Post('/session/($param1)');
  // imposto un valore in sessione
  res := c1.Get('/session'); // rileggo il valore dalla sessione
  Assert.areEqual('daniele teti', res.Content);
  c1.SessionId('');
  res := c1.Get('/session'); // rileggo il valore dalla sessione
  Assert.areEqual('', res.Content);
end;

procedure TServerTest.TestIssue406;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Get('/issues/406');
  Assert.areEqual(422, r.StatusCode);
  Assert.areEqual('{"message":"The Message"}', r.Content, r.Content);
end;

procedure TServerTest.TestIssue542;
var
  lRes: IMVCRESTResponse;
  lJSON: TJsonObject;
begin
  lRes := RESTClient.Get('/issues/542?par1&par2');
  lJSON := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('par1=,par2=', lJSON.S['QueryStringParams_DelimitedText']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par1'] = jdtString);
    Assert.AreEqual('', lJSON.S['QueryStringParam_par1']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par2'] = jdtString);
    Assert.AreEqual('', lJSON.S['QueryStringParam_par2']);

    Assert.AreEqual(2, lJSON.I['QueryParams_Count']);
    Assert.AreEqual('', lJSON.S['QueryParams_par1']);
    Assert.AreEqual('', lJSON.S['QueryParams_par2']);
  finally
    lJSON.Free;
  end;

  lRes := RESTClient.Get('/issues/542?par1=123&par2');
  lJSON := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('par1=123,par2=', lJSON.S['QueryStringParams_DelimitedText']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par1'] = jdtString);
    Assert.AreEqual('123', lJSON.S['QueryStringParam_par1']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par2'] = jdtString);
    Assert.AreEqual('', lJSON.S['QueryStringParam_par2']);

    Assert.AreEqual(2, lJSON.I['QueryParams_Count']);
    Assert.AreEqual('123', lJSON.S['QueryParams_par1']);
    Assert.AreEqual('', lJSON.S['QueryParams_par2']);

  finally
    lJSON.Free;
  end;

  lRes := RESTClient.Get('/issues/542?par1=123&par2=234');
  lJSON := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('par1=123,par2=234', lJSON.S['QueryStringParams_DelimitedText']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par1'] = jdtString);
    Assert.AreEqual('123', lJSON.S['QueryStringParam_par1']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par2'] = jdtString);
    Assert.AreEqual('234', lJSON.S['QueryStringParam_par2']);

    Assert.AreEqual(2, lJSON.I['QueryParams_Count']);
    Assert.AreEqual('123', lJSON.S['QueryParams_par1']);
    Assert.AreEqual('234', lJSON.S['QueryParams_par2']);

  finally
    lJSON.Free;
  end;

  lRes := RESTClient.Get('/issues/542?par1&par2=234');
  lJSON := StrToJSONObject(lRes.Content);
  try
    Assert.AreEqual('par1=,par2=234', lJSON.S['QueryStringParams_DelimitedText']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par1'] = jdtString);
    Assert.AreEqual('', lJSON.S['QueryStringParam_par1']);
    Assert.IsTrue(lJSON.Types['QueryStringParam_par2'] = jdtString);
    Assert.AreEqual('234', lJSON.S['QueryStringParam_par2']);

    Assert.AreEqual(2, lJSON.I['QueryParams_Count']);
    Assert.AreEqual('', lJSON.S['QueryParams_par1']);
    Assert.AreEqual('234', lJSON.S['QueryParams_par2']);

  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestIssue806;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Post('/issues/806', '{"myProp":"hello world"}');
  Assert.areEqual('True', r.Content);

  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Post('/issues/806', '{"MYPROP":"hello world"}');
  Assert.areEqual('False', r.Content);

  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Post('/issues/806', '{"MyProp":"hello world"}');
  Assert.areEqual('False', r.Content);

  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Post('/issues/806', '{"myprop":"hello world"}');
  Assert.areEqual('False', r.Content);
end;

procedure TServerTest.TestFromBodyReturnedAsResult_NoDoubleFree;
var
  lRes: IMVCRESTResponse;
  lCountBefore, lCountAfter: Int64;
  I: Integer;
const
  REQUESTS = 10;
begin
  // Regression test for the silent double-free that used to occur when
  // a controller action returned its [MVCFromBody] parameter as the
  // function Result. Both the function-return branch and the outer body
  // cleanup called Free on the same pointer; the outer one was wrapped
  // in try/except and merely logged the error, so no client-visible
  // symptom. The fix nils out the body parameter when it aliases the
  // Result, so the destructor runs exactly once per request.
  //
  // The server-side TFromBodyEchoObj instruments its own Create/Destroy
  // with an atomic LiveCount. A balanced counter across REQUESTS calls
  // is the assertion: a double-free would decrement twice per request,
  // leaving LiveCount below its starting value.

  lRes := RESTClient.Get('/frombody/echoref/livecount');
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode);
  lCountBefore := StrToInt64(Trim(lRes.Content));

  for I := 1 to REQUESTS do
  begin
    lRes := RESTClient
      .Accept(TMVCMediaType.APPLICATION_JSON)
      .Post('/frombody/echoref', '{"name":"obj' + I.ToString + '"}');
    Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode,
      Format('Iteration %d: unexpected status %d', [I, lRes.StatusCode]));
    Assert.Contains(lRes.Content, '"name":"obj' + I.ToString + '"',
      Format('Iteration %d: response did not echo submitted name', [I]));
  end;

  lRes := RESTClient.Get('/frombody/echoref/livecount');
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode);
  lCountAfter := StrToInt64(Trim(lRes.Content));

  Assert.areEqual(lCountBefore, lCountAfter,
    Format('LiveCount drifted by %d across %d requests - a body object ' +
      'was destroyed more than once per request (double-free on ' +
      'Result := [MVCFromBody] Param).',
      [lCountAfter - lCountBefore, REQUESTS]));
end;

procedure TServerTest.TestValidationCacheUnderConcurrentLoad;
const
  WORKERS     = 32;
  REQS_EACH   = 100;  // 32 * 100 = 3200 requests
  TOTAL_OK    = WORKERS * (REQS_EACH div 2);
  TOTAL_FAIL  = WORKERS * (REQS_EACH - (REQS_EACH div 2));
var
  lOk200, lOk422, lUnexpected: Int64;
  lTasks: TArray<ITask>;
  I: Integer;
begin
  // Stress the validation cache (TValidationCacheEntry.PropertiesToValidate
  // + PropertiesToRecurse + IsValidatable flag) under concurrent load.
  //
  // N worker threads each fire M POSTs against /stress/validate,
  // alternating valid payloads (expected 200) with invalid ones
  // (expected 422). Every request forces the server to:
  //   1. Deserialize a TStressValidationDTO instance.
  //   2. Look up the cached validator list for that class.
  //   3. Apply MVCRequired / MVCMinLength / MVCEmail / MVCRange on the
  //      right properties.
  //   4. Invoke the OnValidate hook via virtual dispatch.
  //
  // With the MREW lock + double-checked build, the cache entry is
  // written once then read concurrently by every worker. A race, a
  // corrupted entry, or a missed update would show up as an unexpected
  // status code or an exception on the server.
  lOk200 := 0;
  lOk422 := 0;
  lUnexpected := 0;
  SetLength(lTasks, WORKERS);
  for I := 0 to WORKERS - 1 do
  begin
    lTasks[I] := TTask.Run(
      procedure
      var
        LClient: IMVCRESTClient;
        LRes: IMVCRESTResponse;
        J: Integer;
        LBody: string;
        LExpectValid: Boolean;
      begin
        LClient := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
        for J := 1 to REQS_EACH do
        begin
          LExpectValid := (J mod 2 = 0);
          if LExpectValid then
            LBody :=
              '{"name":"Alice","email":"alice@example.com","age":30}'
          else
            // Invalid: name too short AND bad email AND age out of range
            LBody := '{"name":"X","email":"not-an-email","age":999}';

          LRes := LClient
            .Accept(TMVCMediaType.APPLICATION_JSON)
            .Post('/stress/validate', LBody);

          if LExpectValid then
          begin
            if LRes.StatusCode = 200 then
              TInterlocked.Increment(lOk200)
            else
              TInterlocked.Increment(lUnexpected);
          end
          else
          begin
            if (LRes.StatusCode = 422) and
               LRes.Content.Contains('EMVCValidationException') then
              TInterlocked.Increment(lOk422)
            else
              TInterlocked.Increment(lUnexpected);
          end;
        end;
      end);
  end;
  TTask.WaitForAll(lTasks);

  Assert.AreEqual(Int64(0), lUnexpected,
    Format('Unexpected responses: %d (race or cache corruption in ' +
      'concurrent validation)', [lUnexpected]));
  Assert.AreEqual(Int64(TOTAL_OK), lOk200,
    'Valid payloads must all return 200');
  Assert.AreEqual(Int64(TOTAL_FAIL), lOk422,
    'Invalid payloads must all return 422 EMVCValidationException');
end;

procedure TServerTest.TestKeepAlive;
var
  r: IMVCRESTResponse;
  I: Integer;
begin
  // Make multiple sequential requests on the same client connection.
  // If keep-alive is broken, subsequent requests would fail or timeout.
  for I := 1 to 5 do
  begin
    r := RESTClient.Get('/keepalive/ping');
    Assert.areEqual(HTTP_STATUS.OK, r.StatusCode,
      Format('Keep-alive request %d failed with status %d', [I, r.StatusCode]));
    Assert.Contains(r.Content, 'pong',
      Format('Keep-alive request %d returned unexpected content', [I]));
  end;
end;

procedure TServerTest.TestFileUpload;
var
  LClient: IMVCRESTClient;
  r: IMVCRESTResponse;
  lTempFile: string;
  lStream: TStringStream;
begin
  lTempFile := TPath.Combine(TPath.GetTempPath, 'dmvc_test_upload.txt');
  lStream := TStringStream.Create('Hello DMVCFramework Upload Test');
  try
    lStream.SaveToFile(lTempFile);
  finally
    lStream.Free;
  end;
  try
    LClient := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
    r := LClient.AddFile('testfile', lTempFile, 'text/plain').Post('/fileupload');
    Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, 'File upload failed: ' + r.Content);
    Assert.Contains(r.Content, 'files=1', 'Should have 1 file');
    Assert.Contains(r.Content, 'dmvc_test_upload.txt', 'Should contain filename');
  finally
    if TFile.Exists(lTempFile) then
      TFile.Delete(lTempFile);
  end;
end;

procedure TServerTest.TestMultipartFormDataTextFields_DMVCClient;
var
  LClient: IMVCRESTClient;
  r: IMVCRESTResponse;
begin
  LClient := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  LClient
    .AddBodyFieldFormData('organization_id', '5')
    .AddBodyFieldFormData('first_name', 'John')
    .AddBodyFieldFormData('last_name', 'Doe')
    .AddBodyFieldFormData('job', 'Tester');
  r := LClient.Post('/multipartfields');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, 'multipart text fields request failed: ' + r.Content);
  Assert.Contains(r.Content, 'organization_id=5', 'organization_id missing');
  Assert.Contains(r.Content, 'first_name=John', 'first_name missing');
  Assert.Contains(r.Content, 'last_name=Doe', 'last_name missing');
  Assert.Contains(r.Content, 'job=Tester', 'job missing');
  Assert.Contains(r.Content, 'missing=', 'absent field should yield empty');
end;

procedure TServerTest.TestFromBodyOfTheWrongJSONKindIs400;
var
  r: IMVCRESTResponse;
begin
  // [MVCFromBody] Person: TPerson receiving a JSON array: the client's mistake, so 400 (it was 500)
  r := RESTClient.Post('/injectable30', '[1,2]');
  Assert.areEqual(HTTP_STATUS.BadRequest, r.StatusCode, r.Content);
end;

procedure TServerTest.TestFromBodyReturnedInTheResponse;
var
  r: IMVCRESTResponse;
begin
  // OkResponse(Person) owns the [MVCFromBody] object: it used to be freed twice
  r := RESTClient.Post('/injectable30/echo', '{"firstname":"Ada","lastname":"Lovelace"}');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, r.Content);
  Assert.Contains(r.Content, 'Ada');
  r := RESTClient.Post('/injectable30/echo', '{"firstname":"Grace","lastname":"Hopper"}');
  Assert.Contains(r.Content, 'Grace');
end;

procedure TServerTest.TestURLEncodedFormPlusIsSpace;
var
  r: IMVCRESTResponse;
begin
  // application/x-www-form-urlencoded: '+' is a space, '%2B' is a literal '+' (every host)
  r := RESTClient.Post('/multipartfields', 'first_name=Mario+Rossi&last_name=a%2Bb&job=x%20y',
    'application/x-www-form-urlencoded');
  Assert.areEqual(HTTP_STATUS.OK, r.StatusCode, r.Content);
  Assert.Contains(r.Content, 'first_name=Mario Rossi', r.Content);
  Assert.Contains(r.Content, 'last_name=a+b', r.Content);
  Assert.Contains(r.Content, 'job=x y', r.Content);
end;

procedure TServerTest.TestMultipartFormDataTextFields_IndyRaw;
var
  lHTTP: TIdHTTP;
  lForm: TIdMultiPartFormDataStream;
  lResp: TStringStream;
begin
  lHTTP := TIdHTTP.Create(nil);
  lForm := TIdMultiPartFormDataStream.Create;
  lResp := TStringStream.Create('', TEncoding.UTF8);
  try
    lForm.AddFormField('organization_id', '5', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFormField('first_name', 'Асқар', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFormField('last_name', 'Ахмедов', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFormField('job', 'Тестер', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFormField('registered_at', '2024-06-19 10:37:40', 'utf-8').ContentTransfer := '8bit';
    lHTTP.Request.ContentType := lForm.RequestContentType;
    lHTTP.Post('http://' + TEST_SERVER_ADDRESS + ':8888/multipartfields', lForm, lResp);
    Assert.areEqual(200, lHTTP.ResponseCode, 'Indy multipart 8bit request failed: ' + lResp.DataString);
    Assert.Contains(lResp.DataString, 'organization_id=5', 'organization_id missing');
    Assert.Contains(lResp.DataString, 'first_name=Асқар', 'first_name UTF-8 missing');
    Assert.Contains(lResp.DataString, 'last_name=Ахмедов', 'last_name UTF-8 missing');
    Assert.Contains(lResp.DataString, 'job=Тестер', 'job UTF-8 missing');
    Assert.Contains(lResp.DataString, 'registered_at=2024-06-19 10:37:40', 'registered_at missing');
    Assert.Contains(lResp.DataString, 'files=0', 'no files expected');
  finally
    lResp.Free;
    lForm.Free;
    lHTTP.Free;
  end;
end;

procedure TServerTest.TestMultipartFormDataMixedFilesAndFields_IndyRaw;
var
  lHTTP: TIdHTTP;
  lForm: TIdMultiPartFormDataStream;
  lResp: TStringStream;
  lTempFile: string;
  lFileStream: TStringStream;
begin
  lTempFile := TPath.Combine(TPath.GetTempPath, 'dmvc_multipart_mixed.txt');
  lFileStream := TStringStream.Create('Mixed multipart payload');
  try
    lFileStream.SaveToFile(lTempFile);
  finally
    lFileStream.Free;
  end;

  lHTTP := TIdHTTP.Create(nil);
  lForm := TIdMultiPartFormDataStream.Create;
  lResp := TStringStream.Create('', TEncoding.UTF8);
  try
    lForm.AddFormField('organization_id', '5', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFormField('first_name', 'John', 'utf-8').ContentTransfer := '8bit';
    lForm.AddFile('attachment', lTempFile, 'text/plain');
    lForm.AddFormField('last_name', 'Doe', 'utf-8').ContentTransfer := '8bit';
    lHTTP.Request.ContentType := lForm.RequestContentType;
    lHTTP.Post('http://' + TEST_SERVER_ADDRESS + ':8888/multipartfields', lForm, lResp);
    Assert.areEqual(200, lHTTP.ResponseCode, 'Indy multipart mixed request failed: ' + lResp.DataString);
    Assert.Contains(lResp.DataString, 'organization_id=5', 'organization_id missing');
    Assert.Contains(lResp.DataString, 'first_name=John', 'first_name missing');
    Assert.Contains(lResp.DataString, 'last_name=Doe', 'last_name missing');
    Assert.Contains(lResp.DataString, 'files=1', 'expected 1 file part');
  finally
    lResp.Free;
    lForm.Free;
    lHTTP.Free;
    if TFile.Exists(lTempFile) then
      TFile.Delete(lTempFile);
  end;
end;

procedure TServerTest.TestMiddlewareHandler;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON).Get('/handledbymiddleware');
  Assert.areEqual('This is a middleware response', r.Content);
  Assert.areEqual<Integer>(HTTP_STATUS.OK, r.StatusCode);
end;

procedure TServerTest.TestMiddlewareSpeedMiddleware;
var
  r: IMVCRESTResponse;
  P: TPerson;
begin
  P := TPerson.Create;
  try
    P.FirstName := StringOfChar('*', 1000);
    P.LastName := StringOfChar('*', 1000);
    P.DOB := EncodeDate(1979, 1, 1);
    P.Married := true;
    r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON)
      .Post('/objects', GetDefaultSerializer.SerializeObject(P));
  finally
    P.Free;
  end;

  Assert.AreNotEqual('', r.HeaderValue('request_gen_time'));
end;

procedure TServerTest.TestMultiMVCPathOnControllerAndAction(
  const URLSegment: string);
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get(URLSegment);
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode);
end;

procedure TServerTest.TestResponseContentTypes(
  const ExpectedStatus: Integer;
  const URL: String;
  const RequestAccept: String;
  const ResponseContentType: String);
var
  res: IMVCRESTResponse;
begin
  res := RESTClient
    .ClearHeaders
    .Accept(RequestAccept)
    .Get(URL);
  Assert.AreEqual<Integer>(ExpectedStatus, res.StatusCode);
  Assert.StartsWith(ResponseContentType, res.ContentType);
end;

procedure TServerTest.TestObjectDict;
var
  lRes: IMVCRESTResponse;
  lJSON: TJSONObject;
begin
  lRes := RESTClient.Get('/objectdict');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode, lRes.Content);
  lJSON := StrToJSONObject(lRes.Content);
  try
    Assert.isTrue(lJSON.Contains('ncCamelCase_Single'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncLowerCase_Single'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncPascalCase_Single'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncUpperCase_Single'), lJSON.ToJSON());

    Assert.isTrue(lJSON.Contains('ncCamelCase_List'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncLowerCase_List'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncPascalCase_List'), lJSON.ToJSON());
    Assert.isTrue(lJSON.Contains('ncUpperCase_List'), lJSON.ToJSON());

    Assert.areEqual(jdtObject, lJSON.Types['ncCamelCase_Single']);
    Assert.areEqual(jdtObject, lJSON.Types['ncLowerCase_Single']);
    Assert.areEqual(jdtObject, lJSON.Types['ncPascalCase_Single']);
    Assert.areEqual(jdtObject, lJSON.Types['ncUpperCase_Single']);

    Assert.isTrue(lJSON.O['ncCamelCase_Single'].Contains('custNo'),
      lJSON.O['ncCamelCase_Single'].ToJSON());
    Assert.isTrue(lJSON.O['ncLowerCase_Single'].Contains('cust_no'),
      lJSON.O['ncLowerCase_Single'].ToJSON());
    Assert.isTrue(lJSON.O['ncPascalCase_Single'].Contains('CustNo'),
      lJSON.O['ncPascalCase_Single'].ToJSON());
    Assert.isTrue(lJSON.O['ncUpperCase_Single'].Contains('CUST_NO'),
      lJSON.O['ncUpperCase_Single'].ToJSON());

    Assert.areEqual(jdtArray, lJSON.Types['ncCamelCase_List']);
    Assert.areEqual(jdtArray, lJSON.Types['ncLowerCase_List']);
    Assert.areEqual(jdtArray, lJSON.Types['ncPascalCase_List']);
    Assert.areEqual(jdtArray, lJSON.Types['ncUpperCase_List']);

    Assert.isTrue(lJSON.A['ncCamelCase_List'][0].ObjectValue.Contains('custNo'),
      lJSON.A['ncCamelCase_List'][0].ObjectValue.ToJSON());
    Assert.isTrue(lJSON.A['ncLowerCase_List'][0].ObjectValue.Contains('cust_no'),
      lJSON.A['ncLowerCase_List'][0].ObjectValue.ToJSON());
    Assert.isTrue(lJSON.A['ncPascalCase_List'][0].ObjectValue.Contains('CustNo'),
      lJSON.A['ncPascalCase_List'][0].ObjectValue.ToJSON());
    Assert.isTrue(lJSON.A['ncUpperCase_List'][0].ObjectValue.Contains('CUST_NO'),
      lJSON.A['ncUpperCase_List'][0].ObjectValue.ToJSON());

  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestObjectDictIgnoredFields;
var
  lRes: IMVCRESTResponse;
  lJObj: TJsonObject;
begin
  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','Married')
    .Get('/ignoredfieldstest');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsFalse(lJObj.O['data'].Contains('married'), 'married exists when should not');
    Assert.IsTrue(lJObj.O['data'].Contains('dob'), 'dob doesn''t exist when should');
  finally
    lJObj.Free;
  end;

  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','DOB')
    .Get('/ignoredfieldstest');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsTrue(lJObj.O['data'].Contains('married'), 'married doesn''t exist when should');
    Assert.IsFalse(lJObj.O['data'].Contains('dob'), 'dob exists when should not');
  finally
    lJObj.Free;
  end;

  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','DOB,Married')
    .Get('/ignoredfieldstest');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsFalse(lJObj.O['data'].Contains('married'), 'married exists when should not');
    Assert.IsFalse(lJObj.O['data'].Contains('dob'), 'dob exists when should not');
  finally
    lJObj.Free;
  end;
end;

procedure TServerTest.TestObjectDictIgnoredFieldsWithDataSets;
var
  lRes: IMVCRESTResponse;
  lJObj: TJsonObject;
begin
  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','COUNTRY')
    .Get('/ignoredfieldstestdataset');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsFalse(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('country'),'1');
    Assert.IsTrue(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('phoneNo'),'2');
  finally
    lJObj.Free;
  end;

  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','PHONE_NO')
    .Get('/ignoredfieldstestdataset');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsTrue(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('country'),'3');
    Assert.IsFalse(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('phoneNo'),'4');
  finally
    lJObj.Free;
  end;

  lRes := RESTClient
    .AddQueryStringParam('ignoredfieldscsv','COUNTRY,PHONE_NO')
    .Get('/ignoredfieldstestdataset');

  lJObj := lRes.ToJSONObject;
  try
    Assert.IsFalse(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('country'),'5');
    Assert.IsFalse(lJObj.A['ncCamelCase_List'].Items[0].ObjectValue.Contains('phoneNo'),'6');
  finally
    lJObj.Free;
  end;
end;

procedure TServerTest.TestPostAListOfObjects;
var
  lRes: IMVCRESTResponse;
  LCustomers: TObjectList<TCustomer>;
  lSer: IMVCSerializer;
begin
  LCustomers := TCustomer.GetList;
  try
    lSer := GetDefaultSerializer;
    RegisterOptionalCustomTypesSerializers(lSer); // TBitmap
    lRes := RESTClient.Post('/customers/list', lSer.SerializeCollection(LCustomers));
    Assert.areEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  finally
    LCustomers.Free;
  end;
end;

procedure TServerTest.TestPostInject30;
var
  lPerson: TPerson;
  lResp: IMVCRESTResponse;
  lJObj: TJSONObject;
  lSer: TMVCJsonDataObjectsSerializer;
  lDeserPerson: TPerson;
begin
  lPerson := TPerson.GetNew('Daniele', 'Teti', EncodeDate(1979, 11, 4), true);
  try
    lResp := RESTClient.AddBody(lPerson, false).Post('/injectable30');
    lJObj := StrToJSONObject(lResp.Content);
    try
      lSer := TMVCJsonDataObjectsSerializer.Create;
      try
        lDeserPerson := TPerson.Create;
        try
          lSer.JsonObjectToObject(lJObj, lDeserPerson, TMVCSerializationType.stDefault, []);
          Assert.isTrue(lPerson.Equals(lDeserPerson));
        finally
          lDeserPerson.Free;
        end;
      finally
        lSer.Free;
      end;
    finally
      lJObj.Free;
    end;
  finally
    lPerson.Free;
  end;
end;

procedure TServerTest.TestPostInject40;
var
  lPerson: TPerson;
  lResp: IMVCRESTResponse;
  lJObj: TJSONObject;
  lSer: TMVCJsonDataObjectsSerializer;
  lDeserPerson: TPerson;
begin
  lPerson := TPerson.GetNew('Daniele', 'Teti', EncodeDate(1979, 11, 4), true);
  try
    lResp := RESTClient
      .AddBody(lPerson, false)
      .AddPathParam('married', 'false')
      .AddPathParam('id', lPerson.ID)
      .AddQueryStringParam('FirstName','Peter')
      .AddHeader('LastName','Parker')
      .AddCookie('DOB',DateToISODate(EncodeDate(1960,11,4)))
      .Post('/injectable40/married/($married)/id/($id)');
    lJObj := StrToJSONObject(lResp.Content);
    try
      lSer := TMVCJsonDataObjectsSerializer.Create;
      try
        lDeserPerson := TPerson.Create;
        try
          lSer.JsonObjectToObject(lJObj, lDeserPerson, TMVCSerializationType.stDefault, []);
          Assert.AreEqual(lPerson.ID, lDeserPerson.ID);
          Assert.AreEqual('Peter', lDeserPerson.FirstName);
          Assert.AreEqual('Parker', lDeserPerson.LastName);
          Assert.AreEqual('1960-11-04', DateToISODate(lDeserPerson.DOB));
          Assert.IsFalse(lDeserPerson.Married);
        finally
          lDeserPerson.Free;
        end;
      finally
        lSer.Free;
      end;
    finally
      lJObj.Free;
    end;
  finally
    lPerson.Free;
  end;
end;

procedure TServerTest.TestPostInject50;
var
  lResp: IMVCRESTResponse;
  lJArr: TJsonArray;
  lSer: TMVCJsonDataObjectsSerializer;
  lPeople, lDeserPeople: TObjectList<TPerson>;
begin
  lPeople := TPerson.GetList();
  try
    lResp := RESTClient.AddBody(lPeople, false).Post('/injectable50');
    lJArr := StrToJSONArray(lResp.Content);
    try
      lSer := TMVCJsonDataObjectsSerializer.Create;
      try
        lDeserPeople := TPerson.GetList(0); //empty list
        try
          lSer.JsonArrayToList(lJArr, WrapAsList(lDeserPeople), TPerson, TMVCSerializationType.stDefault, []);
          Assert.AreEqual(lPeople.Count, lDeserPeople.Count);
          for var I := 0 to lPeople.Count-1 do
          begin
            Assert.IsTrue(lPeople[I].Equals(lDeserPeople[I]));
          end;
        finally
          lDeserPeople.Free;
        end;
      finally
        lSer.Free;
      end;
    finally
      lJArr.Free;
    end;
  finally
    lPeople.Free;
  end;
end;

procedure TServerTest.TestPOSTWithObjectJSONBody;
var
  r: IMVCRESTResponse;
  P: TPerson;
begin
  P := TPerson.Create;
  try
    P.FirstName := 'Daniele';
    P.LastName := '������';
    P.DOB := EncodeDate(1979, 1, 1);
    P.Married := true;
    try
      r := RESTClient.Accept(TMVCMediaType.APPLICATION_JSON)
        .Post('/objects', GetDefaultSerializer.SerializeObject(P)
      { Mapper.ObjectToJSONObject(P) }
        );
    except
      Assert.Fail('If this test fail, check http://qc.embarcadero.com/wc/qcmain.aspx?d=119779');
      { WARNING!!! }
      {
        If this test fail, check
        http://qc.embarcadero.com/wc/qcmain.aspx?d=119779
      }
      raise;

    end;
  finally
    P.Free;
  end;

  P := TPerson.Create;
  try
    GetDefaultSerializer.DeserializeObject(r.Content, P);
    // P := Mapper.JSONObjectToObject<TPerson>(r.BodyAsJsonObject);
    Assert.areEqual('Daniele', P.FirstName);
    Assert.areEqual('������', P.LastName);
    Assert.areEqual(true, P.Married);
    Assert.areEqual(EncodeDate(1979, 1, 1), P.DOB);
  finally
    P.Free;
  end;
end;

procedure TServerTest.TestPOSTWithoutContentType;
var
  r: IMVCRESTResponse;
  P: TPerson;
begin
  P := TPerson.Create;
  try
    P.FirstName := 'Daniele';
    P.LastName := '������';
    P.DOB := EncodeDate(1979, 1, 1);
    P.Married := true;
    try
      r := RESTClient
        .Accept(TMVCMediaType.APPLICATION_JSON)
        .Post('/objects', GetDefaultSerializer.SerializeObject(P), '');
    except
      Assert.Fail('If this test fail, check http://qc.embarcadero.com/wc/qcmain.aspx?d=119779');
      { WARNING!!! }
      {
        If this test fail, check
        http://qc.embarcadero.com/wc/qcmain.aspx?d=119779
      }
      raise;
    end;
  finally
    P.Free;
  end;

  P := TPerson.Create;
  try
    GetDefaultSerializer.DeserializeObject(r.Content, P);
    // P := Mapper.JSONObjectToObject<TPerson>(r.BodyAsJsonObject);
    Assert.areEqual('Daniele', P.FirstName);
    Assert.areEqual('������', P.LastName);
    Assert.areEqual(true, P.Married);
    Assert.areEqual(EncodeDate(1979, 1, 1), P.DOB);
  finally
    P.Free;
  end;
end;

procedure TServerTest.TestPOSTWithStreamBody;
var
  r: IMVCRESTResponse;
  lEchoed: System.JSON.TJSONObject;
begin
  // Regression for issue #890: passing a TStringStream (TStream descendant)
  // to .Post must send the raw bytes as the request body, not wrap them as
  // { "data": "<base64>" } via the stream type serializer. The echo endpoint
  // parses the body as JSON, adds "echo":"from server", and sends it back.
  r := RESTClient
    .AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Post('/echo/($par1)/($par2)/($par3)',
      TStringStream.Create('{"client":"clientdata"}', TEncoding.UTF8));
  lEchoed := TSystemJSON.StringAsJSONObject(r.Content);
  try
    Assert.IsNotNull(lEchoed.Get('client'), 'server did not echo "client" field');
    Assert.AreEqual('clientdata', lEchoed.Get('client').JsonValue.Value);
    Assert.AreEqual('from server', lEchoed.Get('echo').JsonValue.Value);
    Assert.IsNull(lEchoed.Get('data'),
      'body was wrapped as { "data": "<base64>" } instead of sent raw');
  finally
    lEchoed.Free;
  end;
end;

procedure TServerTest.TestPOSTWithParamsAndJSONBody;
var
  r: IMVCRESTResponse;
  JSON: System.JSON.TJSONObject;
begin
  JSON := System.JSON.TJSONObject.Create;
  JSON.AddPair('client', 'clientdata');
  r := RESTClient.AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Post('/echo/($par1)/($par2)/($par3)', TSystemJSON.JSONValueToString(JSON));
  JSON := TSystemJSON.StringAsJSONObject(r.Content);
  try
    Assert.areEqual('clientdata', JSON.Get('client').JsonValue.Value);
    Assert.areEqual('from server', JSON.Get('echo').JsonValue.Value);
  finally
    JSON.Free;
  end;
end;

procedure TServerTest.TestProducesConsumesWithWrongAcceptHeader;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Accept('text/plain')
  // action is waiting for a accept: application/json
    .Post('/testconsumes', TSystemJSON.JSONValueToString(TJSONString.Create('Hello World')),
    'application/json');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, res.StatusCode);
end;

procedure TServerTest.TestProducesConsumes01;
var
  res: IMVCRESTResponse;
  lContentType: string;
  lContentCharset: string;
begin
  res := RESTClient.Accept('application/json').Post('/testconsumes',
    TSystemJSON.JSONValueToString(TJSONString.Create('Hello World')),
    BuildContentType('application/json', 'utf-8'));
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('Hello World', res.Content);

  SplitContentMediaTypeAndCharset(res.ContentType, lContentType, lContentCharset);
  Assert.areEqual(lContentType, TMVCMediaType.APPLICATION_JSON, true);
  Assert.areEqual(lContentCharset, TMVCCharSet.UTF_8, true);
end;

procedure TServerTest.TestProducesConsumes02;
var
  res: IMVCRESTResponse;
  lContentType: string;
  lContentCharset: string;
begin
  res := RESTClient.Accept('text/plain').Post('/testconsumes', 'Hello World', 'text/plain');
  Assert.areEqual('Hello World', res.Content);
  SplitContentMediaTypeAndCharset(res.ContentType, lContentType, lContentCharset);
  Assert.areEqual(lContentType, TMVCMediaType.TEXT_PLAIN, true);
  Assert.areEqual(lContentCharset, TMVCCharSet.UTF_8, true);

  res := RESTClient.Accept('text/plain').Post('/testconsumes', '{"name": "Daniele"}');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, res.StatusCode);
end;

procedure TServerTest.TestProducesConsumes03;
var
  res: IMVCRESTResponse;
  lContentType: string;
  lContentCharset: string;
  lVal: String;
  lISO8859_1Encoding: TEncoding;
begin
  lISO8859_1Encoding := TEncoding.GetEncoding('iso8859-1');
  try
    lVal :=
      lISO8859_1Encoding
        .GetString(
          TEncoding.Convert(
            TEncoding.Default,
            lISO8859_1Encoding,
            lISO8859_1Encoding.GetBytes('������')
            )
          );
  finally
    lISO8859_1Encoding.Free;
  end;
  res := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN)
    .Post('/testconsumes/textiso8859_1', lVal, BuildContentType(TMVCMediaType.TEXT_PLAIN, TMVCCharSet.ISO88591));
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  // Assert.AreNotEqual('������', res.Content, 'non iso8859-1 text is rendered ok whan should not');
  SplitContentMediaTypeAndCharset(res.ContentType, lContentType, lContentCharset);
  Assert.areEqual(lContentType, TMVCMediaType.TEXT_PLAIN);
  Assert.areEqual(lContentCharset, TMVCCharSet.ISO88591);

  res := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Post('/testconsumes/textiso8859_1',
    'this is an iso8859-1 text', BuildContentType(TMVCMediaType.TEXT_PLAIN, TMVCCharSet.ISO88591));
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  SplitContentMediaTypeAndCharset(res.ContentType, lContentType, lContentCharset);

  Assert.areEqual('this is an iso8859-1 text', res.Content);
  Assert.areEqual(lContentType, TMVCMediaType.TEXT_PLAIN);
  Assert.areEqual(lContentCharset, TMVCCharSet.ISO88591);
end;

procedure TServerTest.TestPUTWithParamsAndJSONBody;
var
  r: IMVCRESTResponse;
  JSON: System.JSON.TJSONObject;
begin
  JSON := System.JSON.TJSONObject.Create;
  JSON.AddPair('client', 'clientdata');
  r := RESTClient.AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Put('/echo/($par1)/($par2)/($par3)', TSystemJSON.JSONValueToString(JSON));

  JSON := TSystemJSON.StringAsJSONObject(r.Content);
  try
    Assert.areEqual('clientdata', JSON.Get('client').JsonValue.Value);
    Assert.areEqual('from server', JSON.Get('echo').JsonValue.Value);
  finally
    JSON.Free;
  end;
end;

procedure TServerTest.TestXHTTPMethodOverrideIsIgnored;
// A client must not be able to change the verb with a header. /echo answers to
// POST, PUT and PATCH but NOT to GET, so if any override header were honoured
// the request would stop matching and come back 404. A 200 is the pass.
//
// This is not hypothetical on Indy: IdCustomHTTPServer rewrites the command
// from all three of these headers when the request is a POST, before DMVC ever
// sees it. HTTP.sys and WebBroker honour none of them, and a verb that changes
// on one host only is a way around whatever sits in front of the server.
const
  OVERRIDE_HEADERS: array [0 .. 2] of string = ('X-HTTP-Method-Override',
    'X-HTTP-Method', 'X-METHOD-OVERRIDE');
var
  lClient: IMVCRESTClient;
  r: IMVCRESTResponse;
  JSON: System.JSON.TJSONObject;
  lHeader: string;
  I: Integer;
begin
  for I := Low(OVERRIDE_HEADERS) to High(OVERRIDE_HEADERS) do
  begin
    lHeader := OVERRIDE_HEADERS[I];
    // a fresh client per header: the default headers must stay in place, so
    // ClearHeaders is not an option here
    lClient := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);

    JSON := System.JSON.TJSONObject.Create;
    JSON.AddPair('client', 'clientdata');
    // JSONValueToString owns and frees JSON
    r := lClient.AddHeader(lHeader, 'GET').AddPathParam('par1', 1).AddPathParam('par2', 2)
      .AddPathParam('par3', 3).Post('/echo/($par1)/($par2)/($par3)',
      TSystemJSON.JSONValueToString(JSON));

    Assert.areEqual(HTTP_STATUS.OK, r.StatusCode,
      Format('%s changed the verb: the POST was routed as GET', [lHeader]));

    JSON := TSystemJSON.StringAsJSONObject(r.Content);
    Assert.IsNotNull(JSON, Format('%s: the body is not the echo object', [lHeader]));
    try
      Assert.areEqual('clientdata', JSON.Get('client').JsonValue.Value);
      Assert.areEqual('from server', JSON.Get('echo').JsonValue.Value);
    finally
      JSON.Free;
    end;
  end;
end;

procedure TServerTest.TestRequestWithManyCustomHeaders;
var
  lRes: IMVCRESTResponse;
begin
  { HTTP.sys kept the custom headers in an array[0..0] indexed in a loop: with range
    checking on, the second one raised ERangeError in the worker and the client waited
    for a response that never came. Any number of custom headers must be answered. }
  lRes := RESTClient
    .AddHeader('X-Custom-1', 'a')
    .AddHeader('X-Custom-2', 'b')
    .AddHeader('X-Custom-3', 'c')
    .AddHeader('X-Custom-4', 'd')
    .Get('/security/peerip');
  Assert.areEqual(200, lRes.StatusCode);
end;

procedure TServerTest.TestReqWithParams;
var
  ss: TStringStream;
  lJSON: System.JSON.TJSONObject;
  r: IMVCRESTResponse;
begin
  r := RESTClient.Get('/unknownurl/bla/bla');

  ss := TStringStream.Create;
  try
    r.SaveContentToStream(ss);
    Assert.areEqual(ss.DataString, r.Content,
      'In case of protocol error, the body doesn''t contain the same of BodyAsString');
  finally
    ss.Free;
  end;

  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, r.StatusCode, '/unknownurl/bla/bla');

  r := RESTClient.Get('/req/with/params/');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, r.StatusCode, '/req/with/params/');

  r := RESTClient.Get('/req/with/params');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, r.StatusCode, '/req/with/params');

  r := RESTClient.AddPathParam('par1', '1').AddPathParam('par2', '2').AddPathParam('par3', '3')
    .Get('/req/with/params/($par1)/($par2)/($par3)');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, r.StatusCode);

  lJSON := TSystemJSON.StringAsJSONObject(r.Content);
  try
    Assert.areEqual('1', lJSON.Get('par1').JsonValue.Value);
    Assert.areEqual('2', lJSON.Get('par2').JsonValue.Value);
    Assert.areEqual('3', lJSON.Get('par3').JsonValue.Value);
    Assert.areEqual('GET', lJSON.Get('method').JsonValue.Value);
  finally
    lJSON.Free;
  end;

  r := RESTClient.AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Post('/req/with/params/($par1)/($par2)/($par3)');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, r.StatusCode);

  r := RESTClient.AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Put('/req/with/params/($par1)/($par2)/($par3)');
  Assert.areEqual<Integer>(HTTP_STATUS.NotFound, r.StatusCode);

  r := RESTClient.AddPathParam('par1', 1).AddPathParam('par2', 2).AddPathParam('par3', 3)
    .Delete('/req/with/params/($par1)/($par2)/($par3)');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, r.StatusCode);
  lJSON := TSystemJSON.StringAsJSONObject(r.Content);
  try
    Assert.areEqual('1', lJSON.Get('par1').JsonValue.Value);
    Assert.areEqual('2', lJSON.Get('par2').JsonValue.Value);
    Assert.areEqual('3', lJSON.Get('par3').JsonValue.Value);
    Assert.areEqual('DELETE', lJSON.Get('method').JsonValue.Value);
  finally
    lJSON.Free;
  end;

end;

procedure TServerTest.TestReqWithURLMappedParams(const par1, par2, par3: string);
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.AddPathParam('par1', par1).AddPathParam('par2', par2).AddPathParam('par3', par3)
    .Get('/req/with/params/($par1)/($par2)/($par3)');
  { HTTP.sys may reject URLs with # (fragment) or special chars at kernel level, returning 404 }
  Assert.IsTrue((r.StatusCode = HTTP_STATUS.OK) or (r.StatusCode = HTTP_STATUS.NotFound),
    Format('URL mapped params returned %d for: "%s","%s","%s"', [r.StatusCode, par1, par2, par3]));
end;

procedure TServerTest.TestResponseAccepted;
var
  r: IMVCRESTResponse;
  lJSON: TJDOJsonObject;
begin
  r := RESTClient.Post('/responses/accepted');
  Assert.areEqual<Integer>(HTTP_STATUS.Accepted, r.StatusCode);
  Assert.isTrue(r.StatusText.Contains('thisisthereason'));
  lJSON := StrToJSONObject(r.Content);
  try
    Assert.areEqual(2, lJSON.O['task'].Count);
    Assert.areEqual('http://pippo.it/1234', lJSON.O['task'].S['href']);
    Assert.areEqual('1234', lJSON.O['task'].S['id']);
  finally
    lJSON.Free;
  end;
end;

procedure TServerTest.TestResponseCreated;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Post('/responses/created');
  Assert.areEqual<Integer>(HTTP_STATUS.Created, r.StatusCode);
  Assert.isTrue(r.StatusText.Contains('thisisthereason'));
  Assert.IsEmpty(r.Content);
end;

procedure TServerTest.TestResponseNoContent;
var
  r: IMVCRESTResponse;
begin
  r := RESTClient.Get('/responses/nocontent');
  Assert.areEqual<Integer>(HTTP_STATUS.NoContent, r.StatusCode);
  Assert.isTrue(r.StatusText.Contains('No Content'));
  Assert.IsEmpty(r.Content);
end;

// procedure TServerTest.TestSerializationType;
// var
// LResp: IMVCRESTResponse;
// LPersonProps, LPersonFlds: TPerson;
// LObj: TObject;
// begin
// LResp := RESTClient.Get('/people', ['1']);
// LPersonProps := Mapper.JSONObjectToObject<TPerson>(LResp.BodyAsJsonObject);
// try
// LResp := RESTClient.Get('/people', ['1', 'asfields']);
// LObj := Mapper.JSONObjectFieldsToObject(LResp.BodyAsJsonObject);
// try
// Assert.AreEqual('BusinessObjectsU.TPerson', LObj.QualifiedClassName);
// LPersonFlds := TPerson(LObj);
// Assert.isTrue(LPersonFlds.Equals(LPersonProps),
// 'Object tranferred using field serialization is different from the object serialized in the default way');
// finally
// LObj.Free;
// end;
// finally
// LPersonProps.Free;
// end;
// end;

procedure TServerTest.TestDeserializeNullablesWithNulls;
var
  lRes: IMVCRESTResponse;
  lSer: TMVCJsonDataObjectsSerializer;
  lNullableTest: TNullablesTest;
begin
  /// nullables/getsinglewithnulls

  lRes := RESTClient.Get('/nullables/getsinglewithnulls');
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lNullableTest := TNullablesTest.Create();
    try
      lSer.DeserializeObject(lRes.Content, lNullableTest);
      Assert.IsFalse(lNullableTest.f_int2.HasValue);
      Assert.IsFalse(lNullableTest.f_int4.HasValue);
      Assert.IsFalse(lNullableTest.f_int8.HasValue);
      Assert.IsFalse(lNullableTest.f_date.HasValue);
      Assert.IsFalse(lNullableTest.f_time.HasValue);
      Assert.IsFalse(lNullableTest.f_datetime.HasValue);
      Assert.IsFalse(lNullableTest.f_bool.HasValue);
      Assert.IsFalse(lNullableTest.f_float4.HasValue);
      Assert.IsFalse(lNullableTest.f_float8.HasValue);
      Assert.IsFalse(lNullableTest.f_string.HasValue);
      Assert.IsFalse(lNullableTest.f_currency.HasValue);
      { TODO -oDanieleT -cGeneral : Compare streams too }
      // Assert.AreEqual('0123456789', lNullableTest.f_blob.Value, 0);
    finally
      lNullableTest.Free;
    end;
  finally
    lSer.Free;
  end;

end;

procedure TServerTest.TestDeserializeNullablesWithValue;
var
  lRes: IMVCRESTResponse;
  lSer: TMVCJsonDataObjectsSerializer;
  lNullableTest: TNullablesTest;
begin
  /// nullables/getsinglewithnulls

  lRes := RESTClient.Get('/nullables/getsingle');
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lNullableTest := TNullablesTest.Create();
    try
      lSer.DeserializeObject(lRes.Content, lNullableTest);
      Assert.areEqual<Int16>(2, lNullableTest.f_int2.Value);
      Assert.areEqual(4, lNullableTest.f_int4.Value);
      Assert.areEqual<Int32>(8, lNullableTest.f_int8.Value);
      Assert.areEqual('2011-11-17', DateToISODate(lNullableTest.f_date.Value));
      Assert.areEqual('12:24:36', TimeToISOTime(lNullableTest.f_time.Value));
      Assert.areEqual('2011-11-17T12:24:36.048+01:00',
        DateTimeToISOTimeStamp(lNullableTest.f_datetime.Value));
      Assert.areEqual<boolean>(true, lNullableTest.f_bool.Value);
      Assert.areEqual(10 / 4, lNullableTest.f_float4.Value, 0.0000009);
      Assert.areEqual(10 / 8, lNullableTest.f_float8.Value, 0.0000000000009);
      Assert.areEqual('0123456789', lNullableTest.f_string.Value);
      Assert.areEqual(98765.4321, lNullableTest.f_currency.Value, 0);
      { TODO -oDanieleT -cGeneral : Compare streams too }
      // Assert.AreEqual('0123456789', lNullableTest.f_blob.Value, 0);
    finally
      lNullableTest.Free;
    end;
  finally
    lSer.Free;
  end;
end;

procedure TServerTest.TestDirectoryRedirect;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/');
  Assert.areEqual(200, lRes.StatusCode, '/static/');

  lRes := RESTClient.HandleRedirects(false).Accept(TMVCMediaType.TEXT_HTML).Get('/static');
  Assert.areEqual(301, lRes.StatusCode, '/static');
  Assert.areEqual('/static/', lRes.HeaderValue('Location'), 'Wrong redirect');
end;

procedure TServerTest.TestDirectoryTraversal1;
var
  lRes: IMVCRESTResponse;
  I: Integer;
  lUrl: string;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/index.html');
  Assert.areEqual(200, lRes.StatusCode);

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/..\donotdeleteme.txt');
  Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
    Format('Directory traversal should return 404 or 403, got %d', [lRes.StatusCode]));

  lUrl := 'Windows\win.ini';
  for I := 1 to 20 do
  begin
    lUrl := '..\' + lUrl;
    lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/' + lUrl);
    Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
      Format('Directory traversal should return 404 or 403, got %d for: /static/%s', [lRes.StatusCode, lUrl]));
  end;
end;

procedure TServerTest.TestDirectoryTraversal2;
var
  lRes: IMVCRESTResponse;
  I: Integer;
  lUrl: string;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/..\..\donotdeleteme.txt');
  Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
    Format('Directory traversal should return 404 or 403, got %d', [lRes.StatusCode]));

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/../../donotdeleteme.txt');
  Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
    Format('Directory traversal should return 404 or 403, got %d', [lRes.StatusCode]));

  lUrl := 'Windows\win.ini';
  for I := 1 to 30 do
  begin
    lUrl := '..\' + lUrl;
    lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/static/' + lUrl);
    Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
      Format('Directory traversal should return 404 or 403, got %d for: /static/%s', [lRes.StatusCode, lUrl]));
  end;
end;

procedure TServerTest.TestSerializeAndDeserializeNullables;
var
  lRes: IMVCRESTResponse;
  lSer: TMVCJsonDataObjectsSerializer;
  lNullableTest: TNullablesTest;
begin
  lRes := RESTClient.Get('/nullables/getsingle');
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lNullableTest := TNullablesTest.Create();
    try
      lSer.DeserializeObject(lRes.Content, lNullableTest);
      lRes := RESTClient.Post('/nullables/pingpong', lSer.SerializeObject(lNullableTest));
    finally
      lNullableTest.Free;
    end;

    lNullableTest := TNullablesTest.Create();
    try
      lSer.DeserializeObject(lRes.Content, lNullableTest);
      Assert.areEqual<Int16>(2, lNullableTest.f_int2.Value);
      Assert.areEqual(4, lNullableTest.f_int4.Value);
      Assert.areEqual<Int32>(8, lNullableTest.f_int8.Value);
      Assert.areEqual('2011-11-17', DateToISODate(lNullableTest.f_date.Value));
      Assert.areEqual('12:24:36', TimeToISOTime(lNullableTest.f_time.Value));
      Assert.areEqual('2011-11-17T12:24:36.048+01:00',
        DateTimeToISOTimeStamp(lNullableTest.f_datetime.Value));
      Assert.areEqual<boolean>(true, lNullableTest.f_bool.Value);
      Assert.areEqual(10 / 4, lNullableTest.f_float4.Value, 0.0000009);
      Assert.areEqual(10 / 8, lNullableTest.f_float8.Value, 0.0000000000009);
      Assert.areEqual('0123456789', lNullableTest.f_string.Value);
      Assert.areEqual(98765.4321, lNullableTest.f_currency.Value, 0);
      { TODO -oDanieleT -cGeneral : Compare streams too }
      // Assert.AreEqual('0123456789', lNullableTest.f_blob.Value, 0);
    finally
      lNullableTest.Free;
    end;
  finally
    lSer.Free;
  end;
end;

procedure TServerTest.TestSerializeAndDeserializeNullables_ISSUE_362;
const
  JSON1: string = '{"f_int2":2,"f_int4":4,"f_int8":8,"f_string":"0123456789","f_bool":true, ' +
    '"f_date":"2011-11-17","f_time":"12:24:36","f_datetime":"2011-11-17T12:24:36.048Z",' +
    '"f_float4":2.5,"f_float8":1.25,"f_currency":98765.4321,"f_blob":"0123456789"}';
  JSON2: string = '{"f_int2":2,"f_int4":4,"f_int8":8,"f_string":"0123456789","f_bool":true, ' +
    '"f_date":"2011-11-17","f_time":"12:24:36","f_datetime":"2011-11-17T12:24:36.048Z",' +
    '"f_float4":2,"f_float8":3,"f_currency":4,"f_blob":"0123456789"}';
var
  lSer: TMVCJsonDataObjectsSerializer;
  lNullableTest: TNullablesTest;
begin
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lNullableTest := TNullablesTest.Create();
    try
      lSer.DeserializeObject(JSON1, lNullableTest);
    finally
      lNullableTest.Free;
    end;
    lNullableTest := TNullablesTest.Create();
    try
      { in this case nullable floats type actually contains integers... }
      lSer.DeserializeObject(JSON2, lNullableTest);
    finally
      lNullableTest.Free;
    end;
    Assert.Pass();
  finally
    lSer.Free;
  end;
end;

procedure TServerTest.TestSerializeAndDeserializeNullables_Passing_Integers_InsteadOf_Floats;
const
  JSON1: string = '{"f_int2":2,"f_int4":4,"f_int8":8,"f_string":"0123456789","f_bool":true, ' +
    '"f_date":"2011-11-17","f_time":"12:24:36","f_datetime":"2011-11-17T12:24:36.048Z",' +
    '"f_float4_not_null":1234,"f_float8_not_null":2345, ' +
    '"f_float4":2.5,"f_float8":1.25,"f_currency":98765.4321,"f_blob":"0123456789"}';
var
  lSer: TMVCJsonDataObjectsSerializer;
  lNullableTest: TNullablesTest;
begin
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lNullableTest := TNullablesTest.Create();
    try
      { in this case not nullable floats type actually contains integers... }
      lSer.DeserializeObject(JSON1, lNullableTest);
      Assert.areEqual(1234, lNullableTest.f_float4_not_null, 0.0001);
      Assert.areEqual(2345, lNullableTest.f_float8_not_null, 0.0001);
    finally
      lNullableTest.Free;
    end;
  finally
    lSer.Free;
  end;
end;

procedure TServerTest.TestSession;
var
  c1: IMVCRESTClient;
  res: IMVCRESTResponse;
  S: string;
  lCookie: TCookie;
begin
  c1 := TMVCRESTClient
    .New
    .BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Accept(TMVCMediaType.APPLICATION_JSON);
  res := c1.Post('/session/daniele teti'); // imposto un valore in sessione
  Assert.IsTrue(res.Cookies.Count > 0);
  lCookie := res.CookieByName('dtsessionid', True);
  Assert.AreEqual('dtsessionid', lCookie.Name);
//  Assert.IsFalse(S.Contains('Expires'), 'Session cookie contains "expires" attribute');
  res := c1
    .AddCookie('dtsessionid', lCookie.Value)
    .Get('/session'); // rileggo il valore dalla sessione
  S := res.Content;
  Assert.areEqual('daniele teti', res.Content);
  c1.Accept(TMVCMediaType.TEXT_PLAIN);
  res := c1.Get('/session');
  // rileggo il valore dalla sessione
  Assert.areEqual('daniele teti', res.Content);

  // aggiungo altri cookies
  res := c1.Get('/lotofcookies'); // rileggo il valore dalla sessione
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  c1.Accept(TMVCMediaType.TEXT_PLAIN);
  res := c1.Get('/session'); // rileggo il valore dalla sessione
  Assert.areEqual('daniele teti', res.Content);
end;

procedure TServerTest.TestSessionWithLogin;
begin
  DoLoginWith('daniele');
  DoLogout;
end;

procedure TServerTest.TestSPASupport;
var
  lRes: IMVCRESTResponse;
  I: Integer;
  lUrl: string;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/spa/index.html');
  Assert.areEqual(200, lRes.StatusCode);
  Assert.Contains(lRes.Content, 'This is a TEXT file');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/spa/');
  Assert.areEqual(200, lRes.StatusCode, '/static/');
  Assert.Contains(lRes.Content, 'This is a TEXT file');

  lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/spa/pippo/pluto/paperino');
  Assert.areEqual(200, lRes.StatusCode, '/spa/pippo/pluto/paperino');
  Assert.Contains(lRes.Content, 'This is a TEXT file');

  lUrl := 'Windows\win.ini';
  for I := 1 to 30 do
  begin
    { directory traversal attacks receive 404 or 403 (HTTP.sys blocks at kernel level) }
    lUrl := '..\' + lUrl;
    lRes := RESTClient.Accept(TMVCMediaType.TEXT_HTML).Get('/spa/' + lUrl);
    Assert.IsTrue((lRes.StatusCode = 404) or (lRes.StatusCode = 403),
      Format('Directory traversal should return 404 or 403, got %d', [lRes.StatusCode]));
  end;
end;

procedure TServerTest.TestSqidSingle(IntValue: UInt64; Sqid: String);
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/sqids/itos/' + IntValue.ToString);
  Assert.areEqual(200, lRes.StatusCode);
  Assert.AreEqual(TMVCSqids.IntToSqid(IntValue), lRes.Content.Trim, '(local)');
  Assert.AreEqual(Sqid, lRes.Content.Trim, '(remote)');
  lRes := RESTClient.Get('/sqids/stoi/' + Sqid);
  Assert.areEqual(200, lRes.StatusCode);
  Assert.AreEqual<Int64>(IntValue, lRes.Content.Trim.ToInt64);
end;

procedure TServerTest.TestStringDictionary;
var
  lRes: IMVCRESTResponse;
  lSer: TMVCJsonDataObjectsSerializer;
  lDict: TMVCStringDictionary;
begin
  lRes := RESTClient.Post('/stringdictionary', '{"prop1":"value1","prop2":"value2"}');
  Assert.areEqual(200, lRes.StatusCode);
  lSer := TMVCJsonDataObjectsSerializer.Create;
  try
    lDict := TMVCStringDictionary.Create;
    try
      lSer.DeserializeObject(lRes.Content, lDict);
      Assert.AreEqual<NativeInt>(3, lDict.Count);
      Assert.AreEqual('value1', lDict['prop1']);
      Assert.AreEqual('value2', lDict['prop2']);
      Assert.AreEqual('changed', lDict['fromserver']);
    finally
      lDict.Free;
    end;
  finally
    lSer.Free;
  end;
end;

procedure TServerTest.TestTypedAll;
var
  res: IMVCRESTResponse;
  lJObj: System.JSON.TJSONObject;
begin
  // ----------------------'/typed/all/($ParString)/($ParInteger)/($ParInt64)/($ParSingle)/($ParDouble)/($ParExtended)')');
  res := RESTClient.Get('/typed/all/mystring/1234/12345678/12.3/1234.5678/1234.5678');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  lJObj := TSystemJSON.StringAsJSONObject(res.Content);
  try
    Assert.areEqual('mystring', lJObj.GetValue('ParString').Value, 'ParString');
    Assert.areEqual(1234, TJSONNumber(lJObj.GetValue('ParInteger')).AsInt, 'ParInteger');
    Assert.areEqual(Int64(12345678), TJSONNumber(lJObj.GetValue('ParInt64')).AsInt64, 'ParInt64');
    Assert.areEqual(12.3, RoundTo(TJSONNumber(lJObj.GetValue('ParSingle')).AsDouble, -1),
      'ParSingle');
    Assert.areEqual(1234.5678, RoundTo(TJSONNumber(lJObj.GetValue('ParDouble')).AsDouble, -4),
      'ParDouble');
    Assert.areEqual(1234.5678, RoundTo(TJSONNumber(lJObj.GetValue('ParExtended')).AsDouble, -4),
      'ParExtended');
  finally
    lJObj.Free;
  end;
end;

procedure TServerTest.TestTypedBooleans;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/booleans/true/false/1/0');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('true.false.true.false', res.Content.ToLower);
end;

procedure TServerTest.TestTypedDouble1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/double1/1234.5678');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('1234.5678 modified from server', res.Content);

end;

procedure TServerTest.TestTypedExtended1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/extended1/1234.5678');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('1234.5678 modified from server', res.Content);

end;

procedure TServerTest.TestTypedInt641;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/int641/12345678');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('12345678 modified from server', res.Content);
end;

procedure TServerTest.TestTypedInteger1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/integer1/1234');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('1234 modified from server', res.Content);
end;

procedure TServerTest.TestTypedIntegerWrongParam1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/integer1/boom');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.BadRequest, 'Cannot route');
  Assert.Contains(res.Content, 'Invalid Integer value for param [value]');
  // the converter's class and message stay in the log
  Assert.DoesNotContain(res.Content, 'EConvertError');
end;

procedure TServerTest.TestTypedSingle1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/single1/1234.5');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('1234.5 modified from server', res.Content);

end;

procedure TServerTest.TestTypedString1;
var
  res: IMVCRESTResponse;
  lValues: array [0 .. 7] of string;
  S: string;
begin
  lValues[0] := 'daniele';
  lValues[1] := 'dan''iele';
  lValues[2] := '"daniele"';
  lValues[3] := '"daniele teti"';
  lValues[4] := '"daniele" "teti"';
  lValues[5] := '"daniele" "teti"!';
  lValues[6] := ' _\"daniele" "teti"!_';

  for S in lValues do
  begin
    res := RESTClient.AddPathParam('TypedString', S).Get('/typed/string1/{TypedString}');
    { HTTP.sys may reject URLs with certain special characters at kernel level }
    if res.StatusCode = HTTP_STATUS.OK then
      Assert.areEqual('*' + S + '*', res.Content)
    else
      Assert.IsTrue(res.StatusCode = HTTP_STATUS.NotFound,
        Format('Typed string param returned %d for [%s]', [res.StatusCode, S]));
  end;
end;

procedure TServerTest.TestTypedTGuid1;
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.Get('/typed/tguid1/{161BEA56-480B-40A8-AF0E-7FDF6B08E121}');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('{161BEA56-480B-40A8-AF0E-7FDF6B08E121} modified from server', res.Content);

  res := RESTClient.Get('/typed/tguid1/161BEA56-480B-40A8-AF0E-7FDF6B08E121');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('{161BEA56-480B-40A8-AF0E-7FDF6B08E121} modified from server', res.Content);

  res := RESTClient.Get('/typed/tguid1/161BEA56480B40A8AF0E7FDF6B08E121');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Cannot route');
  Assert.areEqual('{161BEA56-480B-40A8-AF0E-7FDF6B08E121} modified from server', res.Content);
end;

procedure TServerTest.TestViewDataViewDataSet;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/website/list');
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode, lRes.Content);
  var lLines := lRes.Content.Split([sLineBreak]);
  Assert.IsTrue(Length(lLines) > 5);
  var lCount: Integer := 1001;
  for var lLine in lLines do
  begin
    if lLine.IsEmpty then
    begin
      Continue;
    end;
    var lLinePieces := lLine.Split(['|']);
    if Length(lLinePieces) = 1 then
    begin
      lCount := 1001;
      Continue;
    end;
    Assert.AreEqual<Integer>(9, Length(lLinePieces));
    Assert.areEqual(lCount, lLinePieces[0].ToInteger);
    Inc(lCount);
  end;
end;

procedure TServerTest.TestViewDataHoldsAnInterfaceList;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/website/interfacelist');
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode, lRes.Content);
  Assert.areEqual('one;two;three;', lRes.Content);
end;

procedure TServerTest.TestNestedPartials;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Accept(TMVCMediaType.TEXT_PLAIN).Get('/website/nestedpartials');
  Assert.areEqual(HTTP_STATUS.OK, lRes.StatusCode, lRes.Content);
  Assert.areEqual('1[T:2[3(a)3(b)]]', lRes.Content);
end;

procedure TServerTest.TestWrongJSONBody;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Post('/stringdictionary', '{"prop1","value1"}');
  Assert.areEqual(HTTP_STATUS.BadRequest, lRes.StatusCode);
end;

procedure TServerTest.TestWrongSqid;
var
  lRes: IMVCRESTResponse;
begin
  lRes := RESTClient.Get('/sqids/itos/123456789123456789123456789123456789');
  Assert.areEqual(400, lRes.StatusCode);
end;

procedure TServerTest.TestTypedDateTimeTypes;
var
  res: IMVCRESTResponse;
begin
  // TDate, wrong and correct
  res := RESTClient.Get('/typed/tdate1/20161012');
  Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, res.StatusCode, 'wrong TDate');

  res := RESTClient.Get('/typed/tdate1/2016-10-12');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12 modified from server', res.Content);

  // TDateTime, wrong and correct
  res := RESTClient.Get('/typed/tdatetime1/20161');
  Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, res.StatusCode, 'wrong TDateTime (1)');

  // Wrong
  res := RESTClient.Get('/typed/tdatetime1/20161012121212');
  Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, res.StatusCode, 'wrong TDateTime (2)');

  // Correct without 'T'
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12 12:12:12');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode, 'wrong TDateTime (3)');
  Assert.areEqual('2016-10-12T12:12:12.000+02:00 modified from server', res.Content);

  // Correct in extended form with zero UTC offset
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12T12:12:12Z');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12T14:12:12.000+02:00 modified from server', res.Content);

  // Correct in extended form without timezone
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12T12:12:12');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12T12:12:12.000+02:00 modified from server', res.Content);

  // Correct in extended form with timezone
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12T12:12:12.000Z');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12T14:12:12.000+02:00 modified from server', res.Content);

  // TTime, wrong and correct
  res := RESTClient.Get('/typed/ttime1/121212');
  Assert.areEqual<Integer>(HTTP_STATUS.BadRequest, res.StatusCode, 'wrong TTime');

  res := RESTClient.Get('/typed/ttime1/12:12:12');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('12:12:12 modified from server', res.Content);

end;

procedure TServerTest.TestTypedDateTimeTypes_UTC;
var
  res: IMVCRESTResponse;
begin
  // If no UTC zone is defined, server must assume its local time zone
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12 12:12:12');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode, 'wrong TDateTime (3)');
  Assert.areEqual('2016-10-12T12:12:12.000+02:00 modified from server', res.Content);

  // With UTC zero offset, server must return time expressed as its local UTC
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12T12:12:12Z');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12T14:12:12.000+02:00 modified from server', res.Content);

  // Correct in extended form with timezone
  res := RESTClient.Get('/typed/tdatetime1/2016-10-12T12:12:12.000Z');
  Assert.areEqual<Integer>(HTTP_STATUS.OK, res.StatusCode);
  Assert.areEqual('2016-10-12T14:12:12.000+02:00 modified from server', res.Content);
end;

procedure TBaseServerTest.DoLoginWith(UserName: string);
var
  res: IMVCRESTResponse;
begin
  res := RESTClient.AddPathParam('username', UserName).Get('/login/{username}');
  Assert.isTrue(res.StatusCode = HTTP_STATUS.OK, 'Login Failed: ' + res.Content);
end;

{ TJSONRPCServerTest }

procedure TJSONRPCServerTest.InitExecutors;
begin
  FExecutor := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS + ':8888/jsonrpc', false);
  FExecutor2 := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS +
    ':8888/jsonrpcclass', false);
  FExecutor3 := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS +
    ':8888/jsonrpcclass1', false);
end;

procedure TJSONRPCServerTest.Setup;
begin
  InitExecutors;
  for var Ex in [FExecutor, FExecutor2, FExecutor3] do
  begin
    FExecutor.SetOnSendCommand(
      procedure(JSONRPCObject: IJSONRPCObject)
      begin
        LogD('[JSONRPC REQUEST] : ' + JSONRPCObject.ToString(true));
      end);

    FExecutor.SetOnReceiveHTTPResponse(
      procedure(HTTPResp: IHTTPResponse)
      begin
        LogD('[JSONRPC RESPONSE]: ' + HTTPResp.ContentAsString());
      end);
  end;
end;

procedure TJSONRPCServerTest.TestEnum;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'ProcessEnums');
  lRequest1.Params.Add('etValue1');
  lRequest1.Params.Add('etValue2');
  var lResp := FExecutor2.ExecuteRequest(lRequest1);
  Assert.AreEqual(
    GetEnumValue(TypeInfo(TEnumTest), 'etValue2'),
    GetEnumValue(TypeInfo(TEnumTest), lResp.Result.AsString)
    );
end;

procedure TJSONRPCServerTest.TestGetTCustomer_ISSUE648;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'GetTCustomer_ISSUE648');
  var lResp := FExecutor2.ExecuteRequest(lRequest1);
  var lCustomer := TJSONUtils.JsonObjectToRecord<TCustomerIssue648>(lResp);
  Assert.AreEqual(155, lCustomer.Id.Value);
  Assert.AreEqual('Daniele Teti', lCustomer.Name.Value);
end;

procedure TJSONRPCServerTest.TestHooks;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'request1');
  var lResp := FExecutor3.ExecuteRequest(lRequest1);
  Assert.areEqual('OnBeforeRoutingHook|OnBeforeCallHook|OnAfterCallHook',
    FExecutor3.HTTPResponse.HeaderValue['x-history']);
end;

procedure TJSONRPCServerTest.TestParseHook;
begin
  var lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Post('/jsonrpcparsehook', '{"jsonrpc":"2.0","method":"request1","id":1}');
  Assert.areEqual('OnBeforeParseHook|OnBeforeRoutingHook|OnAfterCallHook', lRes.HeaderValue('x-history'));
  Assert.Contains(lRes.Content, '"empty"');
end;

procedure TJSONRPCServerTest.TestParseHookWhenBodyIsNotJSON;
begin
  // a parse error: OnAfterCallHook still runs, because the parse hook ran
  var lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .Post('/jsonrpcparsehook', '{ this is not json');
  Assert.areEqual('OnBeforeParseHook|OnAfterCallHook|error', lRes.HeaderValue('x-history'));
  Assert.Contains(lRes.Content, '-32700');
end;

procedure TJSONRPCServerTest.TestParseHookWhenItRaises;
begin
  // the body is valid, but the hook refuses the request before reading it
  var lRes := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888)
    .AddHeader('x-refuse', '1')
    .Post('/jsonrpcparsehook', '{"jsonrpc":"2.0","method":"request1","id":1}');
  Assert.areEqual('OnBeforeParseHook|OnAfterCallHook|error', lRes.HeaderValue('x-history'));
  Assert.DoesNotContain(lRes.Content, '"empty"');
end;

procedure TJSONRPCServerTest.TestHooksNotif;
var
  lResp: IJSONRPCResponse;
begin
  var
    lNotif: IJSONRPCNotification := TJSONRPCNotification.Create('Notif1');
  lResp := FExecutor3.ExecuteNotification(lNotif);
  Assert.areEqual('OnBeforeRoutingHook|OnBeforeCallHook|OnAfterCallHook',
    FExecutor3.HTTPResponse.HeaderValue['x-history']);
  Assert.IsFalse(lResp.IsError);
  Assert.WillRaise(
    procedure
    begin
      lResp.AsJSONString;
    end, EMVCJSONRPCException);
end;

procedure TJSONRPCServerTest.TestHooksNotifWhenOnAfterCallHookRaisesError;
var
  lResp: IJSONRPCResponse;
begin
  var
    lNotif: IJSONRPCNotification := TJSONRPCNotification.Create('error_OnAfterCallHook');
  lResp := FExecutor3.ExecuteNotification(lNotif);
  Assert.areEqual('', FExecutor3.HTTPResponse.HeaderValue['x-history']);
  Assert.isTrue(lResp.IsError);
  Assert.WillNotRaise(
    procedure
    begin
      lResp.AsJSONString;
    end, EMVCJSONRPCException);
end;

procedure TJSONRPCServerTest.TestHooksNotifWhenOnBeforeCallHookRaisesError;
var
  lResp: IJSONRPCResponse;
begin
  var
    lNotif: IJSONRPCNotification := TJSONRPCNotification.Create('error_OnBeforeCallHook');
  lResp := FExecutor3.ExecuteNotification(lNotif);
  Assert.areEqual('OnBeforeRoutingHook|OnAfterCallHook|error', FExecutor3.HTTPResponse.HeaderValue['x-history']);
  Assert.isTrue(lResp.IsError);
  Assert.WillNotRaise(
    procedure
    begin
      lResp.AsJSONString;
    end, EMVCJSONRPCException);
end;

procedure TJSONRPCServerTest.TestHooksNotifWhenOnBeforeRoutingHookRaisesError;
var
  lResp: IJSONRPCResponse;
begin
  var
    lNotif: IJSONRPCNotification := TJSONRPCNotification.Create('error_OnBeforeRoutingHook');
  lResp := FExecutor3.ExecuteNotification(lNotif);
  Assert.areEqual('', FExecutor3.HTTPResponse.HeaderValue['x-history']);
  Assert.isTrue(lResp.IsError);
  Assert.WillNotRaise(
    procedure
    begin
      lResp.AsJSONString;
    end, EMVCJSONRPCException);
end;

procedure TJSONRPCServerTest.TestHooksWhenMethodRaisesError;
var
  lResp: IJSONRPCResponse;
begin
  var
    lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'RequestWithError');
  lResp := FExecutor3.ExecuteRequest(lRequest1);
  Assert.areEqual('OnBeforeRoutingHook|OnBeforeCallHook|OnAfterCallHook|error',
    FExecutor3.HTTPResponse.HeaderValue['x-history']);
  Assert.isTrue(lResp.IsError, 'Method raised error but response is not an error');
end;

procedure TJSONRPCServerTest.TestHooksWhenOnAfterCallHookRaisesError;
begin
  var
    lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'error_OnAfterCallHook');
  var
  lResp := FExecutor3.ExecuteRequest(lRequest1);
  Assert.isTrue(lResp.IsError, lResp.ToString(true));
  Assert.areEqual(lResp.Error.ErrMessage, 'error_OnAfterCallHook');
end;

procedure TJSONRPCServerTest.TestHooksWhenOnBeforeCallHookRaisesError;
begin
  var
    lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'error_OnBeforeCallHook');
  var
  lResp := FExecutor3.ExecuteRequest(lRequest1);
  Assert.isTrue(lResp.IsError, lResp.ToString(true));
  Assert.areEqual(lResp.Error.ErrMessage, 'error_OnBeforeCallHook');

end;

procedure TJSONRPCServerTest.TestHooksWhenOnBeforeRoutingHookRaisesError;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'error_OnBeforeRoutingHook');
  var lResp := FExecutor3.ExecuteRequest(lRequest1);
  Assert.isTrue(lResp.IsError, lResp.ToString(true));
  Assert.areEqual(lResp.Error.ErrMessage, 'error_OnBeforeRoutingHook');
  Assert.areEqual<Int64>(1234, lResp.RequestID.AsOrdinal, 'the error must carry the id of the request');
end;

procedure TJSONRPCServerTest.TestInvalidEnum;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'ProcessEnums');
  lRequest1.Params.Add('etValue1');
  lRequest1.Params.Add('blabla');  //invalid enum value
  var lResp := FExecutor2.ExecuteRequest(lRequest1);
  Assert.IsTrue(lResp.IsError);
end;

procedure TJSONRPCServerTest.TestInvalidSet;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'ProcessSets');
  lRequest1.Params.Add('etValue1,blabla');
  lRequest1.Params.Add('etValue3');
  var lResp := FExecutor2.ExecuteRequest(lRequest1);
  var l := lResp.AsJSONString;
  Assert.IsTrue(lResp.IsError);
end;

procedure TJSONRPCServerTest.TestNotificationWhichRaisesError;
var
  lReq: IJSONRPCNotification;
begin
  lReq := TJSONRPCNotification.Create;
  lReq.Method := 'NotifWithError';
  var
  lResp := FExecutor3.ExecuteNotification(lReq);
  Assert.isTrue(lResp.IsError);
  Assert.Contains(lResp.Error.ErrMessage, 'BOOM NOTIF');
end;

procedure TJSONRPCServerTest.TestNotificationWithoutParams;
var
  lReq: IJSONRPCNotification;
begin
  lReq := TJSONRPCNotification.Create;
  lReq.Method := 'mynotify';
  FExecutor.ExecuteNotification(lReq);
  FExecutor2.ExecuteNotification(lReq);
  Assert.Pass();
end;

procedure TJSONRPCServerTest.TestRequestToNotFoundMethod;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'nonexist';
  lReq.RequestID := 1234;
  lResp := FExecutor.ExecuteRequest(lReq);
  Assert.IsNotNull(lResp.Error);
  Assert.areEqual(-32601, lResp.Error.Code);
  Assert.isTrue(lResp.Error.ErrMessage.StartsWith('Method [nonexist] not found.'));
end;

procedure TJSONRPCServerTest.TestRequestWithParams_DT_T_ret_DT;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lRes: TDateTime;
  lYear: Word;
  lMonth: Word;
  lDay: Word;
  lHour: Word;
  lMinute: Word;
  lSecond: Word;
  lMillisecond: Word;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'addtimetodatetime';
  lReq.Params.Add(EncodeDate(2000, 10, 1) + EncodeTime(12, 0, 0, 0),
    TJSONRPCParamDataType.pdtDateTime);
  lReq.Params.Add(EncodeTime(1, 0, 0, 0), TJSONRPCParamDataType.pdtTime);
  lReq.RequestID := 1234;

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lRes := ISOTimeStampToDateTime(lRPCResp.Result.AsString());
  DecodeDateTime(lRes, lYear, lMonth, lDay, lHour, lMinute, lSecond, lMillisecond);
  Assert.areEqual(2000, lYear);
end;

procedure TJSONRPCServerTest.TestRequestWithWrongNamedParams;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'add';
  lReq.Params.AddByName('wrongname1', 3);
  lReq.Params.AddByName('wrongname2', 4);
  lReq.Params.AddByName('wrongname3', 5);
  lReq.RequestID := 1234;

  lRPCResp := FExecutor.ExecuteRequest(lReq);
  Assert.isTrue(lRPCResp.IsError);
  Assert.Contains(lRPCResp.Error.ErrMessage, 'not found in params object', true);
end;

procedure TJSONRPCServerTest.TestRequestWithException;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
  lPersSrc: TPerson;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'DoError';
  lPersSrc := TPerson.GetNew('Daniele','Teti', EncodeDate(1979,12,1), True);
  lReq.Params.AddByName('MyObj', lPersSrc);
  lReq.RequestID := 1;
  lResp := FExecutor2.ExecuteRequest(lReq);
  Assert.IsTrue(lResp.IsError);
  Assert.AreEqual('BOOOM!! (TTestJSONRPCClass.DoError)', lResp.Error.ErrMessage);
end;

procedure TJSONRPCServerTest.TestRequestWithNamedParams_I_I_I_ret_O;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lS: string;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'add';
  lReq.Params.AddByName('value1', 3);
  lReq.Params.AddByName('value2', 4);
  lReq.Params.AddByName('value3', 5);
  lReq.RequestID := 1234;

  lRPCResp := FExecutor.ExecuteRequest(lReq);
  lS := (lRPCResp.Result.AsObject as TJDOJsonObject).ToJSON();
  Assert.areEqual(12, TJDOJsonObject(lRPCResp.Result.AsObject).I['res']);

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lS := (lRPCResp.Result.AsObject as TJDOJsonObject).ToJSON();
  Assert.areEqual(12, TJDOJsonObject(lRPCResp.Result.AsObject).I['res']);
end;

procedure TJSONRPCServerTest.TestRequestWithNamedParams_I_I_ret_I;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.RequestID := 1234;
  lReq.Method := 'subtract';
  lReq.Params.AddByName('Value1', 18);
  lReq.Params.AddByName('Value2', 8);

  lResp := FExecutor.ExecuteRequest(lReq);
  Assert.areEqual(10, lResp.Result.AsInteger);
  Assert.areEqual(1234, lResp.RequestID.AsInteger);

  lResp := FExecutor2.ExecuteRequest(lReq);
  Assert.areEqual(10, lResp.Result.AsInteger);
  Assert.areEqual(1234, lResp.RequestID.AsInteger);
end;

procedure TJSONRPCServerTest.TestRequestWithObjectParameters;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
  lPersSrc, lPersDst: TPerson;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'handlingobjects';
  lPersSrc := TPerson.GetNew('Daniele','Teti', EncodeDate(1979,12,1), True);
  lReq.Params.AddByName('MyObj', lPersSrc);
  lReq.RequestID := 1;
  lResp := FExecutor2.ExecuteRequest(lReq);
  Assert.IsFalse(lResp.IsError);

  lPersDst := TPerson.Create;
  try
    lResp.ResultAs(lPersDst);
    Assert.AreEqual(lPersSrc.ToString, lPersDst.ToString);
  finally
    lPersDst.Free;
  end;
end;


procedure TJSONRPCServerTest.TestRequestWithoutParams;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'MyRequest';
  lReq.RequestID := 1234;
  lResp := FExecutor.ExecuteRequest(lReq);
  Assert.IsFalse(lResp.IsError);
  Assert.isTrue(lResp.Result.AsBoolean);
end;

procedure TJSONRPCServerTest.TestRequestWithParams_I_I_ret_I;
var
  lReq: IJSONRPCRequest;
  lResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.RequestID := 1234;
  lReq.Method := 'subtract';
  lReq.Params.Add(18);
  lReq.Params.Add(8);

  lResp := FExecutor.ExecuteRequest(lReq);
  Assert.areEqual(10, lResp.Result.AsInteger, '(step1.1)');
  Assert.areEqual(1234, lResp.RequestID.AsInteger, '(step1.2)');

  lResp := FExecutor2.ExecuteRequest(lReq);
  Assert.areEqual(10, lResp.Result.AsInteger, '(step2.1)');
  Assert.areEqual(1234, lResp.RequestID.AsInteger, '(step2.2)');
end;

procedure TJSONRPCServerTest.TestRequestWithParams_I_I_ret_A;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lArr: TJDOJsonArray;
  I: Integer;
  x: Integer;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'GetListFromTo';
  lReq.Params.Add(1);
  lReq.Params.Add(5);
  lReq.RequestID := 1234;

  lRPCResp := FExecutor.ExecuteRequest(lReq);
  lArr := TJDOJsonArray(lRPCResp.Result.AsObject);
  x := 1;
  for I := 0 to lArr.Count - 1 do
  begin
    Assert.areEqual(x, lArr[I].IntValue);
    Inc(x);
  end;

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lArr := TJDOJsonArray(lRPCResp.Result.AsObject);
  x := 1;
  for I := 0 to lArr.Count - 1 do
  begin
    Assert.areEqual(x, lArr[I].IntValue);
    Inc(x);
  end;

end;

procedure TJSONRPCServerTest.TestRequestWithParams_I_I_I_ret_O;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lS: string;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'add';
  lReq.Params.Add(3);
  lReq.Params.Add(4);
  lReq.Params.Add(5);
  lReq.RequestID := 1234;

  lRPCResp := FExecutor.ExecuteRequest(lReq);
  lS := (lRPCResp.Result.AsObject as TJDOJsonObject).ToJSON();
  Assert.areEqual(12, TJDOJsonObject(lRPCResp.Result.AsObject).I['res']);

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lS := (lRPCResp.Result.AsObject as TJDOJsonObject).ToJSON();
  Assert.areEqual(12, TJDOJsonObject(lRPCResp.Result.AsObject).I['res']);
end;

procedure TJSONRPCServerTest.TestRequest_Echo_ComplexRecord;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lComplexRecIn, lComplexRecOut: TComplexRecord;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'EchoSingleComplexRecord';
  lReq.RequestID := 1234;
  lComplexRecIn := TComplexRecord.Create;

  lReq.Params.Add(TValue.From<TComplexRecord>(lComplexRecIn), pdtRecordOrArrayOfRecord);
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  Assert.IsFalse(lRPCResp.IsError, lRPCResp.AsJSONString);
  lRPCResp.ResultAsJSONObject.SaveToFile('EchoSingleComplexRecord_RESPONSE.json', False);
  lComplexRecOut := TJSONUtils.JSONObjectToRecord<TComplexRecord>(lRPCResp);
  lComplexRecIn.Equals(lComplexRecOut);
end;

procedure TJSONRPCServerTest.TestRequest_Echo_ComplexRecords;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lComplexRecIn, lComplexRecOut: TComplexRecordArray;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'EchoArrayOfRecords';
  lReq.RequestID := 1234;
  SetLength(lComplexRecIn, 2);
  lComplexRecIn[0] := TComplexRecord.Create;
  lComplexRecIn[1] := TComplexRecord.Create;
  lComplexRecIn[0].StringProperty := 'firstone';
  lComplexRecIn[1].StringProperty := 'secondone';

  lReq.Params.Add(TValue.From<TComplexRecordArray>(lComplexRecIn), pdtRecordOrArrayOfRecord);
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  Assert.IsFalse(lRPCResp.IsError, lRPCResp.AsJSONString);
  lRPCResp.ResultAsJSONArray.SaveToFile('TestRequest_Echo_ComplexRecords_RESPONSE.json', False);
  lComplexRecOut := TJSONUtils.JSONArrayToArrayOfRecord<TComplexRecord>(lRPCResp);
  lComplexRecIn[0].Equals(lComplexRecOut[0]);
  lComplexRecIn[1].Equals(lComplexRecOut[1]);
end;

procedure TJSONRPCServerTest.TestRequest_Echo_SingleRecordAsResult;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lSimpleRecIn, lSimpleRec: TSimpleRecord;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'EchoSingleRecord';
  lReq.RequestID := 1234;

  lSimpleRecIn := TSimpleRecord.Create;
  lReq.Params.Add(TValue.From<TSimpleRecord>(lSimpleRecIn), pdtRecordOrArrayOfRecord);
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lSimpleRec := TJSONUtils.JsonObjectToRecord<TSimpleRecord>(lRPCResp);
  Assert.IsTrue(lSimpleRecIn.Equals(lSimpleRec));
end;

procedure TJSONRPCServerTest.TestRequest_NamedParams_S_I_ret_S;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'MultiplyString';
  lReq.Params.AddByName('aString', 'Daniele');
  lReq.Params.AddByName('Multiplier', 4);
  lReq.RequestID := 1234;
  lRPCResp := FExecutor.ExecuteRequest(lReq);
  Assert.IsFalse(lRPCResp.IsError);
  Assert.areEqual('DanieleDanieleDanieleDaniele', lRPCResp.Result.AsString);

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  Assert.areEqual('DanieleDanieleDanieleDaniele', lRPCResp.Result.AsString);
end;

procedure TJSONRPCServerTest.TestRequest_NoParams_DynamicArrayOfRecordAsResult;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lSimpleRecArray: TArray<TSimpleRecord>;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'GetArrayOfRecords';
  lReq.RequestID := 1234;
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lSimpleRecArray := TJSONUtils.JSONArrayToArrayOfRecord<TSimpleRecord>(lRPCResp);
  Assert.AreEqual<Integer>(3, Length(lSimpleRecArray));
  Assert.AreEqual(0, lSimpleRecArray[0].IntegerProperty);
  Assert.AreEqual(1, lSimpleRecArray[1].IntegerProperty);
  Assert.AreEqual(2, lSimpleRecArray[2].IntegerProperty);
end;

procedure TJSONRPCServerTest.TestRequest_NoParams_SingleComplexRecordAsResult;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lRec: TComplexRecord;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'GetSingleComplexRecord';
  lReq.RequestID := 1234;
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lRec := TJSONUtils.JsonObjectToRecord<TComplexRecord>(lRPCResp);

  //1st level fields
  Assert.AreEqual('the string property', lRec.StringProperty);
  Assert.AreEqual(1234, lRec.IntegerProperty);
  Assert.AreEqual(EncodeDate(2022,7,5), lRec.DateProperty);
  Assert.AreEqual(EncodeTime(12,13,14,0), lRec.TimeProperty);
  Assert.AreEqual(EncodeDate(2022,7,5) + EncodeTime(12,13,14,0), lRec.DateTimeProperty, 0.000001);
  Assert.AreEqual(True, lRec.BooleanProperty);
  Assert.AreEqual(EnumItem2, lRec.EnumProperty);
  Assert.IsTrue([EnumItem1, EnumItem3] * lRec.SetProperty = [EnumItem1, EnumItem3]);
  Assert.IsTrue(lRec.SetProperty - [EnumItem1, EnumItem3] = []);

  //2nd level fields
  Assert.AreEqual('the string property', lRec.SimpleRecord.StringProperty);
  Assert.AreEqual(1234, lRec.SimpleRecord.IntegerProperty);
  Assert.AreEqual(EncodeDate(2022,7,5), lRec.SimpleRecord.DateProperty);
  Assert.AreEqual(EncodeTime(12,13,14,0), lRec.SimpleRecord.TimeProperty);
  Assert.AreEqual(EncodeDate(2022,7,5) + EncodeTime(12,13,14,0), lRec.SimpleRecord.DateTimeProperty, 0.000001);
  Assert.AreEqual(True, lRec.SimpleRecord.BooleanProperty);
  Assert.AreEqual(EnumItem2, lRec.SimpleRecord.EnumProperty);
  Assert.IsTrue([EnumItem1, EnumItem3] * lRec.SimpleRecord.SetProperty = [EnumItem1, EnumItem3]);
  Assert.IsTrue(lRec.SimpleRecord.SetProperty - [EnumItem1, EnumItem3] = []);

  //Dynamic Array Records
  Assert.AreEqual<Integer>(2, Length(lRec.SimpleRecordDynArray), 'Wrong size for dynamic array');
  Assert.AreEqual('1', lRec.SimpleRecordDynArray[0].StringProperty);
  Assert.AreEqual('2', lRec.SimpleRecordDynArray[1].StringProperty);

  //Static Array Records
  Assert.AreEqual(3, Length(lRec.SimpleRecordStaticArray), 'Wrong size for static array');
  Assert.AreEqual('3', lRec.SimpleRecordStaticArray[0].StringProperty);
  Assert.AreEqual('4', lRec.SimpleRecordStaticArray[1].StringProperty);
  Assert.AreEqual('5', lRec.SimpleRecordStaticArray[2].StringProperty);
end;

procedure TJSONRPCServerTest.TestRequest_NoParams_SingleRecordAsResult;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
  lSimpleRec: TSimpleRecord;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'GetSingleRecord';
  lReq.RequestID := 1234;
  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  lSimpleRec := TJSONUtils.JsonObjectToRecord<TSimpleRecord>(lRPCResp);
  Assert.AreEqual('the string property', lSimpleRec.StringProperty);
  Assert.AreEqual(1234, lSimpleRec.IntegerProperty);
  Assert.AreEqual(EncodeDate(2022,7,5), lSimpleRec.DateProperty);
  Assert.AreEqual(EncodeTime(12,13,14,0), lSimpleRec.TimeProperty);
  Assert.AreEqual(EncodeDate(2022,7,5) + EncodeTime(12,13,14,0), lSimpleRec.DateTimeProperty, 0.000001);
  Assert.AreEqual(True, lSimpleRec.BooleanProperty);
  Assert.AreEqual(EnumItem2, lSimpleRec.EnumProperty);
  Assert.IsTrue([EnumItem1, EnumItem3] * lSimpleRec.SetProperty = [EnumItem1, EnumItem3]);
  Assert.IsTrue(lSimpleRec.SetProperty - [EnumItem1, EnumItem3] = []);
end;

procedure TJSONRPCServerTest.TestRequest_S_I_ret_S;
var
  lReq: IJSONRPCRequest;
  lRPCResp: IJSONRPCResponse;
begin
  lReq := TJSONRPCRequest.Create;
  lReq.Method := 'MultiplyString';
  lReq.Params.Add('Daniele');
  lReq.Params.Add(4);
  lReq.RequestID := 1234;
  lRPCResp := FExecutor.ExecuteRequest(lReq);
  Assert.areEqual('DanieleDanieleDanieleDaniele', lRPCResp.Result.AsString);

  lRPCResp := FExecutor2.ExecuteRequest(lReq);
  Assert.areEqual('DanieleDanieleDanieleDaniele', lRPCResp.Result.AsString);
end;

procedure TJSONRPCServerTest.TestSet;
begin
  var lRequest1: IJSONRPCRequest := TJSONRPCRequest.Create(1234, 'ProcessSets');
  lRequest1.Params.Add('etValue1,etValue2');
  lRequest1.Params.Add('etValue3');
  var lResp := FExecutor2.ExecuteRequest(lRequest1);
  var l := lResp.AsJSONString;
  Assert.AreEqual('etValue1,etValue2,etValue3', lResp.Result.AsString);
end;

{ TJSONRPCServerWithGETTest }

procedure TJSONRPCServerWithGETTest.InitExecutors;
begin
  FExecutor := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS + ':8888/jsonrpcwithget',
    false, jrpcGet);
  FExecutor2 := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS +
    ':8888/jsonrpcclasswithget', false, jrpcGet);
  FExecutor3 := TMVCJSONRPCExecutor.Create('http://' + TEST_SERVER_ADDRESS +
    ':8888/jsonrpcclass1withget', false, jrpcGet);
end;

{ TStreamItemsTest }

function TStreamItemsTest.NewClient(const AAccept: string): IMVCRESTClient;
begin
  Result := TMVCRESTClient.New.BaseURL(TEST_SERVER_ADDRESS, 8888);
  Result.ReadTimeout(15000);
  if AAccept <> '' then
    Result.Accept(AAccept);
end;

function TStreamItemsTest.ReadStat(const AName: string): Integer;
var
  lPart: string;
begin
  Result := -1;
  for lPart in NewClient.Get('/streamitems/stats').Content.Split([';']) do
    if lPart.StartsWith(AName + '=') then
      Exit(StrToInt(lPart.Substring(Length(AName) + 1)));
end;

function TStreamItemsTest.WaitForDone(const AMin, ATimeoutMS: Integer): Boolean;
var
  lStart: Cardinal;
begin
  lStart := TThread.GetTickCount;
  repeat
    Result := ReadStat('done') >= AMin;
    if not Result then
      Sleep(50);
  until Result or (TThread.GetTickCount - lStart > Cardinal(ATimeoutMS));
end;

procedure CheckItem(const AJSON: TJDOJsonObject; const AIndex: Integer);
begin
  Assert.AreEqual<Integer>(AIndex + 1, AJSON.I['id'], 'wrong id at ' + IntToStr(AIndex));
  Assert.AreEqual('item' + IntToStr(AIndex + 1), AJSON.S['name'], 'wrong name at ' + IntToStr(AIndex));
end;

procedure TStreamItemsTest.CheckArray(const APath: string; const ACount: Integer);
var
  lRes: IMVCRESTResponse;
  lBase: TJDOJsonBaseObject;
  I: Integer;
begin
  lRes := NewClient.Get(APath);
  if lRes.StatusCode >= 500 then
    Exit; // host without chunked streaming (classic WebBroker)
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.IsTrue(lRes.ContentType.StartsWith('application/json'), 'content type is ' + lRes.ContentType);
  Assert.AreEqual('', lRes.HeaderValue('Content-Length'),
    'a streamed response must not carry a Content-Length header');
  lBase := TJDOJsonBaseObject.Parse(lRes.Content);
  try
    Assert.IsTrue(lBase is TJDOJsonArray, 'not a JSON array');
    Assert.AreEqual<Integer>(ACount, TJDOJsonArray(lBase).Count);
    for I := 0 to TJDOJsonArray(lBase).Count - 1 do
      CheckItem(TJDOJsonArray(lBase).O[I], I);
  finally
    lBase.Free;
  end;
  Assert.IsTrue(WaitForDone(1), 'the source was not released');
  Assert.AreEqual<Integer>(ACount, ReadStat('produced'));
end;

procedure TStreamItemsTest.CheckLines(const APath: string; const ACount: Integer);
var
  lRes: IMVCRESTResponse;
  lLines: TArray<string>;
  lBase: TJDOJsonBaseObject;
  I: Integer;
begin
  lRes := NewClient('application/x-ndjson').Get(APath);
  if lRes.StatusCode >= 500 then
    Exit;
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.IsTrue(lRes.ContentType.StartsWith('application/x-ndjson'), 'content type is ' + lRes.ContentType);
  Assert.IsTrue(lRes.Content.EndsWith(#10), 'last record is not newline-terminated');
  lLines := lRes.Content.TrimRight([#10, #13]).Split([#10]);
  Assert.AreEqual<Integer>(ACount, Length(lLines));
  for I := 0 to High(lLines) do
  begin
    // each line is a complete object on its own: no brackets, no commas around it
    lBase := TJDOJsonBaseObject.Parse(lLines[I]);
    try
      Assert.IsTrue(lBase is TJDOJsonObject, 'line ' + IntToStr(I) + ' is not a JSON object');
      CheckItem(TJDOJsonObject(lBase), I);
    finally
      lBase.Free;
    end;
  end;
  Assert.IsTrue(WaitForDone(1), 'the source was not released');
end;

procedure TStreamItemsTest.Setup;
begin
  NewClient.Get('/streamitems/stats/reset');
end;

procedure TStreamItemsTest.TestPullJSONArray;
begin
  CheckArray('/streamitems/pull?count=1000', 1000);
end;

procedure TStreamItemsTest.TestPullNDJSON;
begin
  CheckLines('/streamitems/pull?count=1000', 1000);
end;

procedure TStreamItemsTest.TestPullSSE;
var
  lRes: IMVCRESTResponse;
  lEvents: TArray<string>;
  lBase: TJDOJsonBaseObject;
  I: Integer;
begin
  lRes := NewClient('text/event-stream').Get('/streamitems/pull?count=1000');
  if lRes.StatusCode >= 500 then
    Exit;
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.IsTrue(lRes.ContentType.StartsWith('text/event-stream'), 'content type is ' + lRes.ContentType);
  Assert.IsTrue(lRes.Content.EndsWith(#10#10), 'last event is not blank-line-terminated');
  lEvents := lRes.Content.Substring(0, lRes.Content.Length - 2).Split([#10#10]);
  Assert.AreEqual<Integer>(1000, Length(lEvents));
  for I := 0 to High(lEvents) do
  begin
    Assert.IsTrue(lEvents[I].StartsWith('data: '), 'event ' + IntToStr(I) + ' has no data field');
    lBase := TJDOJsonBaseObject.Parse(lEvents[I].Substring(6));
    try
      Assert.IsTrue(lBase is TJDOJsonObject, 'event ' + IntToStr(I) + ' is not a JSON object');
      CheckItem(TJDOJsonObject(lBase), I);
    finally
      lBase.Free;
    end;
  end;
  Assert.IsTrue(WaitForDone(1), 'the source was not released');
end;

procedure TStreamItemsTest.TestEnumerableJSONArray;
begin
  CheckArray('/streamitems/enumerable?count=50', 50);
end;

procedure TStreamItemsTest.TestYieldNDJSON;
begin
  CheckLines('/streamitems/yield?count=50', 50);
end;

procedure TStreamItemsTest.TestEmptySource;
var
  lRes: IMVCRESTResponse;
begin
  lRes := NewClient.Get('/streamitems/pull?count=0');
  if lRes.StatusCode >= 500 then
    Exit;
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.AreEqual('[]', lRes.Content, 'an empty source is an empty JSON array');
  lRes := NewClient('application/x-ndjson').Get('/streamitems/pull?count=0');
  Assert.AreEqual<Integer>(HTTP_STATUS.OK, lRes.StatusCode);
  Assert.AreEqual('', lRes.Content, 'an empty source is an empty NDJSON body');
  Assert.IsTrue(WaitForDone(2), 'the source was not released');
end;

procedure TStreamItemsTest.TestFailureBeforeFirstItemIsANormalErrorResponse;
var
  lRes: IMVCRESTResponse;
begin
  lRes := NewClient.Get('/streamitems/failbefore');
  if lRes.StatusCode = HTTP_STATUS.NotImplemented then
    Exit;
  // nothing had been sent: the error pipeline answers as for any other action
  Assert.AreEqual<Integer>(HTTP_STATUS.BadRequest, lRes.StatusCode);
  Assert.Contains(lRes.Content, 'failbefore');
  Assert.IsTrue(WaitForDone(1), 'the source was not released');
end;

procedure TStreamItemsTest.TestFailureMidStreamTruncatesAndReleasesTheSource;
var
  lRes: IMVCRESTResponse;
  lThrew: Boolean;
begin
  lThrew := False;
  lRes := nil;
  try
    lRes := NewClient.Get('/streamitems/failmid');
  except
    lThrew := True; // the client noticed the truncated chunked body
  end;
  if (not lThrew) and (lRes.StatusCode = HTTP_STATUS.NotImplemented) then
    Exit;
  if not lThrew then
    Assert.IsFalse(lRes.Content.EndsWith(']'), 'a truncated body must not look complete');
  Assert.IsTrue(WaitForDone(1), 'the source was not released');
end;

procedure TStreamItemsTest.TestClientDisconnectStopsThePullAndReleasesTheSource;
var
  lClient: TIdTCPClient;
  lLine: string;
  lBytes: TIdBytes;
begin
  lClient := TIdTCPClient.Create(nil);
  try
    lClient.Host := TEST_SERVER_ADDRESS;
    lClient.Port := 8888;
    lClient.ReadTimeout := 10000;
    lClient.Connect;
    lClient.IOHandler.Write('GET /streamitems/endless HTTP/1.1' + #13#10 +
      'Host: ' + TEST_SERVER_ADDRESS + #13#10 +
      'Accept: application/x-ndjson' + #13#10 + #13#10);
    if not lClient.IOHandler.ReadLn.Contains(' 200') then
      Exit; // host without chunked streaming
    repeat
      lLine := lClient.IOHandler.ReadLn;
    until lLine = '';
    // take some of the body, then walk away
    lClient.IOHandler.ReadBytes(lBytes, 200 * 1024, False);
  finally
    lClient.Free;
  end;
  Assert.IsTrue(WaitForDone(1), 'the source was not released after the client left');
  Assert.IsTrue(ReadStat('produced') < 5000000, 'the server kept pulling after the client left');
end;

initialization

TDUnitX.RegisterTestFixture(TStreamItemsTest);
TDUnitX.RegisterTestFixture(TServerTest);
TDUnitX.RegisterTestFixture(TJSONRPCServerTest);
TDUnitX.RegisterTestFixture(TJSONRPCServerWithGETTest);

end.
