// ***************************************************************************
//
// Delphi MVC Framework
//
// Copyright (c) 2010-2026 Daniele Teti and the DMVCFramework Team
//
// https://github.com/danieleteti/delphimvcframework
//
// Collaborators on this file:
// Ezequiel Juliano Müller (ezequieljuliano@gmail.com)
// João Antônio Duarte (https://github.com/joaoduarte19)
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

unit MVCFramework;

{$I dmvcframework.inc}
{$IF IOS}
{$MESSAGE Fatal 'This unit is not compilable on iOS'}
{$ENDIF}
{$RTTI EXPLICIT
  METHODS(DefaultMethodRttiVisibility)
  FIELDS(DefaultFieldRttiVisibility)
  PROPERTIES(DefaultPropertyRttiVisibility)}
{$WARNINGS OFF}

interface

uses
  System.Classes,
  System.SysUtils,
  System.TypInfo,
  System.IOUtils,
  System.SyncObjs,
  System.DateUtils,
  System.Diagnostics,
  System.Generics.Collections,
  System.StrUtils,
  System.Rtti,
  JSONDataObjects,
  Data.DB,
  MVCFramework.Session,
  MVCFramework.DuckTyping,
  MVCFramework.Logger,
  MVCFramework.Container,
  MVCFramework.Serializer.Intf,

{$IF Defined(WEBAPACHEHTTP)}
  Web.ApacheHTTP,
  // Apache Support since XE6 http://docwiki.embarcadero.com/Libraries/XE6/de/Web.ApacheHTTP

{$ENDIF}

  // Delphi XE4 (all update) and XE5 (with no update) don't contains this unit. Look for the bug in QC
  // https://quality.embarcadero.com/browse/RSP-17216

{$IF NOT Defined(MOBILE)} // file upload is not supported on mobile
{$IF Defined(SeattleOrBetter)}
  Web.ReqMulti,
{$ELSE}
  ReqMulti,
{$ENDIF}
{$ENDIF}
  Web.HTTPApp,

{$IF Defined(MSWINDOWS)}
  Web.Win.IsapiHTTP,
{$ENDIF}
  Web.WebReq,
  LoggerPro,
  IdGlobal,
  IdGlobalProtocols,
  Swag.Doc,
  Swag.Common.Types,
  MVCFramework.Commons,
  MVCFramework.Serializer.Commons,
  MVCFramework.Swagger.Commons,
  MVCFramework.ValidationEngine;

type

  TSessionData = TDictionary<string, string>;
  TMVCCustomData = TSessionData;
  TMVCBaseViewEngine = class;
  TMVCViewEngineClass = class of TMVCBaseViewEngine;
  TWebContext = class;

  MVCBaseAttribute = class(TCustomAttribute)

  end;

  MVCRequiresAuthenticationAttribute = class(MVCBaseAttribute)

  end;

  MVCHTTPMethodsAttribute = class(MVCBaseAttribute)
  private
    FMVCHTTPMethods: TMVCHTTPMethods;
    function GetMVCHTTPMethodsAsString: string;
  protected
    { protected declarations }
  public
    constructor Create(const AMVCHTTPMethods: TMVCHTTPMethods);
    property MVCHTTPMethods: TMVCHTTPMethods read FMVCHTTPMethods;
    property MVCHTTPMethodsAsString: string read GetMVCHTTPMethodsAsString;
  end;

  MVCHTTPMethodAttribute = MVCHTTPMethodsAttribute;

  MVCStringAttribute = class(MVCBaseAttribute)
  private
    FValue: string;
  protected
    { protected declarations }
  public
    constructor Create(const AValue: string);
    property Value: string read FValue;
  end;

  MVCIntegerAttribute = class(MVCBaseAttribute)
  private
    FValue: Int64;
  protected
    { protected declarations }
  public
    constructor Create(const AValue: Int64);
    property Value: Int64 read FValue;
  end;

  MVCConsumesAttribute = class(MVCStringAttribute)
  private
    { private declarations }
  protected
    { protected declarations }
  public
    { public declarations }
  end;

  MVCProducesAttribute = class(MVCStringAttribute)
  private
    FCharset: string;
  protected
    { protected declarations }
  public
    constructor Create(const AValue: string); overload;
    constructor Create(const AValue: string; const ACharset: string); overload;
    property Charset: string read FCharset;
  end;

  MVCDocAttribute = class(MVCStringAttribute)
  private
    { private declarations }
  protected
    { protected declarations }
  public
    { public declarations }
  end;

  MVCFormatAttribute = MVCSwagFormatAttribute deprecated 'Use MVCSwagFormat (swagger docs). Will be removed in 4.0';

  MVCMinimumAttribute = MVCSwagMinimumAttribute deprecated 'Use MVCSwagMinimum (swagger docs). Will be removed in 4.0';

  MVCMaximumAttribute = MVCSwagMaximumAttribute deprecated 'Use MVCSwagMaximum (swagger docs). Will be removed in 4.0';

  MVCInheritableAttribute = class(MVCBaseAttribute)
  private
    { private declarations }
  protected
    { protected declarations }
  public
    { public declarations }
  end;

  MVCPathAttribute = class(MVCBaseAttribute)
  private
    FPath: string;
  protected
    { protected declarations }
  public
    constructor Create(const APath: string); overload;
    property Path: string read FPath;
  end;

  MVCResponseAttribute = class(MVCBaseAttribute)
  private
    FStatusCode: Integer;
    FDescription: string;
    FResponseClass: TClass;
  protected
    { protected declarations }
  public
    constructor Create(inStatusCode: Integer; const inDescription: string;
      inResponseClass: TClass = nil); overload;
    property StatusCode: Integer read FStatusCode;
    property Description: string read FDescription;
    property ResponseClass: TClass read FResponseClass;
  end;

  MVCResponseListAttribute = class(MVCBaseAttribute)
  private
    FStatusCode: Integer;
    FDescription: string;
    FResponseClass: TClass;
  protected
    { protected declarations }
  public
    constructor Create(inStatusCode: Integer; const inDescription: string;
      inResponseClass: TClass = nil); overload;
    property StatusCode: Integer read FStatusCode;
    property Description: string read FDescription;
    property ResponseClass: TClass read FResponseClass;
  end;

  MVCPathParamAttribute = class(MVCBaseAttribute)
  private
    FType: TSwagTypeParameter;
    FFormat: string;
    FValue: string;
  public
    constructor Create(AType: TSwagTypeParameter; APattern: string = ''; AFormat: string = '');
    property ParamType: TSwagTypeParameter read FType;
    property Format: string read FFormat;
    property Pattern: string read FValue;
  end;

  MVCParamAttribute = class(MVCStringAttribute)
  private
    FName: string;
    FLocation: TSwagRequestParameterInLocation;
    FType: TSwagTypeParameter;
    FClassType: TClass;
    FPattern: string;
    FFormat: string;
  public
    property name: string read FName write FName;
    property Location: TSwagRequestParameterInLocation read FLocation write FLocation;
    property ParamType: TSwagTypeParameter read FType write FType;
    property ClassType: TClass read FClassType write FClassType;
    property Pattern: string read FPattern write FPattern;
    property Format: string read FFormat write FFormat;

    constructor Create(name: string; Location: TSwagRequestParameterInLocation;
      AType: TSwagTypeParameter; APattern: string = ''; AFormat: string = ''); overload;
    constructor Create(name: string; Location: TSwagRequestParameterInLocation; AType: TClass;
      APattern: string = ''; AFormat: string = ''); overload;
  end;

  MVCStringEnumAttribute = class(MVCBaseAttribute)
  private
    fValues: string;
  public
    constructor Create(const enumValue: string);
    property Values: string read fValues write fValues;
  end;

  /// <summary>
  /// Marks an action parameter as the HTTP request body. The framework
  /// deserializes the body into the parameter and owns the instance for
  /// the lifetime of the action. The parameter is freed automatically
  /// after the action returns.
  ///
  /// Ownership with object-returning actions:
  /// - Returning the body parameter itself as the function Result (e.g.
  ///   `Result := APerson;`) is supported. The framework detects the
  ///   aliasing and frees the instance exactly once.
  /// - Returning a sub-object that the body owns, or returning a
  ///   container that takes ownership of the body, is NOT supported:
  ///   both Frees would end up hitting the same instance indirectly.
  ///   In those cases clone the data or transfer ownership (Extract,
  ///   OwnsObjects := False) before returning.
  /// </summary>
  MVCFromBodyAttribute = class(MVCBaseAttribute)
  private
    fRootNode: string;
    fDataType: TMVCDataType;
    fBodyValidation: TMVCBodyValidation;
  public
    constructor Create(const RootNode: string = '';
      const DataType: TMVCDataType = TMVCDataType.dtObject;
      const BodyValidation: TMVCBodyValidation = TMVCBodyValidation.bvValidate); overload;
    constructor Create(
      const BodyValidation: TMVCBodyValidation); overload;
    function DataType: TMVCDataType;
    function RootNode: String;
    function BodyValidation: TMVCBodyValidation;
  end;

  MVCInjectableParamAttribute = class(MVCBaseAttribute)
  private
    FParamName: string;
    FDefaultValueAsString: string;
    FCanBeUsedADefaultValue: Boolean;
  public
    constructor Create(const AParamName: string); overload;
    constructor Create(const AParamName: string; const DefaultAsString: string); overload;
    constructor Create(const AParamName: string; const DefaultAsInteger: Int64); overload;
    constructor Create(const AParamName: string; const DefaultAsBoolean: Boolean); overload;
    property ParamName: string read FParamName;
    property DefaultValueAsString: string read FDefaultValueAsString;
    property CanBeUsedADefaultValue: Boolean read FCanBeUsedADefaultValue;
  end;

  MVCFromQueryStringAttribute = class(MVCInjectableParamAttribute)

  end;

  MVCFromHeaderAttribute = class(MVCInjectableParamAttribute)

  end;

  MVCFromCookieAttribute = class(MVCInjectableParamAttribute)

  end;

  MVCFromContentFieldAttribute = class(MVCInjectableParamAttribute)

  end;

  // Minimal API: optionally overrides the multipart form-field name bound to a
  // TMVCFormFile / TArray<TMVCFormFile> record field. When absent, the record
  // field name is used. Binding itself is type-driven, so this attribute is
  // only needed when the form field name differs from the record field name.
  MVCFromFileAttribute = class(MVCInjectableParamAttribute)

  end;

  MVCInjectAttribute = class(TCustomAttribute)
  private
    fServiceName: String;
  public
    constructor Create(ServiceName: String = '');
    property ServiceName: String read fServiceName;
  end;

  TMVCWebRequest = class
  private
    FSerializers: TDictionary<string, IMVCSerializer>;
    FBody: string;
    FContentType: string;
    FCharset: string;
    FContentMediaType: string;
    function TryGetBodySerializer(out ASerializer: IMVCSerializer): Boolean;
  protected
    FQueryParams: TDictionary<string, string>;
    FContentFields: TDictionary<string, string>;
    FParamsTable: TMVCRequestParamsTable;
    { Virtual abstract getters - subclasses must override }
    function GetContentFields: TDictionary<string, string>; virtual; abstract;
    function GetQueryParams: TDictionary<string, string>; virtual; abstract;
    function GetQueryParamsMulti(const AParamName: string): TArray<string>; virtual; abstract;
    function GetHeader(const AName: string): string; virtual; abstract;
    /// <summary>
    /// True when the request carries AName more than once.
    /// Only hosts that keep the raw header list can answer this: HTTP.sys is
    /// handed the 41 known headers already merged by the kernel, and WebBroker
    /// exposes them one value at a time, so both answer False. Indy, the
    /// default host, answers for real.
    /// </summary>
    function IsDuplicatedHeader(const AName: string): Boolean; virtual;
    function GetPathInfo: string; virtual; abstract;
    function GetParams(const AParamName: string): string; virtual; abstract;
    function GetIsAjax: Boolean; virtual; abstract;
    function GetHTTPMethod: TMVCHTTPMethodType; virtual; abstract;
    function GetHTTPMethodAsString: string; virtual; abstract;
    function GetParamAsInteger(const AParamName: string): Integer; virtual; abstract;
    function GetParamAsInt64(const AParamName: string): Int64; virtual; abstract;
    function GetFiles: TAbstractWebRequestFiles; virtual; abstract;
    function GetParamNames: TArray<string>; virtual; abstract;
    function GetContentParamsMulti(const AParamName: string): TArray<string>; virtual; abstract;
    { Non-virtual helper - stays on base class }
    function GetMultiParamsAsArray(const AParamName: String; const AStrings: TStrings): TArray<String>;
    { Abstract helpers for Body method }
    procedure DoReadTotalContent; virtual; abstract;
    function DoGetRawContent: TBytes; virtual; abstract;
    function DoGetContentLength: Int64; virtual; abstract;
    function DoGetContent: string; virtual; abstract;
    function DoGetContentFieldsText: TStrings; virtual; abstract;
    function GetRawPathInfo: string; virtual; abstract;
    function GetContentLength: Int64; virtual; abstract;
    function GetMethod: string; virtual; abstract;
    function GetHost: string; virtual; abstract;
    function GetServerPort: Integer; virtual; abstract;
    function GetUserAgent: string; virtual; abstract;
    function GetAuthorization: string; virtual; abstract;
    function GetQueryFieldsDelimitedText: string; virtual; abstract;
    function GetRawContent: TBytes; virtual; abstract;
    { Virtual getter for RawWebRequest - returns nil by default, overridden by WebBroker subclass }
    function GetRawWebRequest: TWebRequest; virtual;
    { DefineContentType - called by subclass constructor after raw request is available }
    procedure DefineContentType;
    procedure EnsureINDY;
  public
    constructor Create(const ASerializers: TDictionary<string, IMVCSerializer>);
    destructor Destroy; override;
    { Virtual abstract public methods }
    function ClientIp: string; virtual; abstract;
    /// <summary>
    /// The address of the peer on the other end of the socket, ignoring
    /// X-Forwarded-For and X-Real-IP entirely. ClientIp is the right answer for
    /// logging and rate limiting; this one is the only safe input for a network
    /// ACL, because the forwarded headers are written by the client.
    /// </summary>
    function PeerIp: string; virtual;
    function ClientPreferredLanguage(): String; virtual; abstract;
    function QueryString: string; virtual; abstract;
    function QueryStringParam(const AName: string): string; virtual; abstract;
    function QueryStringParamExists(const AName: string): Boolean; virtual; abstract;
    function QueryStringParams: TStrings; virtual; abstract;
    function Accept: string; virtual; abstract;
    function ContentParam(const AName: string): string; virtual; abstract;
    function Cookie(const AName: string): string; virtual; abstract;
    procedure ReadTotalContent;
    function GetClientConnection: TObject; virtual;
    { Non-virtual public methods - use base class state or call virtual methods }
    function ClientPrefer(const AMediaType: string): Boolean;
    function ClientPreferHTML: Boolean;
    function GetOverwrittenHTTPMethod: TMVCHTTPMethodType;

    function SegmentParam(const AParamName: string; out AValue: string): Boolean;
    function SegmentParamsCount: Integer;
    function HasBody: Boolean;

    procedure EnsureQueryParamExists(const AName: string);

    function BestAccept: string;
    function AcceptHTML: boolean;
    function CanAcceptMediaType(const MediaType: String): boolean;

    function Body: string;
    function BodyAs<T: class, constructor>(const RootNode: string = ''): T;
    function BodyAsListOf<T: class, constructor>(const RootNode: string = ''): TObjectList<T>;
    procedure BodyFor<T: class, constructor>(const AObject: T; const RootNode: string = '');
    procedure BodyForListOf<T: class, constructor>(const AObjectList: TObjectList<T>; const RootNode: string = '');
    // function HeaderNames: TArray<String>;
    property RawWebRequest: TWebRequest read GetRawWebRequest;
    property RawPathInfo: string read GetRawPathInfo;
    property ContentLength: Int64 read GetContentLength;
    property Method: string read GetMethod;
    property Host: string read GetHost;
    property ServerPort: Integer read GetServerPort;
    property UserAgent: string read GetUserAgent;
    property Authorization: string read GetAuthorization;
    property QueryFieldsDelimitedText: string read GetQueryFieldsDelimitedText;
    property RawContent: TBytes read GetRawContent;
    property ContentMediaType: string read FContentMediaType;
    property ContentType: string read FContentType;
    property ContentCharset: string read FCharset;
    property ContentFields: TDictionary<string, string> read GetContentFields;
    property QueryParams: TDictionary<string, string> read GetQueryParams;
    property Headers[const AHeaderName: string]: string read GetHeader;
    property PathInfo: string read GetPathInfo;
    property ParamsTable: TMVCRequestParamsTable read FParamsTable write FParamsTable;
    property ParamNames: TArray<string> read GetParamNames;
    property Params[const AParamName: string]: string read GetParams;
    property ContentParamsMulti[const AParamName: string]: TArray<string> read GetContentParamsMulti;
    property ParamsAsInteger[const AParamName: string]: Integer read GetParamAsInteger;
    property ParamsAsInt64[const AParamName: string]: Int64 read GetParamAsInt64;
    property QueryParamsMulti[const AParamName: string]: TArray<string> read GetQueryParamsMulti;
    property IsAjax: Boolean read GetIsAjax;
    property HTTPMethod: TMVCHTTPMethodType read GetHTTPMethod;
    property HTTPMethodAsString: string read GetHTTPMethodAsString;
    property Files: TAbstractWebRequestFiles read GetFiles;
  end;

  /// <summary>
  /// Backend-agnostic incremental HTTP body writer using Transfer-Encoding:
  /// chunked. Obtained from TMVCWebResponse.CreateChunkedWriter. Implemented
  /// by the Indy Direct and HTTP.sys response adapters; the base raises.
  /// </summary>
  IMVCChunkedResponseWriter = interface
    ['{8E2D1F4A-9C7B-4E6A-B3D5-1A2C3E4F5061}']
    /// Emit status line + headers (chunked, keep-alive). Call exactly once,
    /// before the first WriteChunk.
    procedure SendHeaders(const AContentType, ACharset: string);
    /// Emit one chunk of raw body bytes.
    procedure WriteChunk(const ABytes: TBytes);
    /// Emit the terminating chunk and complete the response.
    procedure Finish;
    /// False once the client has gone away (write failed), and once the
    /// headers of a HEAD are out: nothing else is sent, the source stops.
    function Connected: Boolean;
  end;

  /// <summary>
  /// Abstract base for response objects that stream their body incrementally
  /// when returned from a functional action. Recognized by the engine's
  /// tkClass dispatch branch. Concrete subclass: TMVCStreamedDataSet (unit
  /// MVCFramework.Serializer.Streaming.DataSet).
  /// </summary>
  TMVCStreamedResponse = class abstract
  protected
    /// Set by StreamTo right after the headers go out. Until then a failure is
    /// still answered with a normal error response; afterwards the body is
    /// just truncated.
    fHeadersSent: Boolean;
  public
    procedure StreamTo(const AWriter: IMVCChunkedResponseWriter;
      const AContext: TWebContext); virtual; abstract;
    property HeadersSent: Boolean read fHeadersSent;
  end;

  /// <summary>
  /// Pull source for StreamItems: fill AItem and return True, or return False
  /// when the sequence is over. Called again only after the previous item has
  /// been written to the socket.
  /// </summary>
  TMVCItemSource<T: class> = reference to function(out AItem: T): Boolean;
  /// <summary>
  /// Hands one item to the response. Returns False once the client is gone:
  /// the producer must stop.
  /// </summary>
  TMVCYield<T: class> = reference to function(const AItem: T): Boolean;
  /// <summary>
  /// Push source for StreamEach: a plain loop that calls AYield for each item,
  /// like a Python generator calls yield.
  /// </summary>
  TMVCItemProducer<T: class> = reference to procedure(const AYield: TMVCYield<T>);

  TMVCWebResponse = class
  private
    FFlushOnDestroy: Boolean;
    FStreamingHandled: Boolean;
  protected
    function GetCustomHeaders: TStrings; virtual; abstract;
    function GetReasonString: string; virtual; abstract;
    function GetStatusCode: Integer; virtual; abstract;
    function GetCookies: TCookieCollection; virtual; abstract;
    function GetContentType: string; virtual; abstract;
    function GetContentEncoding: string; virtual; abstract;
    function GetLocation: string; virtual; abstract;
    function GetContent: string; virtual; abstract;
    procedure SetReasonString(const AValue: string); virtual; abstract;
    procedure SetStatusCode(const AValue: Integer); virtual; abstract;
    procedure SetContentType(const AValue: string); virtual; abstract;
    procedure SetLocation(const AValue: string); virtual; abstract;
    procedure SetContent(const AValue: string); virtual; abstract;
    procedure SetContentEncoding(const Value: string); virtual; abstract;
    function GetContentStream: TStream; virtual; abstract;
    function GetContentLength: Int64; virtual; abstract;
    procedure SetDate(const AValue: TDateTime); virtual; abstract;
    { Virtual getter for RawWebResponse - returns nil by default, overridden by WebBroker subclass }
    function GetRawWebResponse: TWebResponse; virtual;
    // True when AContentType is AMediaType, with or without parameters ("; charset=..."), case-insensitive.
    // No allocation
    class function ContentTypeIsMediaType(const AContentType, AMediaType: string): Boolean; static;
    // True when the content type of the response is AMediaType (any charset). Asked once per response by the
    // render fast paths (TMVCRenderer, same unit): a host that keeps the media type apart answers without building
    // the string GetContentType gives back
    function IsContentMediaType(const AMediaType: string): Boolean; virtual;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Flush; virtual; abstract;
    procedure SetCustomHeader(const AName, AValue: string); virtual; abstract;
    procedure SetContentStream(const AStream: TStream; const AContentType: string); virtual; abstract;
    procedure InternalSetContentStream(const AStream: TStream; const AOwns: Boolean); virtual; abstract;
    function GetCustomHeader(const AName: string): string; virtual; abstract;
    procedure SendRedirect(const AUrl: string); virtual; abstract;
    procedure SendResponse; virtual; abstract;
    /// <summary>
    /// Returns a chunked body writer for this backend. Base implementation
    /// raises: only Indy Direct and HTTP.sys override it. Called before any
    /// byte is sent, so an unsupported backend fails cleanly.
    /// </summary>
    function CreateChunkedWriter: IMVCChunkedResponseWriter; virtual;
    property StatusCode: Integer read GetStatusCode write SetStatusCode;
    property ReasonString: string read GetReasonString write SetReasonString;
    property ContentType: string read GetContentType write SetContentType;
    property ContentEncoding: string read GetContentEncoding write SetContentEncoding;
    property ContentStream: TStream read GetContentStream;
    property ContentLength: Int64 read GetContentLength;
    property Date: TDateTime write SetDate;
    property CustomHeaders: TStrings read GetCustomHeaders;
    property Cookies: TCookieCollection read GetCookies;
    property Location: string read GetLocation write SetLocation;
    property RawWebResponse: TWebResponse read GetRawWebResponse;
    property Content: string read GetContent write SetContent;
    property FlushOnDestroy: Boolean read FFlushOnDestroy write FFlushOnDestroy;
    /// <summary>
    /// Set by streaming writers (TMVCSSEWriter, TMVCJSONLWriter,
    /// TMVCJSONArrayWriter) when they take over the socket and emit
    /// HTTP status/headers/body themselves. The engine checks this
    /// flag after the action returns: if True, the function-return
    /// rendering path is skipped and Flush becomes a no-op, so a
    /// streaming action can remain a `function` returning any type
    /// (e.g. `function: TObject; Result := nil;`) without the
    /// framework appending a second response on top of the streamed
    /// one.
    /// </summary>
    property StreamingHandled: Boolean read FStreamingHandled write FStreamingHandled;
  end;

  TMVCUser = class
  private
    FUserName: string;
    FRoles: TList<string>;
    FLoggedSince: TDateTime;
    FRealm: string;
    FCustomData: TMVCCustomData;
    procedure SetLoggedSince(const AValue: TDateTime);
    procedure SetCustomData(const Value: TMVCCustomData);
    function GetIsValid: Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Clear;

    procedure SaveToSession(const AWebSession: TMVCWebSession);
    function LoadFromSession(const AWebSession: TMVCWebSession): Boolean;

    property UserName: string read FUserName write FUserName;
    property Roles: TList<string> read FRoles;
    property LoggedSince: TDateTime read FLoggedSince write SetLoggedSince;
    property Realm: string read FRealm write FRealm;
    property CustomData: TMVCCustomData read FCustomData write SetCustomData;
    property IsValid: Boolean read GetIsValid;
  end;

  TWebContext = class
  private
    fRequest: TMVCWebRequest;
    fResponse: TMVCWebResponse;
    fOwnsRequestResponse: Boolean;
    fConfig: TMVCConfig;
    fSerializers: TDictionary<string, IMVCSerializer>;
    fIsSessionStarted: Boolean;
    fSessionMustBeClose: Boolean;
    fLoggedUser: TMVCUser;
    fWebSession: TMVCWebSession;
    fData: TMVCStringDictionary;
    fIntfObject: IInterface;
    fServiceContainerResolver: IMVCServiceContainerResolver;
    fSessionFactory: TMVCWebSessionFactory;
    fViewData: TMVCViewDataObject;
    function GetSessionFactory: TMVCWebSessionFactory; inline;
    function GetWebSession: TMVCWebSession;
    function GetLoggedUser: TMVCUser;
    function GetParamsTable: TMVCRequestParamsTable;
    procedure SetParamsTable(const AValue: TMVCRequestParamsTable);
    function GetHostingFrameworkType: TMVCHostingFrameworkType;
    function GetIntfObject: IInterface;
    procedure SetIntfObject(const Value: IInterface);
    function GetLoggedUserExists: Boolean;
    function GetViewData: TMVCViewDataObject;
  protected
    fActionQualifiedName: String;
    fControllerQualifiedClassName: String;
    fActionName: String;
    procedure Flush; virtual;
    function GetData: TMVCStringDictionary;
    procedure InternalSessionStart(var Session: TMVCWebSession);
    procedure FreeSession;
  public
    constructor Create(const AServiceContainerResolver: IMVCServiceContainerResolver; const ARequest: TWebRequest; const AResponse: TWebResponse;
      const AConfig: TMVCConfig; const ASerializers: TDictionary<string, IMVCSerializer>); overload;
    constructor Create(const AServiceContainerResolver: IMVCServiceContainerResolver; const ARequest: TMVCWebRequest; const AResponse: TMVCWebResponse;
      const AConfig: TMVCConfig; const ASerializers: TDictionary<string, IMVCSerializer>); overload;
    destructor Destroy; override;

    procedure SessionStart; virtual;
    procedure SessionStop(const ARaiseExceptionIfExpired: Boolean = True); virtual;
    { A new session id for the same session data; the old id stops working. Call it
      after a login (and after any change of privilege) against session fixation. }
    procedure SessionRegenerateId;
    procedure SetSessionFactory(const SessionFactory: TMVCWebSessionFactory);

    function SessionStarted: Boolean;
    function SessionId: string;
    function IsSessionStarted: Boolean;
    function SessionMustBeClose: Boolean;
    { True when a session factory is configured (a session middleware/filter is
      in the chain). Lets callers probe for session support without triggering
      the EMVCConfigException that GetWebSession/Session raise when none is set. }
    function HasSessionSupport: Boolean;

    property HostingFrameworkType: TMVCHostingFrameworkType read GetHostingFrameworkType;
    property LoggedUser: TMVCUser read GetLoggedUser;
    property LoggedUserExists: Boolean read GetLoggedUserExists;
    property Request: TMVCWebRequest read FRequest;
    property Response: TMVCWebResponse read FResponse;
    property Session: TMVCWebSession read GetWebSession;
    property Config: TMVCConfig read FConfig;
    property Data: TMVCStringDictionary read GetData;
    property CustomIntfObject: IInterface read GetIntfObject write SetIntfObject;
    property ParamsTable: TMVCRequestParamsTable read GetParamsTable write SetParamsTable;
    property ActionQualifiedName: String read fActionQualifiedName;
    /// <summary>
    /// The target the router found, available to the endpoint filters and to the code that runs after routing.
    /// For a controller action: its qualified class name and the method name. For a Minimal API route:
    /// an empty class name and the verb + pattern of the route.
    /// </summary>
    property ControllerQualifiedClassName: String read fControllerQualifiedClassName;
    property ActionName: String read fActionName;
    /// <summary>Called by the dispatchers once the target is known.</summary>
    procedure SetMatchedAction(const AControllerQualifiedClassName, AActionName: string);
    property ServiceContainerResolver: IMVCServiceContainerResolver read fServiceContainerResolver;
    property ViewData: TMVCViewDataObject read GetViewData;
  end;

  TMVCJSONRPCExceptionErrorInfo = record
    Code: Integer;
    Msg: string;
    Data: TValue;
  end;

  TMVCEngine = class;

  TMVCBase = class
  private
    FEngine: TMVCEngine;
    function GetEngine: TMVCEngine;
    function GetConfig: TMVCConfig;
    procedure SetEngine(const AValue: TMVCEngine);
  protected
    class function GetApplicationFileName: string; static;
    class function GetApplicationFileNamePath: string; static;
  public
    property Engine: TMVCEngine read GetEngine write SetEngine;
    property Config: TMVCConfig read GetConfig;
  end;

  TMVCResponse = class;
  TMVCErrorResponse = class;

  IMVCRenderer = interface
    ['{2FF6DAC8-2F19-4C78-B9EC-A86296847D39}']
    procedure Render(const AContent: string); overload;
    procedure Render(const AObject: TObject); overload;
    procedure Render(const AObject: TObject; const AOwns: Boolean); overload;
    procedure Render(const AObject: TObject; const AOwns: Boolean;
      const AType: TMVCSerializationType); overload;
    procedure Render(const AStatusCode: Integer; AObject: TObject; const AOwns: Boolean;
      const ASerializationAction: TMVCSerializationAction = nil); overload;
    procedure Render(const ACollection: IMVCList); overload;
    procedure Render(const ACollection: IMVCList; const AType: TMVCSerializationType); overload;
    procedure Render(const ADataSet: TDataSet;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const AIgnoredFields: TMVCIgnoredList; const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const AIgnoredFields: TMVCIgnoredList; const ANameCase: TMVCNameCase;
      const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ATextWriter: TTextWriter; const AOwns: Boolean = True); overload;
    procedure Render(const AStream: TStream; const AOwns: Boolean = True); overload;
    procedure Render(const AErrorCode: Integer; const AErrorMessage: string;
      const AErrorClassName: string = ''); overload;
    procedure Render(const AException: Exception; AExceptionItems: TList<string> = nil;
      const AOwns: Boolean = True); overload;
    procedure Render(const AResponse: TMVCResponse; const AOwns: Boolean = True); overload;
    // SSE Support
    procedure RenderSSE(const EventID: string; const EventData: string; EventName: string = '';
      const Retry: Integer = TMVCConstants.SSE_RETRY_DEFAULT);

    procedure SendStream(const AStream: TStream; const AOwns: Boolean = True;
      const ARewind: Boolean = False);
    procedure SendFile(const AFileName: string);
    procedure RenderResponseStream;
    function ResponseStream: TStringBuilder;
    procedure Redirect(const AUrl: string);
    procedure ResponseStatus(const AStatusCode: Integer; const AReasonString: string = '');
    procedure Render201Created(const Location: string = '');
    // Serializers access
    function Serializer: IMVCSerializer; overload;
    function Serializer(const AContentType: string; const ARaiseExcpIfNotExists: Boolean = True)
      : IMVCSerializer; overload;
  end;

  IMVCAuthenticationHandler = interface
    ['{19B580EA-8A47-4364-A302-EEF3C6207A9F}']
    procedure OnRequest(const AContext: TWebContext; const AControllerQualifiedClassName,
      AActionName: string; var AAuthenticationRequired: Boolean);
    procedure OnAuthentication(const AContext: TWebContext; const AUserName, APassword: string;
      AUserRoles: TList<string>; var AIsValid: Boolean;
      const ASessionData: TDictionary<string, string>);
    procedure OnAuthorization(const AContext: TWebContext; AUserRoles: TList<string>;
      const AControllerQualifiedClassName: string; const AActionName: string;
      var AIsAuthorized: Boolean);
  end;

  // std responses

  IMVCResponse = interface
    ['{9DFEC741-EE38-4AC9-9C2C-9EA0D15D08D5}']
    function GetData: TObject;
    function GetMessage: string;
    function GetStatusCode: Integer;
    function GetHeaders: TStringList;
    procedure SetData(const Value: TObject);
    procedure SetMessage(const Value: string);
    procedure SetHeaders(const Headers: TStringList);
    procedure SetObjectDictionary(const Value: IMVCObjectDictionary);
    function GetObjectDictionary: IMVCObjectDictionary;
    procedure SetStatusCode(const Value: Integer);
    function GetIgnoredList: TMVCIgnoredList;
    function HasHeaders: Boolean;
    function HasBody: Boolean;
    property StatusCode: Integer read GetStatusCode write SetStatusCode;
    property Message: string read GetMessage write SetMessage;
    property Data: TObject read GetData write SetData;
    property ObjectDictionary: IMVCObjectDictionary read GetObjectDictionary write SetObjectDictionary;
    property Headers: TStringList read GetHeaders write SetHeaders;
  end;

  TMVCRenderer = class(TMVCBase)
  strict private
    FContext: TWebContext;
    FContentCharset: string;
    FContentMediaType: String;
    FResponseStream: TStringBuilder;
    function BuiltinJSONSerializerApplies: Boolean;
  protected
    function ToMVCList(const AObject: TObject; AOwnsObject: Boolean = False): IMVCList;
    function InternalStatusCodeResponse(const StatusCode: Word; const Body: TObject; const Message: String = ''): IMVCResponse;
  public { this must be public because of entity processors }
    constructor Create; virtual;
    destructor Destroy; override;
    function GetContentType: string;
    property ContentMediaType: String read FContentMediaType;
    property ContentCharset: String read FContentCharset;
    function GetStatusCode: Integer;
    procedure SetContentType(const AValue: string);
    procedure SetStatusCode(const AValue: Integer);
    function GetContext: TWebContext;
    procedure SetContext(const Context: TWebContext);
    procedure Redirect(const AUrl: string); virtual;
    procedure ResponseStatus(const AStatusCode: Integer; const AReasonString: string = ''); virtual;
    property ContentType: string read GetContentType write SetContentType;
    class procedure InternalRenderMVCResponse(const Controller: TMVCRenderer; const MVCResponse: TMVCResponse);

    ////////////////////////////////////////////////////////////////////////////
    ///
    /// <summary>
    /// HTTP Status 201 indicates that as a result of HTTP POST request, one or more new resources have been successfully created on server.
    /// The response may contain URI in Location header field in HTTP headers list, which can have reference to the newly created resource. Also, response payload also may include an entity containing a list of resource characteristics and location(s) from which the user or user agent can choose the one most appropriate.
    /// WARNING: The origin server MUST create the resource before returning the 201 status code. If the action cannot be carried out immediately, the server SHOULD respond with 202 (Accepted) response instead.
    /// </summary>
    /// <remarks>
    /// https://restfulapi.net/http-status-201-created/
    /// </remarks>
    procedure Render201Created(const Location: string = '';
      const Reason: string = ''); virtual;


    //Response Result
    {
      BadRequestResult
      ConflictResult
      NoContentResult
      NotFoundResult
      OkResult
      UnauthorizedResult
      UnprocessableEntityResult
      UnsupportedMediaTypeResult
      ConflictResult
      InternalServerErrorResult
      RedirectResult
      StatusResponse --> Generic Status
    }

    function StatusResponse(const StatusCode: Word; const Body: TObject): IMVCResponse; overload;
    function StatusResponse(const StatusCode: Word; const Message: String): IMVCResponse; overload;
    function StatusResponse(const StatusCode: Word): IMVCResponse; overload;

    function OKResponse(const Body: TObject): IMVCResponse; overload;
    function OKResponse(const Body: IMVCObjectDictionary): IMVCResponse; overload;
    function OKResponse(const Message: String): IMVCResponse; overload;
    function OKResponse: IMVCResponse; overload;

    function NotFoundResponse(const Body: TObject): IMVCResponse; overload;
    function NotFoundResponse(const Message: String): IMVCResponse; overload;
    function NotFoundResponse: IMVCResponse; overload;

    function NotModifiedResponse: IMVCResponse;

    function NoContentResponse: IMVCResponse;

    function UnauthorizedResponse: IMVCResponse; overload;
    function UnauthorizedResponse(const Message: String): IMVCResponse; overload;

    function ForbiddenResponse: IMVCResponse; overload;
    function ForbiddenResponse(const Message: String): IMVCResponse; overload;

    function BadRequestResponse(const Error: TObject): IMVCResponse; overload;
    function BadRequestResponse: IMVCResponse; overload;
    function BadRequestResponse(const Message: String): IMVCResponse; overload;

    function UnprocessableContentResponse(const Error: TObject): IMVCResponse; overload;
    function UnprocessableContentResponse: IMVCResponse; overload;
    function UnprocessableContentResponse(const Message: String): IMVCResponse; overload;

    function CreatedResponse(const Location: string = ''; const Body: TObject = nil; const AOwns: Boolean = True): IMVCResponse; overload;
    function CreatedResponse(const Location: string; const Message: String): IMVCResponse; overload;

    function AcceptedResponse(const Location: string = ''; const Body: TObject = nil; const Message: String = ''): IMVCResponse; overload;

    function ConflictResponse: IMVCResponse;

    function RedirectResponse(Location: String; Permanent: Boolean = False; PreserveMethod: Boolean = False): IMVCResponse;

    function InternalServerErrorResponse: IMVCResponse; overload;
    function InternalServerErrorResponse(const Error: TObject): IMVCResponse; overload;
    function InternalServerErrorResponse(const Message: String): IMVCResponse; overload;

    /// <summary>
    /// Allow a server to accept a request for some other process (perhaps a batch-oriented process that is only run once per day) without requiring that the user agents connection to the server persist until the process is completed.
    /// The entity returned with this response SHOULD describe the requests current status and point to (or embed) a status monitor that can provide the user with (or without) an estimate of when the request will be fulfilled.
    /// </summary>
    /// <remarks>
    /// https://restfulapi.net/http-status-202-accepted/
    /// </remarks>
    procedure Render202Accepted(const HREF: string; const ID: string;
      const Reason: string = 'Accepted'); virtual;
    /// <summary>
    /// HTTP Status 204 (No Content) indicates that the server has successfully fulfilled the request and that there is no content to send in the response payload body. The server might want to return updated meta information in the form of entity-headers, which if present SHOULD be applied to current documents active view if any.
    /// The 204 response MUST NOT include a message-body and thus is always terminated by the first empty line after the header fields.
    /// </summary>
    procedure Render204NoContent(const Location: string = '';
      const Reason: string = ''); virtual;




    ////////////////////////////////////////////////////////////////////////////
    function Serializer: IMVCSerializer; overload;
    function Serializer(const AContentType: string;
      const ARaiseExceptionIfNotExists: Boolean = True): IMVCSerializer; overload;
    procedure SendStream(const AStream: TStream; const AOwns: Boolean = True;
      const ARewind: Boolean = False); virtual;
    procedure RenderStream(const AStream: TStream; const AOwns: Boolean = True;
      const ARewind: Boolean = False); virtual;
    procedure SendFile(const AFileName: string); virtual;
    procedure RenderFile(const AFileName: string); virtual;
    procedure RenderResponseStream; virtual;
    procedure RenderStreamed(const AStreamed: TMVCStreamedResponse);
    /// <summary>
    /// Wrap a forward-only dataset for incremental chunked streaming. Return
    /// the result from a functional action:
    ///   function GetCustomers: TMVCStreamedResponse;
    ///   begin Result := StreamDataSet(qry); end;
    /// </summary>
    function StreamDataSet(const ADataSet: TDataSet;
      const ANameCase: TMVCNameCase = ncLowerCase;
      const AOwnsDataSet: Boolean = True;
      const AIgnoredFields: TMVCIgnoredList = nil): TMVCStreamedResponse;
    /// <summary>
    /// Stream a lazily produced sequence of objects, one at a time. The engine
    /// calls ANext for the next item only after the previous one is on the
    /// socket, so the caller never builds the whole list. AOwnsItems frees
    /// each item after it is written; AOnDone runs once at the end, also when
    /// the client disconnects or an item fails (close cursors/files here).
    ///   function GetAll: TMVCStreamedResponse;
    ///   begin Result := StreamItems&lt;TCustomer&gt;(function(out AItem: TCustomer): Boolean ... end); end;
    /// The format follows the Accept header: JSON array, application/x-ndjson
    /// or text/event-stream.
    /// </summary>
    function StreamItems<T: class>(const ANext: TMVCItemSource<T>;
      const AOwnsItems: Boolean = True; const AOnDone: TProc = nil): TMVCStreamedResponse; overload;
    function StreamItems<T: class>(const AItems: IEnumerable<T>;
      const AOwnsItems: Boolean = True; const AOnDone: TProc = nil): TMVCStreamedResponse; overload;
    /// <summary>
    /// Same as StreamItems, written like a Python generator: a loop calling
    /// AYield for each item, which returns False when the client is gone.
    /// </summary>
    function StreamEach<T: class>(const AProducer: TMVCItemProducer<T>;
      const AOwnsItems: Boolean = True; const AOnDone: TProc = nil): TMVCStreamedResponse;
    function ResponseStream: TStringBuilder;
    procedure Render(const AContent: string); overload;
    procedure Render(const AStatusCode: Integer; const AContent: string); overload;
    procedure Render(const AStatusCode: Integer); overload;
    // PODO renders
    procedure Render(const AStatusCode: Integer; const AObject: TObject;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AObject: TObject;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AObject: TObject; const AOwns: Boolean;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AObject: TObject; const AOwns: Boolean;
      const AType: TMVCSerializationType;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AStatusCode: Integer; AObject: TObject; const AOwns: Boolean;
      const ASerializationAction: TMVCSerializationAction = nil; const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AObject: IInterface;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render(const AStatusCode: Integer; const AObject: IInterface;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil); overload;
    procedure Render<T: record>(const AStatusCode: Integer; var ARecord: T); overload;
    // PODOs Collection render
    procedure Render<T: class>(const ACollection: TObjectList<T>;
      const ASerializationAction: TMVCSerializationAction<T> = nil); overload;
    procedure Render<T: class>(const ACollection: TObjectList<T>; const AOwns: Boolean;
      const ASerializationAction: TMVCSerializationAction<T> = nil); overload;
    procedure Render<T: class>(const AStatusCode: Integer; const ACollection: TObjectList<T>;
      const AOwns: Boolean; const ASerializationAction: TMVCSerializationAction<T> = nil); overload;
    procedure Render<T: class>(const ACollection: TObjectList<T>; const AOwns: Boolean;
      const AType: TMVCSerializationType;
      const ASerializationAction: TMVCSerializationAction<T> = nil); overload;
    procedure Render(const ACollection: IMVCList); overload;
    procedure Render(const ACollection: IMVCList; const AType: TMVCSerializationType); overload;
    procedure Render(const ATextWriter: TTextWriter; const AOwns: Boolean = True); overload;
    procedure Render(const AStream: TStream; const AOwns: Boolean = True); overload;
    procedure RenderStatusMessage(const AStatusCode: Integer; const AReasonMessage: string = '';
      const AErrorClassName: string = ''; const ADataObject: TObject = nil; const AOwns: Boolean = True); overload;
    procedure Render(const AException: Exception; AExceptionItems: TList<string> = nil;
      const AOwns: Boolean = True); overload;
    procedure Render(const AResponse: TMVCResponse; const AOwns: Boolean = True); overload;
    // Dataset support
    procedure Render(const ADataSet: TDataSet;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const AIgnoredFields: TMVCIgnoredList; const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    procedure Render(const ADataSet: TDataSet; const AOwns: Boolean;
      const AIgnoredFields: TMVCIgnoredList; const ANameCase: TMVCNameCase;
      const ASerializationType: TMVCDatasetSerializationType;
      const ASerializationAction: TMVCDatasetSerializationAction = nil); overload;
    // SSE Support
    procedure RenderSSE(const EventID: string; const EventData: string; EventName: string = '';
      const Retry: Integer = TMVCConstants.SSE_RETRY_DEFAULT);
  end;

  TMVCSSVBeforeRenderCallback = reference to procedure(const TemplateRenderInstance: TObject);

  TMVCController = class(TMVCRenderer)
  private
    fViewModel: TMVCViewDataObject;
    fPageHeaders: TArray<String>;
    fPageFooters: TArray<String>;
    fFreeList: TObjectList<TObject>;
    function GetSession: TMVCWebSession;
    function GetViewData(const aModelName: string): TValue;
    procedure SetViewData(const aModelName: string; const Value: TValue);
    procedure InternalToFree(aObject: TObject);
  protected const
    CLIENTID_KEY = '__clientid';
  protected
    procedure MVCControllerAfterCreate; virtual;
    procedure MVCControllerBeforeDestroy; virtual;

    /// <summary>
    ///   After action execution frees all the objects added. Works only with functional actions.
    /// </summary>
    function ToFree<T: class>(aObject: T): T; overload;
    procedure ToFree(aObject: TObject); overload;

    procedure OnBeforeAction(aContext: TWebContext; const aActionName: string;
      var AHandled: Boolean); virtual;
    procedure OnAfterAction(aContext: TWebContext; const aActionName: string); virtual;

    procedure OnException(const aContext: TWebContext; const aException: Exception; var aHandled: Boolean); virtual;

    function GetClientId: string;
    function GetCurrentWebModule: TWebModule;
    function GetViewModel: TMVCViewDataObject;
    function GetRenderedView(const aViewNames: TArray<string>; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload; virtual;

    /// <summary>
    ///   Normally used in OnBeforeControllerAction to define view headers automatically used by the Page method.
    /// </summary>
    procedure SetPagesCommonHeaders(const AViewNames: TArray<string>);

    /// <summary>
    ///   Normally used in OnBeforeControllerAction to define view footers automatically used by the Page method.
    /// </summary>
    procedure SetPagesCommonFooters(const AViewNames: TArray<string>);

    function Page(const AViewNames: TArray<string>; const UseCommonHeadersAndFooters: Boolean = True; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload; deprecated 'Use RenderViews';
    function Page(const AViewName: string; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload; deprecated 'Use RenderView';

    /// <summary>
    ///   RenderTemplate renders all views concatenating them (optionally with commone headers and footers) with sensible defaults.
    /// </summary>

    function RenderViews(const AViewNames: TArray<string>; const UseCommonHeadersAndFooters: Boolean = True; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload; inline;
    /// <summary>
    ///   RenderTemplate renders a single view with sensible defaults.
    /// </summary>
    function RenderView(const AViewName: string; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload;
    function RenderView(const AViewName: string; const UseCommonHeadersAndFooters: Boolean; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback = nil): string; overload;

    /// <summary>
    /// Load mustache view located in TMVCConfigKey.ViewsPath
    /// returns the rendered views and generates output using
    /// models pushed using Push* methods.
    /// Do not use thie method directly. Use Page, instead.
    /// </summary>
    //function LoadView(const AViewNames: TArray<string>; const JSONModel: TJSONObject = nil): string; virtual;

    function SessionAs<T: TMVCWebSession>: T;
    procedure RaiseSessionExpired; virtual;

    // Avoiding mid-air collisions - support
    procedure SetETag(const Data: String; const NeedsToBeHashed: Boolean = True);
    function ETagFromString(const Data: String): String;
    function GetIfMatch(): String;
    function GetIfNoneMatch(): String;
    procedure CheckIfMatch(const Data: String);
    // END - Avoiding mid-air collisions - support

    // Properties
    property Context: TWebContext read GetContext write SetContext;
    property Session: TMVCWebSession read GetSession;
    property StatusCode: Integer read GetStatusCode write SetStatusCode;
    procedure PushObjectToView(const aModelName: string; const AModel: TObject);
      deprecated 'Use "ViewData"';

    property ViewData[const aModelName: string]: TValue read GetViewData write SetViewData;
  public
    constructor Create; virtual;
    destructor Destroy; override;

  end;

  TMVCControllerClazz = class of TMVCController;

  TMVCControllerCreateAction = reference to function: TMVCController;
  TMVCObjectCreatorDelegate = reference to function: TObject;

  TMVCControllerDelegate = class
  private
    FClazz: TMVCControllerClazz;
    FCreateAction: TMVCControllerCreateAction;
    FURLSegment: string;
  protected
    { protected declarations }
  public
    constructor Create(const AClazz: TMVCControllerClazz;
      const ACreateAction: TMVCControllerCreateAction; const AURLSegment: string = '');
    property Clazz: TMVCControllerClazz read FClazz;
    property CreateAction: TMVCControllerCreateAction read FCreateAction;
    property URLSegment: string read FURLSegment;
  end;

  TMVCStaticContents = class(TMVCController)
  private
    { private declarations }
  protected
    { protected declarations }
  public
    class procedure SendFile(const AFileName, AMediaType: string; AContext: TWebContext);
    class function IsStaticFile(const AViewPath, AWebRequestPath: string; out ARealFileName: string;
      out AIsDirectoryTraversalAttack: Boolean): Boolean;
    class function IsScriptableFile(const AStaticFileName: string;
      const AConfig: TMVCConfig): Boolean;
  end;

  /// <summary>
  /// Basis Interface for DMVC Middleware.
  /// </summary>
  IMVCMiddleware = interface
    ['{3278183A-124A-4214-AB4E-94CA4C22450D}']
    /// <summary>
    /// Procedure is called before the MVCEngine routes the request to a specific controller/method.
    /// </summary>
    /// <param name="AContext">Webcontext which contains the complete request and response of the actual call.</param>
    /// <param name="AHandled">If set to True the Request would finished. Response must be set by the implementor. Default value is False.</param>
    procedure OnBeforeRouting(AContext: TWebContext; var AHandled: Boolean);
    /// <summary>
    /// Procedure is called before the specific controller method is called.
    /// </summary>
    /// <param name="AContext">Webcontext which contains the complete request and response of the actual call.</param>
    /// <param name="AControllerQualifiedClassName">Qualified classname of the matching controller.</param>
    /// <param name="AActionName">Method name of the matching controller method.</param>
    /// <param name="AHandled">If set to True the Request would finished. Response must be set by the implementor. Default value is False.</param>
    procedure OnBeforeControllerAction(AContext: TWebContext;
      const AControllerQualifiedClassName: string; const AActionName: string;
      var AHandled: Boolean);
    /// <summary>
    /// Procedure is called after the specific controller method was called.
    /// It is still possible to cancel or to completly modifiy the request.
    /// </summary>
    /// <param name="AContext">Webcontext which contains the complete request and response of the actual call.</param>
    /// <param name="AActionName">Method name of the matching controller method.</param>
    /// <param name="AHandled">If set to True the Request would finished. Response must be set by the implementor. Default value is False.</param>
    procedure OnAfterControllerAction(AContext: TWebContext;
      const AControllerQualifiedClassName: string; const AActionName: string;
      const AHandled: Boolean);

    /// <summary>
    /// Procedure is called after the MVCEngine routes the request to a specific controller/method.
    /// </summary>
    /// <param name="AContext">Webcontext which contains the complete request and response of the actual call.</param>
    /// <param name="AHandled">If set to True the Request would finished. Response must be set by the implementor. Default value is False.</param>
    procedure OnAfterRouting(AContext: TWebContext; const AHandled: Boolean);
  end;

  /// <summary>
  /// Post-routing filter: it runs once the router has found the target (a controller action or a Minimal API
  /// route), with the controller and the action in the context (ControllerQualifiedClassName, ActionName).
  /// ANext() runs the rest: the filters that follow and then the action. A filter that does not call ANext()
  /// answers the request by returning the response to render.
  /// For a Minimal API route ANext() returns the response of the handler; for a controller action it returns
  /// nil, because the action has already written its answer to the context: to replace that answer return
  /// another response. Registered engine-wide with TMVCEngine.Use, or per route group with
  /// the Use method of the group (Minimal API).
  /// The HTTP filters (TMVCHTTPFilter) are the pre-routing counterpart: they wrap the whole dispatch, routing
  /// included, and know nothing about the target.
  /// </summary>
  TMVCEndpointFilterNext = reference to function: IMVCResponse;
  TMVCEndpointFilter = reference to function(const AContext: TWebContext;
    const ANext: TMVCEndpointFilterNext): IMVCResponse;

  /// <summary>
  /// Pre-routing filter: it wraps the whole request, routing and the action included. The code before ANext()
  /// runs before anything else, the code after it runs when the answer is complete (the action has run and has
  /// written its response, the classic middleware have run their hooks). A filter that does not call ANext()
  /// answers the request by itself. A filter knows the request and the response, not the target: for that see
  /// the endpoint filters (TMVCEndpointFilter), which run after routing.
  /// Registered engine-wide with TMVCEngine.Use: the first registered is the outermost, and all of them
  /// wrap the classic middleware whatever the order of registration.
  /// </summary>
  TMVCHTTPFilterNext = reference to procedure;
  TMVCHTTPFilter = reference to procedure(const AContext: TWebContext;
    const ANext: TMVCHTTPFilterNext);

  /// <summary>
  /// Filters that go together (the HTTP and the endpoint part of an authentication mechanism, for example),
  /// registered with one Use. TMVCEngine.Use appends the HTTP filters to the HTTP chain and the endpoint filters
  /// to the engine-wide endpoint chain, each list in its order. The Use of a Minimal API route group puts the
  /// endpoint filters on the group and the HTTP filters on the engine, once whatever the number of groups. The
  /// same bundle cannot go both engine-wide and on a group, nor twice engine-wide, nor on a group and on a group
  /// nested in it; a bundle with HTTP filters only (FileServerBundle) goes on the engine, on a group it raises.
  /// Build one with TMVCFilterBundle.
  /// </summary>
  IMVCFilterBundle = interface
    ['{35D2589D-F40A-426D-925F-87A7722A88C8}']
    function HTTPFilters: TArray<TMVCHTTPFilter>;
    function EndpointFilters: TArray<TMVCEndpointFilter>;
  end;

  TMVCFilterBundle = class(TInterfacedObject, IMVCFilterBundle)
  private
    fHTTPFilters: TArray<TMVCHTTPFilter>;
    fEndpointFilters: TArray<TMVCEndpointFilter>;
  public
    constructor Create(const AHTTPFilters: TArray<TMVCHTTPFilter>;
      const AEndpointFilters: TArray<TMVCEndpointFilter>);
    function HTTPFilters: TArray<TMVCHTTPFilter>;
    function EndpointFilters: TArray<TMVCEndpointFilter>;
  end;

  // E is never nil: a route that does not exist is an EMVCException with HTTPStatusCode 404.
  // SelectedController is nil when no controller was selected (route not found, HTTP filters, Minimal API).
  TMVCExceptionHandlerProc = reference to procedure(E: Exception;
    SelectedController: TMVCController; WebContext: TWebContext; var ExceptionHandled: Boolean);

  TMVCExceptionHandlerOption  = (ehShowDetails);
  TMVCExceptionHandlerOptions = set of TMVCExceptionHandlerOption;

  TMVCRouterLogState = (rlsRouteFound, rlsRouteNotFound);
  TMVCRouterLogHandlerProc = reference to procedure(const RouterLogState: TMVCRouterLogState; const WebContext: TWebContext);
  TMVCJSONRPCExceptionHandlerProc = reference to procedure(E: Exception;
    { SelectedController: TMVCController; //YAGNI }
    WebContext: TWebContext;
    var ErrorInfo: TMVCJSONRPCExceptionErrorInfo;
    var ExceptionHandled: Boolean);
  TWebContextCreateEvent = reference to procedure(const AContext: TWebContext);
  TWebContextDestroyEvent = reference to procedure(const AContext: TWebContext);

  TMVCEngine = class(TComponent)
  private const
    ALLOWED_TYPED_ACTION_PARAMETERS_TYPES =
      'Integer, Int64, Single, Double, Extended, Boolean, TDate, TTime, TDateTime, String and TGUID';
  private
    fViewEngineClass: TMVCViewEngineClass;
    fWebModule: TWebModule;
    fConfig: TMVCConfig;
    fConfigCache_MaxRequestSize: Int64;
    fConfigCache_ExposeServerSignature: Boolean;
    fConfigCache_ServerSignature: string;
    fConfigCache_ExposeXPoweredBy: Boolean;
    fConfigCache_DefaultContentType: String;
    fConfigCache_DefaultContentCharset: String;
    fConfigCache_PathPrefix: String;
    fConfigCache_UseViewCache: Boolean;
    fSerializers: TDictionary<string, IMVCSerializer>;
    // The built-in application/json serializer, and whether it is the one stored for application/json now. The
    // renderer's fast paths write JSON directly, without asking a serializer: they are on only while this is True,
    // so a serializer the user registered (AddSerializer or the public Serializers dictionary) always wins
    fBuiltinJSONSerializer: IMVCSerializer;
    // the same instance as a TObject (hard cast, no lookup) and the count of its type serializers
    // when it was created: see BuiltinJSONSerializerApplies
    fBuiltinJSONSerializerObj: TObject;
    fBuiltinTypeSerializersBaseline: Integer;
    fJSONSerializerIsBuiltin: Boolean;
    fMiddlewares: TList<IMVCMiddleware>;
    fControllers: TObjectList<TMVCControllerDelegate>;
    { [PERF] Engine-owned route table. Declared as TObject so the class
      definition stays in MVCFramework.pas interface (MVCFramework.Router
      would otherwise be needed here and introduce a cyclic interface
      dependency). Cast to TMVCRouteTable at every use site in the
      implementation. }
    fRouteTable: TObject;
    fSavedOnBeforeDispatch: THTTPMethodEvent;
    fOnException: TMVCExceptionHandlerProc;
    fOnRouterLog: TMVCRouterLogHandlerProc;
    fWebContextCreateEvent: TWebContextCreateEvent;
    fWebContextDestroyEvent: TWebContextDestroyEvent;
    fEndpointFilters: TArray<TMVCEndpointFilter>;
    fHTTPFilters: TArray<TMVCHTTPFilter>;
    // the bundles whose HTTP part is on the engine, by where they were used
    fEngineBundles: TArray<IMVCFilterBundle>;
    fGroupBundles: TArray<IMVCFilterBundle>;
  private type
    TMVCBundleScope = (bsEngine, bsGroup); // where Use puts the endpoint part of a bundle
  private
    function RegisterBundle(const ABundle: IMVCFilterBundle; const AScope: TMVCBundleScope): TArray<TMVCEndpointFilter>;
    procedure FillActualParamsForAction(const ASelectedController: TMVCController;
      const AContext: TWebContext; const AActionFormalParams: TArray<TRttiParameter>;
      const AActionName: string; var AActualParams: TArray<TValue>; out ABodyParameter: TObject);
    procedure RegisterDefaultsSerializers;
    procedure SerializersChanged(Sender: TObject; const Item: IMVCSerializer; Action: TCollectionNotification);
    function GetViewEngineClass: TMVCViewEngineClass;
    procedure HandleDefaultValueForInjectedParameter(var InjectedParamValue: String;
      const InjectableParamAttribute: MVCInjectableParamAttribute);
    function ErrorViewExists(const AContext: TWebContext; const AViewName: string): Boolean;
    // the answer to an exception of the request: the dispatcher passes the controller of the action, if any; the
    // HTTP filters, outside of it, nil
    procedure HandleDispatchException(const AException: Exception; const ASelectedController: TMVCController;
      const AContext: TWebContext);
  protected
    procedure DoWebContextCreateEvent(const AContext: TWebContext); inline;
    procedure DoWebContextDestroyEvent(const AContext: TWebContext); inline;
    function GetActualParam(const AFormalParam: TRttiParameter; const AStringValue: String): TValue;
    function GetActualParamMulti(const AFormalParam: TRttiParameter; const AStringMultiValue: TArray<String>): TValue;
    function CustomExceptionHandling(const Ex: Exception; const ASelectedController: TMVCController;
      const AContext: TWebContext): Boolean;
    procedure ConfigDefaultValues; virtual;
    procedure SaveCacheConfigValues;
    procedure LoadSystemControllers; virtual;
    procedure FixUpWebModule;
    procedure ExecuteBeforeRoutingMiddleware(const AContext: TWebContext; var AHandled: Boolean);
    procedure ExecuteBeforeControllerActionMiddleware(const AContext: TWebContext;
      const AControllerQualifiedClassName: string; const AActionName: string;
      var AHandled: Boolean);
    procedure ExecuteAfterControllerActionMiddleware(const AContext: TWebContext;
      const AControllerQualifiedClassName: string; const AActionName: string;
      const AHandled: Boolean);
    procedure ExecuteAfterRoutingMiddleware(const AContext: TWebContext; const AHandled: Boolean);
    procedure DefineDefaultResponseHeaders(const AContext: TWebContext);
    procedure OnBeforeDispatch(ASender: TObject; ARequest: TWebRequest; AResponse: TWebResponse;
      var AHandled: Boolean); virtual;
    procedure ResponseErrorPage(const AException: Exception; const ARequest: TWebRequest;
      const AResponse: TWebResponse); virtual;
    function ExecuteAction(const ASender: TObject; const ARequest: TWebRequest;
      const AResponse: TWebResponse): Boolean; virtual;
    function InternalExecuteAction(const AContext: TWebContext; AParamsTable: TMVCRequestParamsTable;
      const AStopWatch: TStopWatch): Boolean;
    /// <summary>The request itself: middleware hooks, routing, the controller action, the end of the
    /// request. InternalExecuteAction runs it inside the HTTP filters, if there are any.</summary>
    function DispatchRequest(const AContext: TWebContext; AParamsTable: TMVCRequestParamsTable;
      const AStopWatch: TStopWatch): Boolean;
    function CreateControllerWithDependencies(
      const Context: TWebContext;
      const ControllerClass: TMVCControllerClazz;
      const ConstructorMethod: TRttiMethod): TMVCController;
  public
    class function ExtractSessionIdFromWebRequest(const AWebRequest: TWebRequest; out SessionCookieMustSent: Boolean): string; overload; static;
    class function ExtractSessionIdFromRequest(const ARequest: TMVCWebRequest; out SessionCookieMustSent: Boolean): string; static;
    class procedure ClearSessionCookiesAlreadySet(const ACookies: TCookieCollection); static;
  public
    constructor Create(const AWebModule: TWebModule; const AConfigAction: TProc<TMVCConfig> = nil); reintroduce; overload;
    constructor Create(const AConfigAction: TProc<TMVCConfig> = nil); reintroduce; overload;
    /// <summary>
    /// Engine wired to a TWebModule (WebBroker mode). Lifecycle managed by
    /// the WebModule (engine becomes a child component).
    /// Class function (not constructor) to avoid C++ binding ambiguity
    /// with the underlying Create overloads — same call-site syntax.
    /// </summary>
    class function CreateForWebBroker(const AWebModule: TWebModule;
      const AConfigAction: TProc<TMVCConfig> = nil): TMVCEngine; static;
    /// <summary>
    /// For TMVCIndyServer and TMVCHttpSysServer use the standalone
    /// Create(AConfigAction) constructor directly. No TWebModule is
    /// involved: HandleRequest is driven by the server adapter. The
    /// transport choice is expressed at the server side via
    /// TMVCServerFactory.CreateIndyDirect / CreateHttpSys.
    /// </summary>
    destructor Destroy; override;

    { webcontext events}
    procedure OnWebContextCreate(const WebContextCreateEvent: TWebContextCreateEvent);
    procedure OnWebContextDestroy(const WebContextDestroyEvent: TWebContextDestroyEvent);
    { end - webcontext events}

    function Serializer(const AContentType: string; const ARaiseExceptionIfNotExists: Boolean = True): IMVCSerializer;
    function AddSerializer(const AContentType: string; const ASerializer: IMVCSerializer)
      : TMVCEngine;
    function AddMiddleware(const AMiddleware: IMVCMiddleware): TMVCEngine;
    function AddController(const AControllerClazz: TMVCControllerClazz;
      const AURLSegment: string = ''): TMVCEngine; overload;
    function RegisterRoute(const AURLSegment: string; const AControllerClazz: TMVCControllerClazz): TMVCEngine;
    function AddController(const AControllerClazz: TMVCControllerClazz;
      const ACreateAction: TMVCControllerCreateAction; const AURLSegment: string = '')
      : TMVCEngine; overload;
    function PublishObject(const AObjectCreatorDelegate: TMVCObjectCreatorDelegate;
      const AURLSegment: string; ExceptionHandler: TMVCJSONRPCExceptionHandlerProc = nil): TMVCEngine;
    function SetViewEngine(const AViewEngineClass: TMVCViewEngineClass): TMVCEngine;
    function SetExceptionHandler(const AExceptionHandlerProc: TMVCExceptionHandlerProc): TMVCEngine;
    function HandleException(const E: Exception; const AContext: TWebContext): Boolean;
    function UseExceptionHandler(const AErrorViewName: string = 'error';
      const AAppName: string = '';
      const AOptions: TMVCExceptionHandlerOptions = []): TMVCEngine;
    /// <summary>
    /// Registers a post-routing filter for every route the router finds: controller actions and Minimal API
    /// routes. The first registered is the outermost; the filters of a Minimal API group run inside them.
    /// Register the filters at startup, before the first request. See TMVCEndpointFilter.
    /// A filter function without arguments needs its brackets: Use(AuthorizeEndpointFilter()).
    /// </summary>
    function Use(const AFilter: TMVCEndpointFilter): TMVCEngine; overload;
    /// <summary>
    /// Registers a pre-routing filter that wraps every request, whatever it ends up in: a controller action, a
    /// Minimal API route, a classic middleware that answers by itself, a 404. The first registered is the
    /// outermost. Register the filters at startup, before the first request. See TMVCHTTPFilter.
    /// A filter function without arguments needs its brackets: Use(ETagHTTPFilter()).
    /// </summary>
    function Use(const AFilter: TMVCHTTPFilter): TMVCEngine; overload;
    /// <summary>
    /// Registers the HTTP filters and the endpoint filters of a bundle, each list in its order, where the call
    /// is. An empty bundle does nothing. Raises EMVCConfigException if the bundle is nil, or already used here
    /// or on a Minimal API route group. See IMVCFilterBundle.
    /// </summary>
    function Use(const ABundle: IMVCFilterBundle): TMVCEngine; overload;
    /// <summary>
    /// Internal, for the Use of a Minimal API route group (MVCFramework.MinimalAPI): registers the HTTP part of
    /// ABundle on the engine, once whatever the number of groups, and returns the endpoint part for the group;
    /// raises EMVCConfigException when the bundle has no endpoint part. Call AGroup.Use(ABundle) instead.
    /// </summary>
    function UseBundleOnGroup(const ABundle: IMVCFilterBundle): TArray<TMVCEndpointFilter>;
    /// <summary>
    /// The bundles registered with Use: the engine-wide ones, then those of the Minimal API route groups (their
    /// HTTP part is on the engine too). For a filter that describes the others, such as the Swagger document.
    /// </summary>
    function FilterBundles: TArray<IMVCFilterBundle>;

    procedure SendHTTPStatus(const AContext: TWebContext; const HTTPStatusCode: Integer;
      const AReasonString: string = ''; const AClassName: string = '');

    function HandleRequest(const ARequest: TMVCWebRequest; const AResponse: TMVCWebResponse): Boolean; virtual;

    property ViewEngineClass: TMVCViewEngineClass read GetViewEngineClass;
    property WebModule: TWebModule read FWebModule;
    property Config: TMVCConfig read FConfig;
    /// <summary>max_request_size, already parsed. The config is frozen once the
    /// engine is built, so a host adapter can read this instead of looking the
    /// key up and parsing it again on every request.</summary>
    property MaxRequestSize: Int64 read FConfigCache_MaxRequestSize;
    property Middlewares: TList<IMVCMiddleware> read FMiddlewares;
    property EndpointFilters: TArray<TMVCEndpointFilter> read fEndpointFilters;
    property HTTPFilters: TArray<TMVCHTTPFilter> read fHTTPFilters;
    property Controllers: TObjectList<TMVCControllerDelegate> read FControllers;
    property Serializers: TDictionary<string, IMVCSerializer> read FSerializers;
    property OnRouterLog: TMVCRouterLogHandlerProc read fOnRouterLog write fOnRouterLog;
  end;

  TMVCErrorResponseItem = class
  private
    FMessage: string;
  protected
    { protected declarations }
  public
    constructor Create(const AMessage: string = '');
    property message: string read FMessage write FMessage;
  end;

  TMVCBaseResponse = class abstract (TInterfacedObject, IMVCResponse)
  protected
    function GetMessage: string;virtual; abstract;
    function GetData: TObject; virtual; abstract;
    function GetObjectDictionary: IMVCObjectDictionary; virtual; abstract;
    function GetHeaders: TStringList; virtual; abstract;
    procedure SetMessage(const Value: string); virtual; abstract;
    procedure SetData(const Value: TObject); virtual; abstract;
    procedure SetObjectDictionary(const Value: IMVCObjectDictionary); virtual; abstract;
    procedure SetHeaders(const Headers: TStringList); virtual; abstract;
    function GetStatusCode: Integer; virtual; abstract;
    procedure SetStatusCode(const Value: Integer); virtual; abstract;
    function GetReasonString: string; virtual; abstract;
    procedure SetReasonString(const Value: string); virtual; abstract;
    function GetIgnoredList: TMVCIgnoredList; virtual; abstract;
    function HasHeaders: Boolean; virtual; abstract;
    function HasBody: Boolean; virtual; abstract;
  public
    constructor Create; virtual;
  end;

  TMVCResponse = class(TMVCBaseResponse)
  private
    fStatusCode: Integer;
    fMessage: string;
    fData: TObject;
    fObjectDictionary: IMVCObjectDictionary;
    fHeaders: TStringList;
    fReasonString: String;
    fOwnsData: Boolean;
    procedure SetOwnsData(const Value: Boolean);
  protected
    function GetData: TObject; override;
    function GetMessage: string; override;
    function GetStatusCode: Integer; override;
    function GetObjectDictionary: IMVCObjectDictionary; override;
    procedure SetData(const Value: TObject); override;
    procedure SetMessage(const Value: string); override;
    procedure SetStatusCode(const Value: Integer); override;
    procedure SetObjectDictionary(const Value: IMVCObjectDictionary); override;
    function GetReasonString: string; override;
    procedure SetReasonString(const Value: string); override;
    procedure SetHeaders(const Value: TStringList); override;
    function GetHeaders: TStringList; override;
    //do not expose this property through interface
    property OwnsData: Boolean read fOwnsData write SetOwnsData;
  protected
    function HasHeaders: Boolean; override;
    function HasBody: Boolean; override;
  public
    constructor Create; overload; virtual;
    constructor Create(const StatusCode: Integer; const Message: String); overload;
    destructor Destroy; override;
    function GetIgnoredList: TMVCIgnoredList; override;
    [MVCDoNotSerialize]
    property StatusCode: Integer read GetStatusCode write SetStatusCode;
    [MVCDoNotSerialize]
    property Headers: TStringList read GetHeaders write SetHeaders;
    [MVCSwagJsonSchemaField(stString, 'message', 'Message', False)]
    property Message: string read GetMessage write SetMessage;
    [MVCSwagJsonSchemaField(stObject, 'data', 'Data Object', False)]
    property Data: TObject read GetData write SetData;
    property ObjectDictionary: IMVCObjectDictionary read GetObjectDictionary write SetObjectDictionary;
  end;

  // Response carrying a pre-rendered HTML body. The render pipeline
  // (TMVCRenderer.InternalRenderMVCResponse) detects this subclass and writes
  // the body raw with Content-Type text/html; charset=utf-8, instead of
  // JSON-serializing the standard TMVCResponse fields. Used by the
  // minimal-API RenderView / RenderViews helpers so that HTML handlers can
  // return an IMVCResponse with the same ergonomics as JSON handlers
  // (StatusCode setter, Headers, etc.).
  TMVCHTMLResponse = class(TMVCResponse)
  strict private
    fHTMLBody: string;
  protected
    function HasBody: Boolean; override;
  public
    property HTMLBody: string read fHTMLBody write fHTMLBody;
  end;

  // RFC 7807 body built by ProblemDetails: Data (a TJsonObject) is the whole
  // response body, sent as application/problem+json without the "data" wrapper.
  TMVCProblemDetailsResponse = class(TMVCResponse)
  end;

  TMVCErrorResponse = class(TMVCResponse)
  private
    fClassname: string;
    fItems: TObjectList<TMVCErrorResponseItem>;
    fAppErrorCode: Integer;
    fDetailedMessage: string;
    procedure SetAppErrorCode(const Value: Integer);
  public
    constructor Create; overload; override;
    constructor Create(const AStatusCode: Integer; const AMessage: String); overload;
    destructor Destroy; override;
    function GetIgnoredList: TMVCIgnoredList; override;
    property Classname: string read fClassname write fClassname;
    [MVCSwagJsonSchemaField(stString, 'detailmessage', 'Detailed error message', False)]
    property DetailedMessage: string read fDetailedMessage write fDetailedMessage;
    [MVCSwagJsonSchemaField(stInt64, 'apperrorcode', 'Application specific error code', False)]
    property AppErrorCode: Integer read fAppErrorCode write SetAppErrorCode;
    [MVCListOf(TMVCErrorResponseItem)]
    [MVCSwagJsonSchemaField(stArray, 'items', 'Detailed items error', False, True)]
    property Items: TObjectList<TMVCErrorResponseItem> read fItems;
  end;

  // end - std responses


  TMVCBaseViewEngine = class(TMVCBase)
  private
    FViewName: string;
    FWebContext: TWebContext;
    FViewModel: TMVCViewDataObject;
    FContentType: string;
    FOutput: string;
    FController: TMVCController;
  protected
    FViewPath: string;
    FDefaultViewFileExtension: string;
    FUseViewCache: Boolean;
    FBeforeRenderCallback: TMVCSSVBeforeRenderCallback;
    function GetRealFileName(const AViewName: string; out ActualCalculatedFileName: String): string; virtual;
    function IsCompiledVersionUpToDate(const AFileName, ACompiledFileName: string): Boolean; virtual; abstract;
  public
    constructor Create(
      const AEngine: TMVCEngine;
      const AWebContext: TWebContext;
      const AController: TMVCController;
      const AViewModel: TMVCViewDataObject;
      const AContentType: string); overload; virtual;
    destructor Destroy; override;

    procedure Execute(const ViewName: string; const Builder: TStringBuilder); virtual; abstract;

    property ViewName: string read FViewName;
    property WebContext: TWebContext read FWebContext;
    property ViewModel: TMVCViewDataObject read FViewModel;
    property ContentType: string read FContentType;
    property Output: string read FOutput;
  end;

function IsShuttingDown: Boolean;
procedure EnterInShutdownState;

/// <summary>
/// Produces a new session id: the letters DT followed by the hex digits of
/// three GUIDs, which is the shape IsValidSessionID accepts.
/// </summary>
function GenerateSessionID: string;

/// <summary>
/// The message that may be sent to the client for AException.
/// Only the framework's own exceptions carry text written for a client; the
/// message of anything else is internal (a FireDAC error carries the whole SQL
/// statement, an IO error a server-side absolute path). A DEBUG build keeps the
/// real message, because that build is not facing the internet.
/// </summary>
function MVCClientSafeExceptionMessage(const AException: Exception): string;
{Renders a verb set the way MVCHTTPMethodsAsString does: 'httpGET,httpPOST', or 'any' when empty}
function MVCHTTPMethodsToString(const AMVCHTTPMethods: TMVCHTTPMethods): string;
function GetErrorPageHandler(const ErrorPageURL: String): TMVCExceptionHandlerProc;

type
  IMVCResponseBuilder = interface
    ['{10210D72-AFAE-4919-936D-EB08AA16C01C}']
    function StatusCode(const StatusCode: Integer): IMVCResponseBuilder;
    function Header(const Name: String; const Value: String): IMVCResponseBuilder;
    function Body(const Data: TObject; const Owns: Boolean = True): IMVCResponseBuilder; overload;
    function Body(const Message: String): IMVCResponseBuilder; overload;
    function Body(const ObjDictionary: IMVCObjectDictionary): IMVCResponseBuilder; overload;
    function Build: IMVCResponse;
  end;

function MVCResponseBuilder: IMVCResponseBuilder;

// ---------------------------------------------------------------------------
// Standalone response helpers — short idiomatic names callable from anywhere
// (no controller/renderer instance needed). The TMVCRenderer.OkResponse /
// CreatedResponse / etc. methods delegate to these so there is a single
// source of truth for response construction.
// ---------------------------------------------------------------------------

function Ok: IMVCResponse; overload;
function Ok(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function Ok(const Message: string): IMVCResponse; overload;

function Created(const Location: string = ''; const Message: string = ''): IMVCResponse; overload;
function Created(const Location: string; const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;

function NoContent: IMVCResponse;

function NotFound: IMVCResponse; overload;
function NotFound(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function NotFound(const Message: string): IMVCResponse; overload;

function BadRequest: IMVCResponse; overload;
function BadRequest(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function BadRequest(const Message: string): IMVCResponse; overload;

function Unauthorized: IMVCResponse; overload;
function Unauthorized(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function Unauthorized(const Message: string): IMVCResponse; overload;

function Forbidden: IMVCResponse; overload;
function Forbidden(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function Forbidden(const Message: string): IMVCResponse; overload;

function Conflict: IMVCResponse; overload;
function Conflict(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function Conflict(const Message: string): IMVCResponse; overload;

function UnsupportedMediaType: IMVCResponse; overload;
function UnsupportedMediaType(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function UnsupportedMediaType(const Message: string): IMVCResponse; overload;

function UnprocessableEntity: IMVCResponse; overload;
function UnprocessableEntity(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function UnprocessableEntity(const Message: string): IMVCResponse; overload;

function InternalServerError: IMVCResponse; overload;
function InternalServerError(const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;
function InternalServerError(const Message: string): IMVCResponse; overload;

function Accepted(const Location: string = ''; const Message: string = ''): IMVCResponse; overload;
function Accepted(const Location: string; const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;

function NotModified: IMVCResponse;

// Redirect responses.
//   Default: 302 Found (browsers may switch to GET on the new location —
//   the long-standing legacy behavior).
//
// Permanent / PreserveMethod combinations:
//   (False, False) -> 302 Found             temporary, method MAY change
//   (False, True ) -> 307 Temporary Redirect temporary, method MUST be preserved
//   (True,  False) -> 301 Moved Permanently  permanent, method MAY change
//   (True,  True ) -> 308 Permanent Redirect permanent, method MUST be preserved
function Redirect(const Location: string): IMVCResponse; overload;
function Redirect(const Location: string; const Permanent: Boolean;
  const PreserveMethod: Boolean = False): IMVCResponse; overload;
function Redirect(const Location: string; const StatusCode: Word): IMVCResponse; overload;

function Status(const StatusCode: Word): IMVCResponse; overload;
function Status(const StatusCode: Word; const Message: string): IMVCResponse; overload;
function Status(const StatusCode: Word; const Body: TObject; const Owns: Boolean = True): IMVCResponse; overload;

// RFC 7807 problem-details response. Body shape is the standard
// {type, title, status, detail, instance} JSON object, sent as
// application/problem+json (RFC 9457, formerly RFC 7807) without the
// "data" wrapper.
function ProblemDetails(const StatusCode: Word; const Title: string;
  const Detail: string = ''; const Instance: string = ''): IMVCResponse;

// Standard reason phrase for the most common HTTP status codes. Used as
// the default ProblemDetails 'title' when an exception bubbles up.
function ReasonPhraseFor(const StatusCode: Word): string;

implementation

uses
  IdURI,
  IdStack,
  sqids,
  System.SysConst,
  MVCFramework.SysControllers,
  MVCFramework.Serializer.JsonDataObjects,
  MVCFramework.Serializer.Streaming,
  MVCFramework.Serializer.Streaming.DataSet,
  MVCFramework.Serializer.Streaming.Items,
  MVCFramework.JSONRPC,
  MVCFramework.Router,
  MVCFramework.Rtti.Utils,
  MVCFramework.Serializer.HTML,
  MVCFramework.Serializer.Abstract,
  MVCFramework.Utils,
  MVCFramework.Serializer.Text,
  MVCFramework.Serializer.URLEncoded,
  MVCFramework.Validation,
  MVCFramework.WebBroker.Request,
  MVCFramework.WebBroker.Response;

var
  gIsShuttingDown: Boolean = False;
  gHostingFramework: TMVCHostingFrameworkType = hftUnknown;
  gEncodingUTF8: TEncoding;


type
  EMVCResponseBuilderException = class(EMVCException)

  end;

  TMVCResponseBuilder = class sealed(TInterfacedObject, IMVCResponseBuilder)
  private
    fBuilt: Boolean;
    fHeaders: TStringList;
    fOwnsData: Boolean;
  protected
    fStatusCode: Integer;
    fMessage: String;
    fData: TObject;
    fObjectDict: IMVCObjectDictionary;
    function HasHeaders: Boolean;
    function StatusCode(const StatusCode: Integer): IMVCResponseBuilder;
    function Message(const Message: String): IMVCResponseBuilder;
    function Body(const Data: TObject; const Owns: Boolean): IMVCResponseBuilder; overload;
    function Body(const MessageText: String): IMVCResponseBuilder; overload;
    function Body(const ObjDictionary: IMVCObjectDictionary): IMVCResponseBuilder; overload;
    function Header(const Name: String; const Value: String): IMVCResponseBuilder;
    function Build: IMVCResponse;
  public
    constructor Create; virtual;
    destructor Destroy; override;
  end;


function IsShuttingDown: Boolean;
begin
  Result := gIsShuttingDown;
end;

procedure EnterInShutdownState;
begin
  gIsShuttingDown := True;
end;


function MVCClientSafeExceptionMessage(const AException: Exception): string;
begin
{$IFDEF DEBUG}
  Result := AException.Message;
{$ELSE}
  if AException is EMVCException then
    Result := AException.Message
  else
    Result := 'Internal server error';
{$ENDIF}
end;

function GenerateSessionID: string;
begin
  Result := StringReplace(StringReplace(StringReplace(
    'DT' + GUIDToString(TGUID.NewGuid) + GUIDToString(TGUID.NewGuid) + GUIDToString(TGUID.NewGuid),
    '}', '', [rfReplaceAll]),
    '{', '', [rfReplaceAll]),
    '-', '', [rfReplaceAll]);
end;

function GetErrorPageHandler(const ErrorPageURL: String): TMVCExceptionHandlerProc;
begin
  Result := procedure(E: Exception; SelectedController: TMVCController; WebContext: TWebContext; var ExceptionHandled: Boolean)
            var
              lRedirectionURL: String;
              lClassName, lMessage: String;
            begin
              // Same rule as TMVCRenderer.Render(AException): outside DEBUG no class
              // name and no internal message (SQL, paths) in the body or the URL.
              {$IFDEF DEBUG}
              lClassName := E.ClassName;
              {$ELSE}
              lClassName := '';
              {$ENDIF}
              lMessage := MVCClientSafeExceptionMessage(E);
              if E is EMVCException then
              begin
                WebContext.Response.Content :=
                  Format('HTTP %d - %s: %s', [EMVCException(E).HTTPStatusCode, lClassName, lMessage]);
              end
              else
              begin
               WebContext.Response.Content :=
                  Format('HTTP %d - %s: %s', [HTTP_STATUS.InternalServerError, lClassName, lMessage]);
              end;
              WebContext.Response.StatusCode := HTTP_STATUS.Found;
              lRedirectionURL := ErrorPageURL + '?class=' + URLEncode(lClassName) + '&error=' + URLEncode(lMessage);
              WebContext.Response.SetCustomHeader('location', lRedirectionURL);
              ExceptionHandled := True;
            end;
end;

function GetRequestShortDescription(const AWebRequest: TWebRequest): String; overload;
begin
  Result := Format('%s %s%s', [AWebRequest.Method, AWebRequest.PathInfo,
    IfThen(AWebRequest.Query = '', '', '?' + AWebRequest.Query)]);
end;

function GetRequestShortDescription(const AWebRequest: TMVCWebRequest): String; overload;
begin
  Result := Format('%s %s%s', [AWebRequest.HTTPMethodAsString, AWebRequest.PathInfo,
    IfThen(AWebRequest.QueryString = '', '', '?' + AWebRequest.QueryString)]);
end;

{ MVCHTTPMethodsAttribute }

constructor MVCHTTPMethodsAttribute.Create(const AMVCHTTPMethods: TMVCHTTPMethods);
begin
  inherited Create;
  FMVCHTTPMethods := AMVCHTTPMethods;
end;

function MVCHTTPMethodsAttribute.GetMVCHTTPMethodsAsString: string;
begin
  Result := MVCHTTPMethodsToString(FMVCHTTPMethods);
end;

function MVCHTTPMethodsToString(const AMVCHTTPMethods: TMVCHTTPMethods): string;
var
  I: TMVCHTTPMethodType;
begin
  Result := '';

  for I := low(TMVCHTTPMethodType) to high(TMVCHTTPMethodType) do
    if I in AMVCHTTPMethods then
      Result := Result + ',' + GetEnumName(TypeInfo(TMVCHTTPMethodType), Ord(I));

  if Result <> EmptyStr then
    Result := Result.Remove(0, 1)
  else
    Result := 'any';
end;

{ MVCStringAttribute }

constructor MVCStringAttribute.Create(const AValue: string);
begin
  inherited Create;
  FValue := AValue;
end;

{ MVCInjectableParamAttribute }

constructor MVCInjectableParamAttribute.Create(const AParamName: string;
  const DefaultAsString: string);
begin
  Create(AParamName);
  FCanBeUsedADefaultValue := True;
  FDefaultValueAsString := DefaultAsString;
end;

constructor MVCInjectableParamAttribute.Create(const AParamName: string);
begin
  inherited Create;
  FParamName := AParamName;
  FCanBeUsedADefaultValue := False;
end;

constructor MVCInjectableParamAttribute.Create(const AParamName: string;
  const DefaultAsInteger: Int64);
begin
  Create(AParamName, DefaultAsInteger.ToString);
end;

constructor MVCInjectableParamAttribute.Create(const AParamName: string;
  const DefaultAsBoolean: Boolean);
begin
  Create(AParamName, iif(DefaultAsBoolean,'true','false'));
end;

{ MVCProducesAttribute }

constructor MVCProducesAttribute.Create(const AValue, ACharset: string);
begin
  Create(AValue);
  FCharset := ACharset;
end;

constructor MVCProducesAttribute.Create(const AValue: string);
begin
  inherited Create(AValue);
  FCharset := TMVCCharset.UTF_8;
end;

{ MVCPathAttribute }

constructor MVCPathAttribute.Create(const APath: string);
begin
  inherited Create;
  FPath := APath;
end;

constructor MVCResponseAttribute.Create(inStatusCode: Integer; const inDescription: string;
  inResponseClass: TClass);
begin
  FStatusCode := inStatusCode;
  FDescription := inDescription;
  FResponseClass := inResponseClass;
end;

{ MVCResponseListAttribute }

constructor MVCResponseListAttribute.Create(inStatusCode: Integer; const inDescription: string;
  inResponseClass: TClass);
begin
  FStatusCode := inStatusCode;
  FDescription := inDescription;
  FResponseClass := inResponseClass;
end;

{ MVCStringEnumAttribute }

constructor MVCStringEnumAttribute.Create(const enumValue: string);
begin
  fValues := enumValue;
end;

{ TMVCWebRequest }

function TMVCWebRequest.AcceptHTML: boolean;
begin
  Result := CanAcceptMediaType(TMVCMediaType.TEXT_HTML);
end;

function TMVCWebRequest.BestAccept: string;
begin
  if Accept.Contains(',') then
  begin
    Result := Accept.Split([','])[0];
  end
  else
  begin
    Result := Accept;
  end;
end;

function TMVCWebRequest.Body: string;
var
  lEncoding: TEncoding;
  lFreeEncoding: Boolean;
begin
  if (FBody = EmptyStr) then
  begin
    if (FCharset = EmptyStr) or SameText(FCharset, TMVCCharSet.UTF_8) or SameText(FCharset, TMVCCharSet.UTF_8_WITHOUT_DASH) then
    begin
      lFreeEncoding := False;
      FCharset := TMVCCharSet.UTF_8;
      lEncoding := gEncodingUTF8; //utf-8 is the most used encoding, we have a global instance
    end
    else
    begin
      lFreeEncoding := True;
      lEncoding := TEncoding.GetEncoding(FCharset);
    end;

    try
      DoReadTotalContent; // Ensures full content is read (needed for ISAPI on Berlin+)
      try
        FBody := lEncoding.GetString(DoGetRawContent);
      except
        on E: EEncodingError do // bytes not valid in the declared charset: the client's fault, not the server's
          raise EMVCException.Create(HTTP_STATUS.BadRequest, 'The request body is not valid ' + FCharset);
      end;
    finally
      if lFreeEncoding then
      begin
        lEncoding.Free;
      end;
    end;
  end;
  Result := FBody;
end;

class function TMVCWebResponse.ContentTypeIsMediaType(const AContentType, AMediaType: string): Boolean;
var
  lLen: Integer;
begin
  lLen := Length(AMediaType);
  Result := (Length(AContentType) >= lLen) and (StrLIComp(PChar(AContentType), PChar(AMediaType), lLen) = 0) and
    ((Length(AContentType) = lLen) or (AContentType[lLen + 1] = ';') or (AContentType[lLen + 1] = ' '));
end;

function TMVCWebResponse.IsContentMediaType(const AMediaType: string): Boolean;
begin
  Result := ContentTypeIsMediaType(GetContentType, AMediaType);
end;

// application/<anything>+json: a JSON dialect (application/vnd.api+json, application/ld+json...)
function IsPlusJSONMediaType(const AMediaType: string): Boolean;
const
  PREFIX = 'application/';
  SUFFIX = '+json';
begin
  Result := (Length(AMediaType) > Length(PREFIX) + Length(SUFFIX)) and
    AMediaType.StartsWith(PREFIX, True) and AMediaType.EndsWith(SUFFIX, True);
end;

// The one rule that tells which serializer a media type gets, for the response and for the request body: the one
// registered for the type; nothing registered for an application/<x>+json type: the application/json one (the
// built-in or the user's). Any other type with nothing registered has no serializer
function FindSerializer(const ASerializers: TDictionary<string, IMVCSerializer>; const AMediaType: string;
  out ASerializer: IMVCSerializer): Boolean;
begin
  Result := ASerializers.TryGetValue(AMediaType, ASerializer);
  if (not Result) and IsPlusJSONMediaType(AMediaType) then
    Result := ASerializers.TryGetValue(TMVCMediaType.APPLICATION_JSON, ASerializer);
end;

function TMVCWebRequest.TryGetBodySerializer(out ASerializer: IMVCSerializer): Boolean;
begin
  Result := FindSerializer(FSerializers, ContentMediaType, ASerializer);
end;

function TMVCWebRequest.BodyAs<T>(const RootNode: string): T;
var
  Obj: TObject;
  lSerializer: IMVCSerializer;
begin
  if TryGetBodySerializer(lSerializer) then
  begin
    Obj := TMVCSerializerHelper.CreateObject(TClass(T).QualifiedClassName);
    try
      lSerializer.DeserializeObject(Body, Obj, TMVCSerializationType.stDefault, nil, RootNode);
      Result := Obj as T;
    except
      on E: Exception do
      begin
        FreeAndNil(Obj);
        raise;
      end;
    end;
  end
  else
    raise EMVCDeserializationException.CreateFmt('Body ContentType "%s" not supported',
      [ContentType]);
end;

function TMVCWebRequest.BodyAsListOf<T>(const RootNode: string): TObjectList<T>;
var
  List: TObjectList<T>;
  lSerializer: IMVCSerializer;
begin
  if TryGetBodySerializer(lSerializer) then
  begin
    List := TObjectList<T>.Create(True);
    try
      lSerializer.DeserializeCollection(Body, List, T, TMVCSerializationType.stDefault, nil,
        RootNode);
      Result := List;
    except
      FreeAndNil(List);
      raise;
    end;
  end
  else
    raise EMVCException.CreateFmt('Body ContentType "%s" not supported', [ContentType]);
end;

procedure TMVCWebRequest.BodyFor<T>(const AObject: T; const RootNode: string);
var
  lSerializer: IMVCSerializer;
begin
  if Assigned(AObject) then
  begin
    if TryGetBodySerializer(lSerializer) then
    begin
      lSerializer.DeserializeObject(Body, AObject,
        TMVCSerializationType.stDefault, [], RootNode)
    end
    else
    begin
      raise EMVCException.CreateFmt('Body ContentType "%s" not supported', [ContentType]);
    end
  end;
end;

procedure TMVCWebRequest.BodyForListOf<T>(const AObjectList: TObjectList<T>; const RootNode: string);
var
  lSerializer: IMVCSerializer;
begin
  if Assigned(AObjectList) then
  begin
    if TryGetBodySerializer(lSerializer) then
    begin
      lSerializer.DeserializeCollection(Body, AObjectList, T,
        TMVCSerializationType.stDefault, [], RootNode)
    end
    else
    begin
      raise EMVCException.CreateFmt('Body ContentType "%s" not supported', [ContentType]);
    end;
  end;
end;

function TMVCWebRequest.CanAcceptMediaType(const MediaType: String): boolean;
begin
  Result := Accept.Contains(MediaType);
end;

function TMVCWebRequest.IsDuplicatedHeader(const AName: string): Boolean;
begin
  { Hosts that cannot see the raw header list answer False rather than guess. }
  Result := False;
end;

function TMVCWebRequest.PeerIp: string;
begin
  { An adapter that cannot see the socket returns nothing rather than falling
    back to ClientIp, which honours client-written forwarded headers. Callers
    use this for network ACLs, so the empty answer has to deny. }
  Result := '';
end;

function TMVCWebRequest.ClientPrefer(const AMediaType: string): Boolean;
begin
  Result := (Accept = '*/*') or (AnsiPos(AMediaType, LowerCase(Accept)) = 1);
end;

function TMVCWebRequest.ClientPreferHTML: Boolean;
begin
  Result := ClientPrefer(TMVCMediaType.TEXT_HTML);
end;

constructor TMVCWebRequest.Create(
  const ASerializers: TDictionary<string, IMVCSerializer>);
begin
  inherited Create;
  FBody := EmptyStr;
  FCharset := TMVCConstants.DEFAULT_CONTENT_CHARSET;
  FSerializers := ASerializers;
  FParamsTable := nil;
  { Note: DefineContentType is NOT called here.
    Subclasses must call DefineContentType after their raw request field is initialized. }
end;

procedure TMVCWebRequest.DefineContentType;
begin
{
  While not strictly required nor defined, DMVCFramework supports
  sending body data for all HTTP VERBS
  https://developer.mozilla.org/en-US/docs/Web/HTTP/Methods/GET
}
  SplitContentMediaTypeAndCharset(
    GetHeader('Content-Type'),
    FContentMediaType,
    FCharset);
  if FContentMediaType.IsEmpty then
    FContentMediaType := TMVCConstants.DEFAULT_CONTENT_TYPE;
  if FCharset.IsEmpty then
    FCharset := TMVCConstants.DEFAULT_CONTENT_CHARSET;
  FContentType := BuildContentType(FContentMediaType, FCharset);
end;

destructor TMVCWebRequest.Destroy;
begin
  if Assigned(FContentFields) then
  begin
    FContentFields.Free;
  end;
  if Assigned(FQueryParams) then
  begin
    FQueryParams.Free;
  end;
  inherited Destroy;
end;

procedure TMVCWebRequest.EnsureINDY;
begin
  if not(Self is TMVCWebBrokerRequest) then
  begin
    raise EMVCException.Create(http_status.InternalServerError,
      'Method available only in INDY implementation');
  end;
end;

procedure TMVCWebRequest.EnsureQueryParamExists(const AName: string);
begin
  if GetParams(AName).IsEmpty then
    raise EMVCException.CreateFmt('Parameter "%s" required', [AName]);
end;

function TMVCWebRequest.GetMultiParamsAsArray(const AParamName: String;
  const AStrings: TStrings): TArray<String>;
var
  I,J: Integer;
begin
  SetLength(Result, AStrings.Count);
  J := 0;
  for I := 0 to AStrings.Count - 1 do
  begin
    if SameText(AStrings.Names[I], AParamName) then
    begin
      Result[J] := AStrings.ValueFromIndex[I];
      Inc(J);
    end;
  end;
  SetLength(Result, J);
end;

function TMVCWebRequest.GetOverwrittenHTTPMethod: TMVCHTTPMethodType;
begin
  { Method overriding via header is not supported: letting a client rewrite the
    verb turns every "POST is the only method this proxy allows" rule into a
    formality, and it never worked here anyway - both branches of the old
    implementation returned the real method, so no application can be relying on
    the override having an effect. The routine stays because it is public API;
    it now says plainly what it always did. }
  Result := HTTPMethod;
end;

function TMVCWebRequest.GetRawWebRequest: TWebRequest;
begin
  Result := nil;
end;

function TMVCWebRequest.GetClientConnection: TObject;
begin
  Result := nil;
end;

procedure TMVCWebRequest.ReadTotalContent;
begin
  DoReadTotalContent;
end;

function TMVCWebRequest.SegmentParam(const AParamName: string; out AValue: string): Boolean;
begin
  Result := False;
  if Assigned(FParamsTable) then
    Result := FParamsTable.TryGetValue(AParamName, AValue);
end;

function TMVCWebRequest.SegmentParamsCount: Integer;
begin
  Result := 0;
  if Assigned(FParamsTable) then
    Result := FParamsTable.Count;
end;

function TMVCWebRequest.HasBody: Boolean;
begin
  Result := (DoGetContent <> EmptyStr);
end;

{ TMVCWebResponse }

function TMVCWebResponse.GetRawWebResponse: TWebResponse;
begin
  Result := nil;
end;

constructor TMVCWebResponse.Create;
begin
  inherited Create;
  FFlushOnDestroy := True;
end;

destructor TMVCWebResponse.Destroy;
begin
  if FFlushOnDestroy then
  begin
    try
      Flush;
    except
      on E: EIdSocketError do
      begin
        LogW(Format('Client disconnected [CLASS: %s][MSG: %s]', [E.ClassName, E.Message]));
      end;
      on E: Exception do
      begin
        LogException(E, '');
      end;
    end;
  end;
  inherited Destroy;
end;

function TMVCWebResponse.CreateChunkedWriter: IMVCChunkedResponseWriter;
begin
  raise EMVCException.Create(HTTP_STATUS.NotImplemented,
    'A streamed response (StreamItems, StreamEach, StreamDataSet) requires the Indy Direct or ' +
    'HTTP.sys backend; the current backend does not support chunked streaming');
end;

{ TMVCUser }

procedure TMVCUser.Clear;
begin
  FUserName := EmptyStr;
  FLoggedSince := 0;
  FRealm := EmptyStr;
  FRoles.Clear;
end;

constructor TMVCUser.Create;
begin
  inherited Create;
  FRoles := TList<string>.Create;
  FCustomData := nil;
end;

destructor TMVCUser.Destroy;
begin
  FRoles.Free;
  FreeAndNil(FCustomData);
  inherited Destroy;
end;

function TMVCUser.GetIsValid: Boolean;
begin
  Result := (not UserName.IsEmpty) and (LoggedSince > 0);
end;

function TMVCUser.LoadFromSession(const AWebSession: TMVCWebSession): Boolean;
var
  SerObj: string;
  Pieces: TArray<string>;
  I: Integer;
begin
  if not Assigned(AWebSession) then
  begin
    Exit(False);
  end;
  SerObj := AWebSession[TMVCConstants.CURRENT_USER_SESSION_KEY];
  Result := not SerObj.IsEmpty;
  if Result then
  begin
    Clear;
    Pieces := SerObj.Split(['$$'], TStringSplitOptions.None);
    UserName := Pieces[0];
    LoggedSince := ISOTimeStampToDateTime(Pieces[1]);
    Realm := Pieces[2];
    Roles.Clear;
    for I := 3 to Length(Pieces) - 1 do
      // https://github.com/danieleteti/delphimvcframework/issues/225
      Roles.Add(Pieces[I]);
  end;
end;

procedure TMVCUser.SaveToSession(const AWebSession: TMVCWebSession);
var
  LRoles: string;
begin
  if (FRoles.Count > 0) then
    LRoles := string.Join('$$', FRoles.ToArray)
  else
    LRoles := '';
  AWebSession[TMVCConstants.CURRENT_USER_SESSION_KEY] := FUserName + '$$' +
    DateTimeToISOTimeStamp(FLoggedSince) + '$$' + FRealm + '$$' + LRoles;
end;

procedure TMVCUser.SetCustomData(const Value: TMVCCustomData);
begin
  // the user owns it: the one it replaces would be lost
  if FCustomData <> Value then
    FCustomData.Free;
  FCustomData := Value;
end;

procedure TMVCUser.SetLoggedSince(const AValue: TDateTime);
begin
  if (FLoggedSince = 0) then
    FLoggedSince := AValue
  else
    raise EMVCException.Create('TMVCUser.LoggedSince already set.');
end;

{ TWebContext }

function TWebContext.GetSessionFactory: TMVCWebSessionFactory;
begin
  if fSessionFactory = nil then
  begin
    raise EMVCConfigException.Create('Session middleware has not been set - session cannot be used without a proper session middleware');
  end;
  Result := fSessionFactory;
end;

function TWebContext.HasSessionSupport: Boolean;
begin
  Result := fSessionFactory <> nil;
end;

constructor TWebContext.Create(const AServiceContainerResolver: IMVCServiceContainerResolver; const ARequest: TWebRequest; const AResponse: TWebResponse;
  const AConfig: TMVCConfig; const ASerializers: TDictionary<string, IMVCSerializer>);
begin
  inherited Create;
  FServiceContainerResolver := AServiceContainerResolver;
  FIsSessionStarted := False;
  FSessionMustBeClose := False;
  FWebSession := nil;
  FOwnsRequestResponse := True;
  FRequest := TMVCWebBrokerRequest.Create(ARequest, ASerializers);
  FResponse := TMVCWebBrokerResponse.Create(AResponse);
  FConfig := AConfig;
  FSerializers := ASerializers;
  FData := nil;
  FLoggedUser := nil;
  fIntfObject := nil;
  fViewData := nil;
end;

constructor TWebContext.Create(const AServiceContainerResolver: IMVCServiceContainerResolver; const ARequest: TMVCWebRequest; const AResponse: TMVCWebResponse;
  const AConfig: TMVCConfig; const ASerializers: TDictionary<string, IMVCSerializer>);
begin
  inherited Create;
  FServiceContainerResolver := AServiceContainerResolver;
  FIsSessionStarted := False;
  FSessionMustBeClose := False;
  FWebSession := nil;
  FOwnsRequestResponse := False;
  FRequest := ARequest;
  FResponse := AResponse;
  FConfig := AConfig;
  FSerializers := ASerializers;
  FData := nil;
  FLoggedUser := nil;
  fIntfObject := nil;
  fViewData := nil;
end;

destructor TWebContext.Destroy;
begin
  if FOwnsRequestResponse then
  begin
    try
      FResponse.Free;
    except
    end;
    try
      FRequest.Free;
    except
    end;
  end;
  try
    FData.Free;
  except
  end;

  fIntfObject := nil;

  try
    FLoggedUser.Free;
  except
  end;
  FreeAndNil(fViewData);
  inherited Destroy;
end;

procedure TWebContext.Flush;
begin
  FResponse.Flush;
end;

procedure TWebContext.SetMatchedAction(const AControllerQualifiedClassName, AActionName: string);
begin
  fControllerQualifiedClassName := AControllerQualifiedClassName;
  fActionName := AActionName;
  if AControllerQualifiedClassName.IsEmpty then
    fActionQualifiedName := AActionName
  else
    fActionQualifiedName := AControllerQualifiedClassName + '.' + AActionName;
end;

procedure TWebContext.FreeSession;
begin
  if fWebSession <> nil then
  begin
    fWebSession.ApplyChanges;
    FreeAndNil(fWebSession);
  end;
end;

function TWebContext.GetData: TMVCStringDictionary;
begin
  if fData = nil then
  begin
    fData := TMVCStringDictionary.Create;
  end;
  Result := fData;
end;

// Mirrors classic TMVCController.GetViewModel: parameterless TMVCViewDataObject.Create
// (internally inherited Create([]) — no ownership flags; values are TValue, a managed record)
function TWebContext.GetViewData: TMVCViewDataObject;
begin
  if fViewData = nil then
    fViewData := TMVCViewDataObject.Create;
  Result := fViewData;
end;

function TWebContext.GetHostingFrameworkType: TMVCHostingFrameworkType;
begin
{$IF Defined(WEBAPACHEHTTP)}
  if Assigned(FRequest.RawWebRequest) and (FRequest.RawWebRequest.ClassType = TApacheRequest) then
  begin
    Exit(hftApache);
  end;
{$ENDIF}
{$IF Defined(MSWINDOWS)}
  if Assigned(FRequest.RawWebRequest) and (FRequest.RawWebRequest.ClassType = TISAPIRequest) then
  begin
    Exit(hftISAPI);
  end;
{$ENDIF}
  Exit(hftIndy);
end;

function TWebContext.GetIntfObject: IInterface;
begin
  Result := fIntfObject;
end;

{ MVCFromBodyAttribute }

constructor MVCFromBodyAttribute.Create(const RootNode: string;
  const DataType: TMVCDataType; const BodyValidation: TMVCBodyValidation);
begin
  inherited Create;
  fRootNode := RootNode;
  fDataType := DataType;
  fBodyValidation := BodyValidation;
end;

constructor MVCFromBodyAttribute.Create(const BodyValidation: TMVCBodyValidation);
begin
  Create('', TMVCDataType.dtObject, BodyValidation);
end;

function MVCFromBodyAttribute.DataType: TMVCDataType;
begin
  Result := fDataType;
end;

function MVCFromBodyAttribute.RootNode: String;
begin
  Result := fRootNode;
end;

function MVCFromBodyAttribute.BodyValidation: TMVCBodyValidation;
begin
  Result := fBodyValidation;
end;

{ TMVCErrorResponseItem }

constructor TMVCErrorResponseItem.Create(const AMessage: string);
begin
  inherited Create;
  FMessage := AMessage;
end;

function TWebContext.GetLoggedUser: TMVCUser;
begin
  if not Assigned(FLoggedUser) then
  begin
    fLoggedUser := TMVCUser.Create;
    if SessionStarted then
    begin
      fLoggedUser.LoadFromSession(GetWebSession);
    end;
  end;
  Result := FLoggedUser;
end;

function TWebContext.GetLoggedUserExists: Boolean;
begin
  Result := fLoggedUser <> nil;
end;

function TWebContext.GetParamsTable: TMVCRequestParamsTable;
begin
  Result := FRequest.ParamsTable;
end;

function TWebContext.GetWebSession: TMVCWebSession;
var
  lSessionID: string;
  lSessionCookieMustBeSent: Boolean;
begin
  if not Assigned(FWebSession) then
  begin
    lSessionID := TMVCEngine.ExtractSessionIdFromRequest(FRequest, lSessionCookieMustBeSent);
    if lSessionID.IsEmpty then
    begin
      InternalSessionStart(fWebSession);
    end
    else
    begin
      fWebSession := GetSessionFactory.CreateFromSessionID(lSessionID);
      if fWebSession = nil then
      begin
        InternalSessionStart(fWebSession);
      end
      else
      begin
        if lSessionCookieMustBeSent then
        begin
          fWebSession.SendSessionCookie(Self.fResponse.Cookies, fWebSession.SessionId);
        end;
      end;
    end;
  end;
  Result := fWebSession;
  Result.MarkAsUsed;
end;

procedure TWebContext.InternalSessionStart(var Session: TMVCWebSession);
begin
  if not Assigned(Session) then
  begin
    Session := GetSessionFactory.CreateNewSession(GenerateSessionID);
    FIsSessionStarted := True;
    FSessionMustBeClose := False;
    Session.SendSessionCookie(Self.fResponse.Cookies, Session.SessionId);
  end;
end;

function TWebContext.IsSessionStarted: Boolean;
begin
  Result := fIsSessionStarted;
end;

function TWebContext.SessionId: string;
var
  lSessionCookieMustBeSent: Boolean;
begin
  if Assigned(FWebSession) then
    Exit(FWebSession.SessionId);
  Result := TMVCEngine.ExtractSessionIdFromRequest(fRequest, lSessionCookieMustBeSent);
end;

function TWebContext.SessionMustBeClose: Boolean;
begin
  Result := FSessionMustBeClose;
end;

procedure TWebContext.SessionStart;
begin
  InternalSessionStart(fWebSession);
end;

procedure TWebContext.SessionRegenerateId;
var
  lOld, lNew: TMVCWebSession;
  lKeys: TArray<string>;
  lKey: string;
begin
  { Call it right after a login: an id that was known before the login (planted by
    an attacker, or seen on a shared computer) must not open the logged-in session.
    The data stays, the id changes, the old id is deleted. }
  lOld := GetWebSession;
  if fIsSessionStarted then
    Exit; // created in this request (or already regenerated): nobody knew this id before
  lKeys := lOld.Keys;
  if (Length(lKeys) = 1) and (lKeys[0] = '<not implemented>') then
  begin
    // a custom store that cannot list its keys (TMVCWebSession.Keys not overridden): moving the
    // data is impossible, so the id stays as it was before 3.5 - override Keys to get the new id
    LogW('SessionRegenerateId: ' + lOld.ClassName + ' does not implement Keys, the session id is not regenerated');
    Exit;
  end;
  lNew := GetSessionFactory.CreateNewSession(GenerateSessionID);
  try
    for lKey in lKeys do
      lNew[lKey] := lOld[lKey];
    GetSessionFactory.TryDeleteSessionID(lOld.SessionId);
  except
    GetSessionFactory.TryDeleteSessionID(lNew.SessionId);
    lNew.Free;
    raise;
  end;
  fWebSession := lNew;
  lOld.Free;
  fIsSessionStarted := True;
  fSessionMustBeClose := False;
  lNew.SendSessionCookie(fResponse.Cookies, lNew.SessionId);
  lNew.MarkAsUsed;
end;

function TWebContext.SessionStarted: Boolean;
var
  SId: string;
begin
  { Without a session middleware no session can have been started. The id may
    still arrive: browsers send cookies of every application on the same host
    regardless of the port. Raising here made GetLoggedUser fail on such a
    request. }
  if fSessionFactory = nil then
    Exit(False);
  SId := SessionId;
  if SId.IsEmpty then
    Exit(False);
  Result := GetSessionFactory.TryFindSessionID(SId);
end;

procedure TWebContext.SessionStop(const ARaiseExceptionIfExpired: Boolean);
var
  Cookie: TCookie;
  SId: string;
begin

  FResponse.Cookies.Clear;

  Cookie := FResponse.Cookies.Add;
  Cookie.name := TMVCConstants.SESSION_TOKEN_NAME;

  Cookie.Value := '';
  Cookie.Expires := EncodeDate(1979, 11, 4);
  Cookie.Path := '/';

  SID := SessionId;
  if (SId = '') and (ARaiseExceptionIfExpired) then
  begin
    raise EMVCSessionExpiredException.Create;
  end;
  GetSessionFactory.TryDeleteSessionID(SId);
  { drop the copy read in this request without saving it: FreeSession would write it
    back at the end of the request and the stopped id would work again }
  FreeAndNil(fWebSession);
  fIsSessionStarted := False;
  fSessionMustBeClose := True;
end;

procedure TWebContext.SetIntfObject(const Value: IInterface);
begin
  fIntfObject := Value;
end;

procedure TWebContext.SetParamsTable(const AValue: TMVCRequestParamsTable);
begin
  FRequest.ParamsTable := AValue;
end;

procedure TWebContext.SetSessionFactory(const SessionFactory: TMVCWebSessionFactory);
begin
  if fSessionFactory <> nil then
  begin
    raise EMVCSession.Create('Session factory already set. Can be used only one session middleware at a time.');
  end;
  fSessionFactory := SessionFactory;
end;

{ TMVCEngine }

function TMVCEngine.AddController(const AControllerClazz: TMVCControllerClazz;
  const AURLSegment: string): TMVCEngine;
begin
  Result := AddController(AControllerClazz, nil, AURLSegment);
end;

function TMVCEngine.AddController(const AControllerClazz: TMVCControllerClazz;
  const ACreateAction: TMVCControllerCreateAction; const AURLSegment: string): TMVCEngine;
var
  lCtx: TRttiContext;
  lType: TRttiType;
  lMethod: TRttiMethod;
  lAttr: TCustomAttribute;
begin
  { a misspelled route parameter kind stops the server here, at startup, as for the
    Minimal API: at request time it would be a 500 for every request tried against it }
  lCtx := TRttiContext.Create;
  try
    lType := lCtx.GetType(AControllerClazz);
    for lAttr in lType.GetAttributes do
      if lAttr is MVCPathAttribute then
        MVCCheckRoutePath(MVCPathAttribute(lAttr).Path, False);
    for lMethod in lType.GetMethods do
      if lMethod.Visibility = mvPublic then
        for lAttr in lMethod.GetAttributes do
          if lAttr is MVCPathAttribute then
            MVCCheckRoutePath(MVCPathAttribute(lAttr).Path, False);
  finally
    lCtx.Free;
  end;
  FControllers.Add(TMVCControllerDelegate.Create(AControllerClazz, ACreateAction, AURLSegment));
  { [PERF] The route table is keyed on the current controllers list; a new
    controller invalidates it. Rebuilt lazily on the next request. }
  FreeAndNil(fRouteTable);
  Result := Self;
end;

function TMVCEngine.AddMiddleware(const AMiddleware: IMVCMiddleware): TMVCEngine;
begin
  FMiddlewares.Add(AMiddleware);
  Result := Self;
end;

{ TMVCFilterBundle }

constructor TMVCFilterBundle.Create(const AHTTPFilters: TArray<TMVCHTTPFilter>;
  const AEndpointFilters: TArray<TMVCEndpointFilter>);
begin
  inherited Create;
  fHTTPFilters := AHTTPFilters;
  fEndpointFilters := AEndpointFilters;
end;

function TMVCFilterBundle.HTTPFilters: TArray<TMVCHTTPFilter>;
begin
  Result := fHTTPFilters;
end;

function TMVCFilterBundle.EndpointFilters: TArray<TMVCEndpointFilter>;
begin
  Result := fEndpointFilters;
end;

function TMVCEngine.Use(const AFilter: TMVCEndpointFilter): TMVCEngine;
begin
  if not Assigned(AFilter) then
    raise EMVCException.Create('Use: the endpoint filter is nil');
  SetLength(fEndpointFilters, Length(fEndpointFilters) + 1);
  fEndpointFilters[High(fEndpointFilters)] := AFilter;
  Result := Self;
end;

function TMVCEngine.Use(const AFilter: TMVCHTTPFilter): TMVCEngine;
begin
  if not Assigned(AFilter) then
    raise EMVCException.Create('Use: the HTTP filter is nil');
  SetLength(fHTTPFilters, Length(fHTTPFilters) + 1);
  fHTTPFilters[High(fHTTPFilters)] := AFilter;
  Result := Self;
end;

function TMVCEngine.Use(const ABundle: IMVCFilterBundle): TMVCEngine;
var
  lFilter: TMVCEndpointFilter;
begin
  for lFilter in RegisterBundle(ABundle, bsEngine) do
    Use(lFilter);
  Result := Self;
end;

function TMVCEngine.UseBundleOnGroup(const ABundle: IMVCFilterBundle): TArray<TMVCEndpointFilter>;
begin
  Result := RegisterBundle(ABundle, bsGroup);
end;

function TMVCEngine.FilterBundles: TArray<IMVCFilterBundle>;
begin
  Result := fEngineBundles + fGroupBundles;
end;

function ContainsBundle(const ABundles: TArray<IMVCFilterBundle>; const ABundle: IMVCFilterBundle): Boolean;
var
  lBundle: IMVCFilterBundle;
begin
  for lBundle in ABundles do
    if lBundle = ABundle then
      Exit(True);
  Result := False;
end;

function TMVCEngine.RegisterBundle(const ABundle: IMVCFilterBundle; const AScope: TMVCBundleScope): TArray<TMVCEndpointFilter>;
var
  lBundle: IMVCFilterBundle;
  lHTTPFilters: TArray<TMVCHTTPFilter>;
  lFilter: TMVCHTTPFilter;
begin
  if ABundle = nil then
    raise EMVCConfigException.Create('Use: the bundle is nil');
  // Use(TMVCFilterBundle.Create(...)) passes an object nobody has counted yet (a const parameter):
  // this reference frees it on exit when the engine does not keep it (empty, or a raise)
  lBundle := ABundle;
  lHTTPFilters := lBundle.HTTPFilters;
  Result := lBundle.EndpointFilters;
  if (Length(lHTTPFilters) = 0) and (Length(Result) = 0) then
    Exit; // nothing to register, nothing to clash with
  // its HTTP filters run before routing for every request: on a group it would protect none of its routes
  if (AScope = bsGroup) and (Length(Result) = 0) then
    raise EMVCConfigException.Create('Use: this filter bundle has no endpoint part, its filters run before ' +
      'routing for every request; use it on the engine (AEngine.Use)');
  // engine-wide plus a group would run the endpoint part twice on the routes of the group
  if ContainsBundle(fEngineBundles, lBundle) then
    raise EMVCConfigException.Create('Use: this filter bundle is already used engine-wide');
  if ContainsBundle(fGroupBundles, lBundle) then
  begin
    if AScope = bsEngine then
      raise EMVCConfigException.Create('Use: this filter bundle is already used on a route group, it cannot go engine-wide too');
    Exit; // one more group: the HTTP part is already on the engine
  end;
  if AScope = bsEngine then
    fEngineBundles := fEngineBundles + [lBundle]
  else
    fGroupBundles := fGroupBundles + [lBundle];
  for lFilter in lHTTPFilters do
    Use(lFilter);
end;

function TMVCEngine.AddSerializer(const AContentType: string; const ASerializer: IMVCSerializer)
  : TMVCEngine;
begin
  FSerializers.AddOrSetValue(AContentType, ASerializer);
  Result := Self;
end;

class procedure TMVCEngine.ClearSessionCookiesAlreadySet(const ACookies: TCookieCollection);
var
  I: Integer;
  SessionCookieName: string;
  Cookie: TCookie;
begin
  SessionCookieName := TMVCConstants.SESSION_TOKEN_NAME.ToLower;
  I := 0;
  while True do
  begin
    if I = ACookies.Count then
      Break;
    Cookie := ACookies[I];
    if LowerCase(Cookie.name) = SessionCookieName then
      ACookies.Delete(I)
    else
      Inc(I);
  end;
end;

procedure TMVCEngine.ConfigDefaultValues;
begin
  LogI('Loading Config default values');

  Config[TMVCConfigKey.DefaultContentType] := TMVCConstants.DEFAULT_CONTENT_TYPE;
  Config[TMVCConfigKey.DefaultContentCharset] := TMVCConstants.DEFAULT_CONTENT_CHARSET;
  Config[TMVCConfigKey.DefaultViewFileExtension] := 'html';
  Config[TMVCConfigKey.ViewPath] := TPath.Combine(AppPath, 'templates');
  Config[TMVCConfigKey.PathPrefix] := '';
  Config[TMVCConfigKey.AllowUnhandledAction] := 'false';
  Config[TMVCConfigKey.ServerName] := 'DelphiMVCFramework';
  Config[TMVCConfigKey.ExposeServerSignature] := 'true';
  Config[TMVCConfigKey.ExposeXPoweredBy] := 'true';
  Config[TMVCConfigKey.MaxEntitiesRecordCount] := '20';
  Config[TMVCConfigKey.MaxRequestSize] := IntToStr(TMVCConstants.DEFAULT_MAX_REQUEST_SIZE);
  Config[TMVCConfigKey.HATEOSPropertyName] := '_links';
  Config[TMVCConfigKey.LoadSystemControllers] := 'false'; // the route map and the configuration: opt-in

  fOnRouterLog :=
    procedure(
      const RouterLogState: TMVCRouterLogState;
      const Context: TWebContext)
    var
      lStatusCode: Integer;
      lLogType: TLogType;
      lExtraMsg: string;
    begin
      lStatusCode := Context.Response.StatusCode;
      lExtraMsg := '';
      case RouterLogState of
        rlsRouteFound:
          begin
            if lStatusCode < HTTP_STATUS.InternalServerError then
              lLogType := TLogType.Info
            else
              lLogType := TLogType.Error;
          end;
        rlsRouteNotFound:
          begin
            lLogType := TLogType.Warning;
            lExtraMsg := 'ROUTE NOT FOUND';
          end;
      else
        raise EMVCException.Create('Invalid RouterLogState');
      end;

      Log.Log(lLogType, lExtraMsg, LOGGERPRO_TAG, [
        LogParam.S('method', Context.Request.HTTPMethodAsString),
        LogParam.I('status', lStatusCode),
        LogParam.S('path', Context.Request.PathInfo),
        LogParam.S('ip', Context.Request.ClientIp),
        LogParam.S('duration', Context.Data['__duration'])
      ]);
    end;
end;

constructor TMVCEngine.Create(const AWebModule: TWebModule; const AConfigAction: TProc<TMVCConfig>);
begin
  inherited Create(AWebModule);
  FWebModule := AWebModule;
  FixUpWebModule;
  FConfig := TMVCConfig.Create;
  FSerializers := TDictionary<string, IMVCSerializer>.Create;
  FMiddlewares := TList<IMVCMiddleware>.Create;
  FControllers := TObjectList<TMVCControllerDelegate>.Create(True);
  FSavedOnBeforeDispatch := nil;
  if (FWebModule <> nil) and (WebRequestHandler <> nil) then
  begin
    WebRequestHandler.CacheConnections := True;
    WebRequestHandler.MaxConnections := 4096;
  end;

  ConfigDefaultValues;

  if Assigned(AConfigAction) then
  begin
    fConfig.dotEnv := dotEnv;
    AConfigAction(FConfig);
  end;
  FConfig.Freeze;
  SaveCacheConfigValues;
  RegisterDefaultsSerializers;
  LoadSystemControllers;
end;

class function TMVCEngine.CreateForWebBroker(const AWebModule: TWebModule;
  const AConfigAction: TProc<TMVCConfig>): TMVCEngine;
begin
  Result := TMVCEngine.Create(AWebModule, AConfigAction);
end;

constructor TMVCEngine.Create(const AConfigAction: TProc<TMVCConfig>);
begin
  inherited Create(nil);
  FWebModule := nil;
  // No FixUpWebModule - standalone mode
  FConfig := TMVCConfig.Create;
  FSerializers := TDictionary<string, IMVCSerializer>.Create;
  FMiddlewares := TList<IMVCMiddleware>.Create;
  FControllers := TObjectList<TMVCControllerDelegate>.Create(True);
  FSavedOnBeforeDispatch := nil;
  ConfigDefaultValues;
  if Assigned(AConfigAction) then
  begin
    fConfig.dotEnv := dotEnv;
    AConfigAction(FConfig);
  end;
  FConfig.Freeze;
  SaveCacheConfigValues;
  RegisterDefaultsSerializers;
  LoadSystemControllers;
end;

//procedure TMVCEngine.FillActualParamsForConstructor(
//  const AActionFormalParams: TArray<TRttiParameter>;
//  var AActualParams: TArray<TValue>);
//var
//  lParamName: string;
//  I: Integer;
//  lIntf, lOutIntf: IInterface;
//begin
//  SetLength(AActualParams, Length(AActionFormalParams));
//  for I := 0 to Length(AActionFormalParams) - 1 do
//  begin
//    lParamName := AActionFormalParams[I].name;
//    lIntf := fServiceContainer.Resolve(AActionFormalParams[I].ParamType.Handle);
//    if not Supports(lIntf, AActionFormalParams[I].ParamType.Handle.TypeData.GUID, lOutIntf) then
//    begin
//      raise EMVCException.Create('Cannot inject ' + AActionFormalParams[I].Name + ' into constructor ' + );
//    end;
//    TValue.Make(@lOutIntf, AActionFormalParams[I].ParamType.Handle, AActualParams[I]);
//  end;
//end;
//

function TMVCEngine.CreateControllerWithDependencies(
  const Context: TWebContext;
  const ControllerClass: TMVCControllerClazz;
  const ConstructorMethod: TRttiMethod): TMVCController;
var
  lActionFormalParams: TArray<TRttiParameter>;
  lActualParams: TArray<TValue>;
  I: Integer;
  lIntf, lOutIntf: IInterface;
  lInjectAttribute: MVCInjectAttribute;
  lServiceName: string;
begin
  lActionFormalParams := ConstructorMethod.GetParameters;
  SetLength(lActualParams, Length(lActionFormalParams));
  if Length(lActionFormalParams) > 0 then
  begin
    for I := 0 to Length(lActionFormalParams) - 1 do
    begin
      lServiceName := '';
      {$IF Defined(ALEXANDRIAORBETTER)}
      lInjectAttribute := lActionFormalParams[I].GetAttribute<MVCInjectAttribute>;
      {$ELSE}
      lInjectAttribute := TRttiUtils.GetAttribute<MVCInjectAttribute>(lActionFormalParams[I]);
      {$ENDIF}

      if lInjectAttribute <> nil then
      begin
        lServiceName := lInjectAttribute.ServiceName;
      end;
      if (lActionFormalParams[I].ParamType.TypeKind <> tkInterface) then
      begin
        raise EMVCException.CreateFmt('Parameter "%s" is not an interface type', [lActionFormalParams[i].ToString]);
      end;
      lIntf := Context.ServiceContainerResolver.Resolve(lActionFormalParams[I].ParamType.Handle, lServiceName);
      Supports(lIntf, lActionFormalParams[I].ParamType.Handle.TypeData.GUID, lOutIntf);
      TValue.Make(@lOutIntf, lActionFormalParams[I].ParamType.Handle, lActualParams[I]);
    end;
  end;
  Result := TMVCController(ConstructorMethod.Invoke(ControllerClass, lActualParams).AsObject);
end;

function TMVCEngine.CustomExceptionHandling(const Ex: Exception;
  const aSelectedController: TMVCController; const AContext: TWebContext): Boolean;
begin
  Result := False;
  if Assigned(aSelectedController) then
  begin
    aSelectedController.OnException(AContext, Ex, Result);
  end;
  if (not Result) and Assigned(FOnException) then
  begin
    FOnException(Ex, ASelectedController, AContext, Result);
  end;
end;

procedure TMVCEngine.HandleDispatchException(const AException: Exception;
  const ASelectedController: TMVCController; const AContext: TWebContext);
var
  E: EMVCException;
  lRespStatus: Integer;
  lEValidException: EMVCValidationException;
  lValidationErrorsStr: string;
  lValidationError: TPair<string, string>;
begin
  if AException is EMVCException then
  begin
    E := EMVCException(AException);
    // without a session factory (an HTTP filter raising before the session one) there is nothing to stop
    if (E is EMVCSessionExpiredException) and AContext.HasSessionSupport then
    begin
      AContext.SessionStop(False);
    end;
    if not CustomExceptionHandling(E, ASelectedController, AContext) then
    begin
      if E is EMVCValidationException then
      begin
        lEValidException := EMVCValidationException(E);
        lValidationErrorsStr := '';
        for lValidationError in lEValidException.ValidationErrors do
        begin
          if lValidationErrorsStr <> '' then
            lValidationErrorsStr := lValidationErrorsStr + '; ';
          lValidationErrorsStr := lValidationErrorsStr + lValidationError.Key + ': ' + lValidationError.Value;
        end;
        Log.Warn('[%s] %s [PathInfo "%s"] - %d %s (Validation Errors: "%s")',
          [
            lEValidException.Classname,
            lEValidException.Message,
            GetRequestShortDescription(AContext.Request),
            lEValidException.HTTPStatusCode,
            HTTP_STATUS.ReasonStringFor(lEValidException.HTTPStatusCode),
            lValidationErrorsStr
          ], LOGGERPRO_TAG)
      end
      else
        Log.Error('[%s] %s [PathInfo "%s"] - %d %s%s',
          [
            E.Classname,
            E.Message,
            GetRequestShortDescription(AContext.Request),
            E.HTTPStatusCode,
            HTTP_STATUS.ReasonStringOrEmpty(E.HTTPStatusCode),
            IfThen(E.DetailedMessage <> '', ' - ' + E.DetailedMessage)
          ], LOGGERPRO_TAG);
      if Assigned(ASelectedController) then
      begin
        ASelectedController.ResponseStatus(E.HTTPStatusCode);
        ASelectedController.Render(E);
      end
      else
      begin
        // the class name is reconnaissance: DEBUG only, as in TMVCRenderer.Render(AException)
        {$IFDEF DEBUG}
        SendHTTPStatus(AContext, E.HTTPStatusCode, E.Message, E.Classname);
        {$ELSE}
        SendHTTPStatus(AContext, E.HTTPStatusCode, E.Message);
        {$ENDIF}
      end;
    end;
  end
  else
  begin
    if AException is ESqidsException then
    begin
      lRespStatus := HTTP_STATUS.BadRequest;
    end
    else
    begin
      lRespStatus := HTTP_STATUS.InternalServerError;
    end;

    if not CustomExceptionHandling(AException, ASelectedController, AContext) then
    begin
      Log.Error('[%s] %s [PathInfo "%s"] - %d %s - Global Action Exception Handler',
        [
          AException.Classname,
          AException.Message,
          GetRequestShortDescription(AContext.Request),
          lRespStatus,
          HTTP_STATUS.ReasonStringFor(lRespStatus)
        ], LOGGERPRO_TAG);
      if Assigned(ASelectedController) then
      begin
        ASelectedController.ResponseStatus(lRespStatus);
        ASelectedController.Render(AException);
      end
      else
      begin
        { As TMVCRenderer.Render(AException) answers an action: outside DEBUG
          neither the class name nor the raw message reaches the client, in
          DEBUG the class name has a field of its own. }
        {$IFDEF DEBUG}
        SendHTTPStatus(AContext, lRespStatus, MVCClientSafeExceptionMessage(AException), AException.Classname);
        {$ELSE}
        SendHTTPStatus(AContext, lRespStatus, MVCClientSafeExceptionMessage(AException));
        {$ENDIF}
      end;
    end;
  end;
end;

procedure TMVCEngine.DefineDefaultResponseHeaders(const AContext: TWebContext);
begin
  if FConfigCache_ExposeServerSignature and (not IsLibrary) then
    AContext.Response.CustomHeaders.Values['Server'] := FConfigCache_ServerSignature;
  if FConfigCache_ExposeXPoweredBy then
    AContext.Response.CustomHeaders.Values['X-Powered-By'] := 'DMVCFramework ' +
      DMVCFRAMEWORK_VERSION;
  AContext.Response.Date := Now;
end;

destructor TMVCEngine.Destroy;
begin
  fRouteTable.Free;
  fConfig.Free;
  if Assigned(fSerializers) then
    fSerializers.OnValueNotify := nil; // the Clear done by Free must not call back a half destroyed engine
  fSerializers.Free;
  fMiddlewares.Free;
  fControllers.Free;
  inherited Destroy;
end;

procedure TMVCEngine.DoWebContextCreateEvent(const AContext: TWebContext);
begin
  if Assigned(fWebContextCreateEvent) then
  begin
    fWebContextCreateEvent(AContext);
  end;
end;

procedure TMVCEngine.DoWebContextDestroyEvent(const AContext: TWebContext);
begin
  if Assigned(fWebContextDestroyEvent) then
  begin
    fWebContextDestroyEvent(AContext);
  end;
end;

function TMVCEngine.ExecuteAction(const ASender: TObject; const ARequest: TWebRequest;
  const AResponse: TWebResponse): Boolean;
var
  lParamsTable: TMVCRequestParamsTable;
  lContext: TWebContext;
  lStopWatch: TStopWatch;
begin
  if ARequest.ContentLength > FConfigCache_MaxRequestSize then
  begin
    raise EMVCException.CreateFmt(http_status.RequestEntityTooLarge,
      'Request size exceeded the max allowed size [%d KiB] (1)',
      [(FConfigCache_MaxRequestSize div 1024)]);
  end;

{$IF Defined(BERLINORBETTER)}
  ARequest.ReadTotalContent;

  // Double check for malicious content-length header
  if ARequest.ContentLength > FConfigCache_MaxRequestSize then
  begin
    raise EMVCException.CreateFmt(http_status.RequestEntityTooLarge,
      'Request size exceeded the max allowed size [%d KiB] (2)',
      [(FConfigCache_MaxRequestSize div 1024)]);
  end;
{$ENDIF}
  lStopWatch := TStopWatch.StartNew;
  lParamsTable := TMVCRequestParamsTable.Create;
  try
    lContext := TWebContext.Create(NewServiceContainerResolver, ARequest, AResponse, FConfig, FSerializers);
    try
      Result := InternalExecuteAction(lContext, lParamsTable, lStopWatch);
    finally
      DoWebContextDestroyEvent(lContext);
      lContext.Free;
    end;
  finally
    lParamsTable.Free;
  end;
end;

function TMVCEngine.HandleRequest(const ARequest: TMVCWebRequest;
  const AResponse: TMVCWebResponse): Boolean;
var
  lParamsTable: TMVCRequestParamsTable;
  lContext: TWebContext;
  lStopWatch: TStopWatch;
begin
  if ARequest.ContentLength > FConfigCache_MaxRequestSize then
  begin
    { Answered here rather than raised. There is no TWebContext yet, so an
      exception thrown at this point escapes into host-specific plumbing:
      WebBroker maps it to 413, Indy turns any exception into a 500, and on
      HTTP.sys nothing answers at all. Writing the response directly is what
      makes Indy Direct and HTTP.sys agree; the WebBroker family enters at
      ExecuteAction instead, where the raise is still in place and WebBroker
      does map it to 413. }
    AResponse.StatusCode := http_status.RequestEntityTooLarge;
    AResponse.ContentType := TMVCMediaType.TEXT_PLAIN;
    AResponse.Content := Format('Request size exceeded the max allowed size [%d KiB]',
      [(FConfigCache_MaxRequestSize div 1024)]);
    Exit(True);
  end;

  { A request that repeats one of these is ambiguous, and the hosts do not
    resolve the ambiguity the same way: HTTP.sys is handed a value the kernel
    joined with a comma, Indy keeps the first. Anything in front of us - proxy,
    WAF - may well have read the other one. Refuse instead of picking.
    Only Indy can answer the question: HTTP.sys and the WebBroker family are
    handed a header list with the duplicates already resolved, so their
    IsDuplicatedHeader is the base one and returns False. This closes the case
    we can see rather than pretending to close all of them. }
  if ARequest.IsDuplicatedHeader('Authorization') or
    ARequest.IsDuplicatedHeader('Content-Length') or
    ARequest.IsDuplicatedHeader('Content-Type') then
  begin
    AResponse.StatusCode := http_status.BadRequest;
    AResponse.ReasonString := 'Bad Request';
    AResponse.ContentType := TMVCMediaType.TEXT_PLAIN;
    AResponse.Content := 'Duplicated header';
    Exit(True);
  end;

  lStopWatch := TStopWatch.StartNew;
  lParamsTable := TMVCRequestParamsTable.Create;
  try
    lContext := TWebContext.Create(NewServiceContainerResolver, ARequest, AResponse, FConfig, FSerializers);
    try
      Result := InternalExecuteAction(lContext, lParamsTable, lStopWatch);
    finally
      DoWebContextDestroyEvent(lContext);
      lContext.Free;
    end;
  finally
    lParamsTable.Free;
  end;
end;

{ Runs one controller action: parameters binding, OnBeforeAction, the call, the rendering of what the
  action returned and OnAfterAction. Nothing in here allocates a closure, so the usual path of a request
  (no endpoint filter registered) stays free of it. }
procedure InvokeControllerAction(const AEngine: TMVCEngine; const AContext: TWebContext;
  const AController: TMVCController; const ARouterResult: TMVCRouterResult;
  const AMethodName: string; var AHandled: Boolean);
var
  lBodyParameter, lResponseObject: TObject;
  lActionFormalParams: TArray<TRttiParameter>;
  lActualParams: TArray<TValue>;
  lInvokeResult: TValue;
begin
  lBodyParameter := nil;
  AController.MVCControllerAfterCreate;
  try
    AHandled := False;
    AController.ContentType := BuildContentType(ARouterResult.ResponseContentMediaType, ARouterResult.ResponseContentCharset);
    lActionFormalParams := ARouterResult.MethodToCall.GetParameters;
    if (Length(lActionFormalParams) = 0) then
      SetLength(lActualParams, 0)
    else if (Length(lActionFormalParams) = 1) and
      (SameText(lActionFormalParams[0].ParamType.QualifiedName,
      'MVCFramework.TWebContext')) then
    begin
      SetLength(lActualParams, 1);
      lActualParams[0] := AContext;
    end
    else
    begin
      AEngine.FillActualParamsForAction(AController, AContext, lActionFormalParams,
        AMethodName, lActualParams, lBodyParameter);
    end;
    AController.OnBeforeAction(AContext, AMethodName, AHandled);
    if not AHandled then
    begin
      try
        if ARouterResult.MethodToCall.MethodKind = mkProcedure then
        begin
          ARouterResult.MethodToCall.Invoke(AController, lActualParams);
        end
        else
        begin
          lInvokeResult := ARouterResult.MethodToCall.Invoke(AController, lActualParams);
          // If a streaming writer has already taken over the
          // response (SSE, JSONL, JSONArray), skip the
          // function-return rendering path entirely: the
          // writer has already produced the complete HTTP
          // response on the socket. Freeing any Result object
          // is still required to avoid leaks.
          if AContext.Response.StreamingHandled then
          begin
            // A streaming writer already produced the whole response;
            // free any returned object (to avoid a leak) and skip the
            // render path entirely. Falling through with TValue.Empty
            // would hit the "cannot serialize" else and dereference a
            // nil TypeInfo -> access violation on an already-sent reply.
            if (lInvokeResult.Kind = tkClass) and
               (lInvokeResult.AsObject <> nil) then
              lInvokeResult.AsObject.Free;
          end
          else
          case lInvokeResult.Kind of
            tkInterface:
            begin
              if Supports(lInvokeResult.AsInterface, IMVCResponse) then
              begin
                // `Result := CreatedResponse(..., ABody)` hands the
                // [MVCFromBody] parameter to the response: the
                // response frees it, the outer Free must not.
                if (lBodyParameter <> nil) and
                   ((lInvokeResult.AsInterface as TObject) is TMVCResponse) and
                   (TMVCResponse(lInvokeResult.AsInterface as TObject).fData = lBodyParameter) then
                begin
                  TMVCResponse(lInvokeResult.AsInterface as TObject).fOwnsData := True;
                  lBodyParameter := nil;
                end;
                TMVCRenderer.InternalRenderMVCResponse(AController, TMVCResponse(lInvokeResult.AsInterface));
              end
              else
              begin
                AController.Render(lInvokeResult.AsInterface);
              end;
            end;
            tkClass:
            begin
              lResponseObject := lInvokeResult.AsObject;
              try
                if lResponseObject <> nil then
                begin
                  // https://learn.microsoft.com/en-us/aspnet/core/web-api/action-return-types?view=aspnetcore-7.0
                  if lResponseObject is TMVCStreamedResponse then
                  begin
                    AController.RenderStreamed(TMVCStreamedResponse(lResponseObject));
                  end
                  else if lResponseObject is TDataSet then
                  begin
                    AController.Render(TDataSet(lResponseObject), False);
                  end
                  else if lResponseObject is TStream then
                  begin
                    AContext.Response.Content := EmptyStr;
                    AContext.Response.ContentType := AContext.Response.ContentType;
                    AContext.Response.InternalSetContentStream(TStream(lResponseObject), True);
                    lResponseObject := nil; //do not free it!!
                  end
                  else if lResponseObject is TMVCResponse then
                  begin
                    TMVCRenderer.InternalRenderMVCResponse(AController, TMVCResponse(lResponseObject));
                  end
                  else
                  begin
                    { Render handles duck typing vs type serializer logic internally }
                    AController.Render(lResponseObject, False);
                  end;
                end
                else
                begin
                  AController.Render(TObject(nil));
                end;
              finally
                // If the action returned the [MVCFromBody] parameter
                // itself (typical CRUD pattern: `Result := APerson`),
                // both lResponseObject and lBodyParameter point to
                // the same instance. Free it exactly once here and
                // disarm the outer body-parameter Free to avoid a
                // double-free.
                if lResponseObject = lBodyParameter then
                  lBodyParameter := nil;
                lResponseObject.Free;
              end
            end;
            tkRecord:
            begin
              AController.Render(
                AController.Serializer(AController.GetContentType)
                  .SerializeRecord(lInvokeResult.GetReferenceToRawData,
                  lInvokeResult.TypeInfo,
                  TMVCSerializationType.stFields,nil,nil));
            end;
            tkArray, tkDynArray:
            begin
              AController.Render(
                AController.Serializer(AController.GetContentType)
                  .SerializeArrayOfRecord(lInvokeResult,
                    TMVCSerializationType.stFields,nil,nil));
            end;
            tkUString, tkString:
            begin
              AController.Render(lInvokeResult.AsString);
            end;
            tkEnumeration:
            begin
              AController.Render(GetEnumName(lInvokeResult.TypeInfo, lInvokeResult.AsOrdinal));
            end;
            tkFloat:
            begin
              AController.Render(FloatToStr(lInvokeResult.AsExtended, GetDefaultFormatSettings));
            end;
            tkInteger:
            begin
              AController.Render(IntToStr(lInvokeResult.AsInteger));
            end;
            tkInt64:
            begin
              AController.Render(IntToStr(lInvokeResult.AsInt64));
            end
            else
            begin
              RaiseSerializationError('Cannot serialize type ' + lInvokeResult.TypeInfo.Name);
            end;
          end;
        end;
      finally
        AController.fFreeList.Free;
        AController.OnAfterAction(AContext, AMethodName);
      end;
    end;
  finally
    try
      lBodyParameter.Free;
    except
      on E: Exception do
      begin
        LogE(Format('Cannot free Body object: [CLS: %s][MSG: %s]',
          [E.Classname, E.Message]));
      end;
    end;
    AController.MVCControllerBeforeDestroy;
  end;
end;

function WrapEndpointFilter(const AFilter: TMVCEndpointFilter; const AContext: TWebContext;
  const ANext: TMVCEndpointFilterNext): TMVCEndpointFilterNext;
begin
  Result :=
    function: IMVCResponse
    begin
      Result := AFilter(AContext, ANext);
    end;
end;

{ Same as InvokeControllerAction with the endpoint filters around it, the first registered being the
  outermost. ANext() of the innermost one runs the action, which renders its own answer: it returns nil.
  A filter that answers without calling ANext() returns the response to render, and the action is not run
  (as when a classic middleware handles OnBeforeControllerAction). }
procedure InvokeControllerActionThroughFilters(const AEngine: TMVCEngine; const AContext: TWebContext;
  const AController: TMVCController; const ARouterResult: TMVCRouterResult;
  const AMethodName: string; var AHandled: Boolean);
var
  lRouterResult: TMVCRouterResult;
  lActionRan, lActionHandled: Boolean;
  lNext: TMVCEndpointFilterNext;
  lResponse: IMVCResponse;
  I: Integer;
begin
  lRouterResult := ARouterResult;
  lActionRan := False;
  lActionHandled := False;
  lNext :=
    function: IMVCResponse
    begin
      lActionRan := True;
      InvokeControllerAction(AEngine, AContext, AController, lRouterResult, AMethodName, lActionHandled);
      Result := nil;
    end;
  for I := High(AEngine.fEndpointFilters) downto 0 do
    lNext := WrapEndpointFilter(AEngine.fEndpointFilters[I], AContext, lNext);
  AController.ContentType := BuildContentType(ARouterResult.ResponseContentMediaType,
    ARouterResult.ResponseContentCharset);
  lResponse := lNext();
  // the classic after-hooks are told that the request was handled when a filter answered instead of the action
  AHandled := lActionHandled or (not lActionRan);
  if lResponse <> nil then
  begin
    // what a filter answers is rendered as JSON, whatever the content type of the controller
    AController.ContentType := BuildContentType(TMVCMediaType.APPLICATION_JSON,
      AEngine.fConfigCache_DefaultContentCharset);
    TMVCRenderer.InternalRenderMVCResponse(AController, TMVCResponse(lResponse as TObject));
  end;
end;

function WrapHTTPFilter(const AEngine: TMVCEngine; const AFilter: TMVCHTTPFilter;
  const AContext: TWebContext; const ANext: TMVCHTTPFilterNext): TMVCHTTPFilterNext;
begin
  Result :=
    procedure
    begin
      try
        AFilter(AContext, ANext);
      except
        on Ex: Exception do
          // answered where it was raised: the filters around this one (trace, API guard, ...) then see
          // the status the client gets, instead of an exception unwinding past them
          AEngine.HandleDispatchException(Ex, nil, AContext);
      end;
    end;
end;

{ The HTTP filters around the whole request, the first registered being the outermost. Only reached when at
  least one filter is registered: a request without filters allocates nothing here. }
function DispatchRequestThroughHTTPFilters(const AEngine: TMVCEngine; const AContext: TWebContext;
  AParamsTable: TMVCRequestParamsTable; const AStopWatch: TStopWatch): Boolean;
var
  lStopWatch: TStopWatch;
  lDispatched: Boolean;
  lEnded: Boolean;
  lResult: Boolean;
  lNext: TMVCHTTPFilterNext;
  I: Integer;
begin
  lStopWatch := AStopWatch;
  lDispatched := False;
  lResult := False;
  lNext :=
    procedure
    begin
      lDispatched := True;
      lResult := AEngine.DispatchRequest(AContext, AParamsTable, lStopWatch);
    end;
  for I := High(AEngine.fHTTPFilters) downto 0 do
    lNext := WrapHTTPFilter(AEngine, AEngine.fHTTPFilters[I], AContext, lNext);
  lEnded := False;
  try
    lNext();
    if not lDispatched then
    begin
      lEnded := True;
      // a filter answered without calling ANext(): the request still ends as any other one does
      AContext.FreeSession;
      AEngine.ExecuteAfterRoutingMiddleware(AContext, True);
    end;
  except
    on Ex: Exception do
    begin
      // last-resort net: WrapHTTPFilter already answers what a filter raises (issue #933), so this
      // runs only when answering an exception failed, or FreeSession/AfterRouting raised above
      AEngine.HandleDispatchException(Ex, nil, AContext);
      // the request was neither dispatched nor ended: end it as one answered by a filter
      if not (lDispatched or lEnded) then
        try
          AContext.FreeSession;
          AEngine.ExecuteAfterRoutingMiddleware(AContext, True);
        except
          on ExEnd: Exception do
            Log.Error('[%s] %s [PathInfo "%s"] - After Routing, after an HTTP filter raised',
              [ExEnd.Classname, ExEnd.Message, GetRequestShortDescription(AContext.Request)], LOGGERPRO_TAG);
        end;
    end;
  end;
  Result := lResult;
end;

function TMVCEngine.InternalExecuteAction(const AContext: TWebContext;
  AParamsTable: TMVCRequestParamsTable; const AStopWatch: TStopWatch): Boolean;
begin
  DefineDefaultResponseHeaders(AContext);
  DoWebContextCreateEvent(AContext);
  if Length(fHTTPFilters) = 0 then
    Result := DispatchRequest(AContext, AParamsTable, AStopWatch)
  else
    Result := DispatchRequestThroughHTTPFilters(Self, AContext, AParamsTable, AStopWatch);
end;

function TMVCEngine.DispatchRequest(const AContext: TWebContext;
  AParamsTable: TMVCRequestParamsTable; const AStopWatch: TStopWatch): Boolean;
var
  lHandled: Boolean;
  lRouterMethodToCallName: string;
  lRouterControllerClazzQualifiedClassName: string;
  lSelectedController: TMVCController;
  lRouterResult: TMVCRouterResult;
  lLocalTable: TMVCRouteTable;
  lMatched: Boolean;
  lRoutingPath: string;
  lRawPath: string;
  lDecodedPath: string;
  lNotFound: EMVCException;
begin
  Result := False;
  lHandled := False;
  lSelectedController := nil;
  try // only for lSelectedController
    try // global exception handler
      ExecuteBeforeRoutingMiddleware(AContext, lHandled);
      if not lHandled then
      begin
        lLocalTable := TMVCRouteTable(fRouteTable);
        { Issue #826: under ISAPI with a non-wildcard handler mapping,
          IIS strips the mapping prefix from RawPathInfo (or empties it
          entirely), which breaks routing. PathInfo always carries the
          full decoded path, so we fall back to it whenever RawPathInfo
          is empty or shorter than PathInfo (the strip signal). On all
          other adapters (Indy, WebBroker, HTTP.sys, Apache) the two
          values are equivalent except for percent-encoding, so the
          raw form is preferred to keep '%2F' inside path parameters. }
        lRawPath := AContext.Request.RawPathInfo;
        lDecodedPath := AContext.Request.PathInfo;
        if (lRawPath = '') or (Length(lRawPath) < Length(lDecodedPath)) then
          lRoutingPath := lDecodedPath
        else
          lRoutingPath := lRawPath;
        lMatched := TMVCRouter.ExecuteRouting(
          lRoutingPath,
          AContext.Request.HTTPMethod,
          AContext.Request.ContentType,
          AContext.Request.Accept,
          FControllers,
          FConfigCache_DefaultContentType,
          FConfigCache_DefaultContentCharset,
          FConfigCache_PathPrefix,
          AParamsTable,
          lRouterResult,
          lLocalTable);
        { [PERF] Save the table the callee may have just built. Passing
          TMVCRouteTable(fRouteTable) directly as a var parameter would
          silently orphan every new table because the typecast is not a
          writable L-value on the caller side - so we use an explicit
          local var and assign back here. }
        fRouteTable := lLocalTable;
        if lMatched then
        begin
          try
            if lRouterResult.ControllerCreateAction <> nil then
            begin
              lSelectedController := lRouterResult.ControllerCreateAction();
            end
            else if lRouterResult.ControllerInjectableConstructor <> nil then
            begin
              lSelectedController := CreateControllerWithDependencies(
                AContext,
                lRouterResult.ControllerClazz,
                lRouterResult.ControllerInjectableConstructor);
            end
            else
            begin
              lSelectedController := lRouterResult.ControllerClazz.Create;
            end;
          except
            on Ex: Exception do
            begin
              Log.Error('[%s] %s [PathInfo "%s"] - Cannot create controller',
                [Ex.Classname, Ex.Message, GetRequestShortDescription(AContext.Request)], LOGGERPRO_TAG);
              raise EMVCException.Create(http_status.InternalServerError,
                'Cannot create controller (see log for more info)');
            end;
          end;
          lRouterMethodToCallName := lRouterResult.MethodToCall.Name;
          lRouterControllerClazzQualifiedClassName := lRouterResult.ControllerClazz.QualifiedClassName;

          MVCFramework.Logger.InitThreadVars;

          AContext.SetMatchedAction(lRouterControllerClazzQualifiedClassName, lRouterMethodToCallName);
          lSelectedController.Engine := Self;
          lSelectedController.Context := AContext;
          AContext.ParamsTable := AParamsTable;
          ExecuteBeforeControllerActionMiddleware(
            AContext,
            lRouterControllerClazzQualifiedClassName,
            lRouterMethodToCallName,
            lHandled);
          if not lHandled then
          begin
            if Length(fEndpointFilters) = 0 then
              InvokeControllerAction(Self, AContext, lSelectedController, lRouterResult, lRouterMethodToCallName, lHandled)
            else
              InvokeControllerActionThroughFilters(Self, AContext, lSelectedController, lRouterResult, lRouterMethodToCallName, lHandled);
            AContext.Response.ContentType := lSelectedController.ContentType;
            Result := True; //handled
          end; //if not handled by OnBeforeControllerActionMiddleware
          ExecuteAfterControllerActionMiddleware(AContext,
            lRouterControllerClazzQualifiedClassName,
            lRouterMethodToCallName,
            lHandled);
          AContext.Data['__duration'] := Format('%dms', [AStopWatch.ElapsedMilliseconds]);
          fOnRouterLog(rlsRouteFound, AContext);
        end
        else // execute-routing
        begin
          if Config[TMVCConfigKey.AllowUnhandledAction] = 'false' then
          begin
            AContext.Response.StatusCode := http_status.NotFound;
            AContext.Response.ReasonString := 'Not Found';
            AContext.Data['__duration'] := Format('%dms', [AStopWatch.ElapsedMilliseconds]);
            fOnRouterLog(rlsRouteNotFound, AContext);
            lNotFound := EMVCException.Create(HTTP_STATUS.NotFound, 'Not Found');
            try
              if not CustomExceptionHandling(lNotFound, nil, AContext) then
              begin
                SendHTTPStatus(AContext, HTTP_STATUS.NotFound);
              end;
            finally
              lNotFound.Free;
            end;
          end
          else
          begin
            AContext.Response.FlushOnDestroy := False;
          end;
        end; // end-execute-routing
      end; // if not handled by beforerouting
    except
      on Ex: Exception do
      begin
        HandleDispatchException(Ex, lSelectedController, AContext);
        AContext.Data['__duration'] := Format('%dms', [AStopWatch.ElapsedMilliseconds]);
        fOnRouterLog(rlsRouteFound, AContext);
      end;
    end;
    try
      AContext.FreeSession;
      ExecuteAfterRoutingMiddleware(AContext, lHandled);
    except
      on Ex: Exception do
      begin
        if not CustomExceptionHandling(Ex, lSelectedController, AContext) then
        begin
          Log.Error('[%s] %s [PathInfo "%s"] - %d %s - After Routing Exception Handler',
            [
              Ex.Classname,
              Ex.Message,
              GetRequestShortDescription(AContext.Request),
              HTTP_STATUS.InternalServerError,
              HTTP_STATUS.ReasonStringFor(HTTP_STATUS.InternalServerError)
            ], LOGGERPRO_TAG);
          if Assigned(lSelectedController) then
          begin
            { middlewares *must* not raise unhandled exceptions }
            lSelectedController.ResponseStatus(HTTP_STATUS.InternalServerError);
            lSelectedController.Render(Ex);
          end
          else
          begin
            { Same reasoning as TMVCRenderer.Render(AException): outside DEBUG
              neither the class name nor the raw message reaches the client. }
            {$IFDEF DEBUG}
            SendHTTPStatus(AContext, http_status.InternalServerError,
              Format('[%s] %s', [Ex.Classname, Ex.Message]), Ex.Classname);
            {$ELSE}
            SendHTTPStatus(AContext, http_status.InternalServerError, MVCClientSafeExceptionMessage(Ex));
            {$ENDIF}
          end;
        end;
      end;
    end;
  finally
    FreeAndNil(lSelectedController);
  end;
end;

procedure TMVCEngine.ExecuteAfterControllerActionMiddleware(const AContext: TWebContext;
  const AControllerQualifiedClassName: string; const AActionName: string;
  const AHandled: Boolean);
var
  I: Integer;
begin
  for I := 0 to FMiddlewares.Count - 1 do
  begin
    FMiddlewares[I].OnAfterControllerAction(AContext, AControllerQualifiedClassName, AActionName, AHandled);
  end;
end;

procedure TMVCEngine.ExecuteAfterRoutingMiddleware(const AContext: TWebContext;
  const AHandled: Boolean);
var
  I: Integer;
begin
  for I := 0 to FMiddlewares.Count - 1 do
  begin
    FMiddlewares[I].OnAfterRouting(AContext, AHandled);
  end;
end;

procedure TMVCEngine.ExecuteBeforeControllerActionMiddleware(const AContext: TWebContext;
  const AControllerQualifiedClassName: string; const AActionName: string; var AHandled: Boolean);
var
  Middleware: IMVCMiddleware;
begin
  if not AHandled then
  begin
    for Middleware in FMiddlewares do
    begin
      Middleware.OnBeforeControllerAction(AContext, AControllerQualifiedClassName, AActionName,
        AHandled);
      if AHandled then
      begin
        Break;
      end;
    end;
  end;
end;

procedure TMVCEngine.ExecuteBeforeRoutingMiddleware(const AContext: TWebContext;
  var AHandled: Boolean);
var
  Middleware: IMVCMiddleware;
begin
  if not AHandled then
  begin
    for Middleware in FMiddlewares do
    begin
      Middleware.OnBeforeRouting(AContext, AHandled);
      if AHandled then
      begin
        Break;
      end;
    end;
  end;
end;

class function TMVCEngine.ExtractSessionIdFromWebRequest(const AWebRequest: TWebRequest; out SessionCookieMustSent: Boolean): string;
begin
  SessionCookieMustSent := False;
  Result := AWebRequest.CookieFields.Values[TMVCConstants.SESSION_TOKEN_NAME];
  if Result.IsEmpty then
  begin
    Result := AWebRequest.QueryFields.Values[TMVCConstants.SESSION_TOKEN_NAME];
    SessionCookieMustSent := not Result.IsEmpty;
  end;
  if not Result.IsEmpty then
  begin
    Result := TIdURI.URLDecode(Result);
    { Decoding happens here, so this is the first point where a '..', a drive
      letter or a UNC prefix could appear in the id. An id that this engine
      cannot have issued is dropped instead of being passed on: the caller then
      starts a fresh session, which is what already happens for any id it does
      not recognise. Both the file store (file name) and the database store
      (query) consume this value. }
    if not IsValidSessionID(Result) then
    begin
      Result := '';
      SessionCookieMustSent := False;
    end;
  end;
end;

class function TMVCEngine.ExtractSessionIdFromRequest(const ARequest: TMVCWebRequest; out SessionCookieMustSent: Boolean): string;
begin
  SessionCookieMustSent := False;
  Result := ARequest.Cookie(TMVCConstants.SESSION_TOKEN_NAME);
  if Result.IsEmpty then
  begin
    Result := ARequest.QueryStringParam(TMVCConstants.SESSION_TOKEN_NAME);
    SessionCookieMustSent := not Result.IsEmpty;
  end;
  if not Result.IsEmpty then
  begin
    Result := TIdURI.URLDecode(Result);
    { Decoding happens here, so this is the first point where a '..', a drive
      letter or a UNC prefix could appear in the id. An id that this engine
      cannot have issued is dropped instead of being passed on: the caller then
      starts a fresh session, which is what already happens for any id it does
      not recognise. Both the file store (file name) and the database store
      (query) consume this value. }
    if not IsValidSessionID(Result) then
    begin
      Result := '';
      SessionCookieMustSent := False;
    end;
  end;
end;

procedure TMVCEngine.FillActualParamsForAction(const ASelectedController: TMVCController;
  const AContext: TWebContext; const AActionFormalParams: TArray<TRttiParameter>;
  const AActionName: string; var AActualParams: TArray<TValue>; out ABodyParameter: TObject);
var
  lParamName: string;
  I: Integer;
  lStrValue: string;
  lFromBodyAttribute: MVCFromBodyAttribute;
  lFromQueryStringAttribute: MVCFromQueryStringAttribute;
  lFromContentFieldAttribute: MVCFromContentFieldAttribute;
  lFromHeaderAttribute: MVCFromHeaderAttribute;
  lFromCookieAttribute: MVCFromCookieAttribute;
  lInjectAttribute: MVCInjectAttribute;
  lAttributeInjectedParamCount: Integer;
  lInjectedParamValue: string;
  lInjectedMultiParamValue: TArray<String>;
  lList: IMVCList;
  lItemClass: TClass;
  lIntf, lOutIntf: IInterface;
begin
  ABodyParameter := nil;
  lAttributeInjectedParamCount := 0;
  SetLength(AActualParams, Length(AActionFormalParams));
  for I := 0 to Length(AActionFormalParams) - 1 do
  begin
    lParamName := AActionFormalParams[I].name;
    if Length(AActionFormalParams[I].GetAttributes) > 0 then
    begin
      // Let's check how to inject this parameter
      if TRttiUtils.HasAttribute<MVCFromBodyAttribute>(AActionFormalParams[I], lFromBodyAttribute)
      then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        if AActionFormalParams[I].ParamType.QualifiedName <> 'System.string' then
        begin
          ABodyParameter := TRttiUtils.CreateObject(AActionFormalParams[I].ParamType.QualifiedName);
          if TDuckTypedList.CanBeWrappedAsList(ABodyParameter, lList) then
          begin
            lItemClass := TMVCAbstractSerializer(ASelectedController.Serializer).GetObjectTypeOfGenericList(ABodyParameter.ClassInfo);
            ASelectedController.Serializer.DeserializeCollection(ASelectedController.Context.Request.Body,
              ABodyParameter, lItemClass, stDefault, [], lFromBodyAttribute.RootNode);
          end
          else
          begin
            ASelectedController.Serializer(AContext.Request.ContentType, True).DeserializeObject(ASelectedController.Context.Request.Body,
              ABodyParameter, stDefault, [], lFromBodyAttribute.RootNode);
          end;
          // Automatic validation for objects with validation attributes (OPT-IN)
          if (lFromBodyAttribute.BodyValidation = bvValidate)
            and TMVCValidationEngine.IsValidatableClass(ABodyParameter.ClassType) then
            TMVCValidationEngine.ValidateAndRaise(ABodyParameter);
          AActualParams[I] := ABodyParameter;
        end
        else
        begin
          AActualParams[I] := ASelectedController.Context.Request.Body;
          Continue;
        end;
      end
      else if TRttiUtils.HasAttribute<MVCFromQueryStringAttribute>(AActionFormalParams[I],
        lFromQueryStringAttribute) then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        // every host hands the value over decoded: decoding again turned %2541 into A
        lInjectedParamValue := AContext.Request.QueryStringParam(lFromQueryStringAttribute.ParamName);
        HandleDefaultValueForInjectedParameter(lInjectedParamValue, lFromQueryStringAttribute);
        AActualParams[I] := GetActualParam(AActionFormalParams[I], lInjectedParamValue);
      end
      else if TRttiUtils.HasAttribute<MVCFromContentFieldAttribute>(AActionFormalParams[I],
        lFromContentFieldAttribute) then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        if AActionFormalParams[I].ParamType.QualifiedName.StartsWith('System.TArray<System.', True) then
        begin
          lInjectedMultiParamValue := AContext.Request.ContentParamsMulti[lFromContentFieldAttribute.ParamName];
          AActualParams[I] := GetActualParamMulti(AActionFormalParams[I], lInjectedMultiParamValue);
        end
        else
        begin
          lInjectedParamValue := AContext.Request.ContentParam(lFromContentFieldAttribute.ParamName);
          HandleDefaultValueForInjectedParameter(lInjectedParamValue, lFromContentFieldAttribute);
          AActualParams[I] := GetActualParam(AActionFormalParams[I], lInjectedParamValue);
        end;
      end
      else if TRttiUtils.HasAttribute<MVCFromHeaderAttribute>(AActionFormalParams[I],
        lFromHeaderAttribute) then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        lInjectedParamValue := AContext.Request.GetHeader(lFromHeaderAttribute.ParamName);
        HandleDefaultValueForInjectedParameter(lInjectedParamValue, lFromHeaderAttribute);
        AActualParams[I] := GetActualParam(AActionFormalParams[I], lInjectedParamValue);
      end
      else if TRttiUtils.HasAttribute<MVCFromCookieAttribute>(AActionFormalParams[I],
        lFromCookieAttribute) then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        lInjectedParamValue := AContext.Request.Cookie(lFromCookieAttribute.ParamName);
        HandleDefaultValueForInjectedParameter(lInjectedParamValue, lFromCookieAttribute);
        AActualParams[I] := GetActualParam(AActionFormalParams[I], lInjectedParamValue);
      end
      else if TRttiUtils.HasAttribute<MVCInjectAttribute>(AActionFormalParams[I],
        lInjectAttribute) then
      begin
        Inc(lAttributeInjectedParamCount, 1);
        lIntf := AContext.ServiceContainerResolver.Resolve(AActionFormalParams[I].ParamType.Handle, lInjectAttribute.ServiceName);
        Supports(lIntf, AActionFormalParams[I].ParamType.Handle.TypeData.GUID, lOutIntf);
        TValue.Make(@lOutIntf, AActionFormalParams[I].ParamType.Handle, AActualParams[I]);
      end
      else
      begin
        raise EMVCException.Create(http_status.InternalServerError,
          'Unknown custom attribute on action parameter: ' + AActionFormalParams[I].name +
          '. [HINT: Allowed attributes are MVCFromBody, MVCFromQueryString, MVCFromHeader, MVCFromCookie, MVCInject]');
      end;
      Continue;
    end;

    // From now on we'll check for url mapped parameters
    if not AContext.Request.SegmentParam(lParamName, lStrValue) then
    begin
      raise EMVCException.CreateFmt(http_status.BadRequest,
        'Invalid parameter "%s" for action "%s" (Hint: Here parameters names are case-sensitive)',
        [lParamName, AContext.ActionQualifiedName]);
    end;
    AActualParams[I] := GetActualParam(AActionFormalParams[I], lStrValue);
  end;

  if (AContext.Request.SegmentParamsCount + lAttributeInjectedParamCount) <>
    Length(AActionFormalParams) then
  begin
    raise EMVCException.CreateFmt(http_status.BadRequest,
      'Parameters count mismatch (expected %d actual %d) for action "%s"',
      [Length(AActionFormalParams), AContext.Request.SegmentParamsCount, AContext.ActionQualifiedName]);
  end;
end;

procedure TMVCEngine.FixUpWebModule;
begin
  if FWebModule = nil then Exit; // standalone mode
  FSavedOnBeforeDispatch := FWebModule.BeforeDispatch;
  FWebModule.BeforeDispatch := OnBeforeDispatch;
end;

function TMVCEngine.GetActualParam(const AFormalParam: TRttiParameter;
  const AStringValue: String): TValue;
begin
  // Shared value coercion (see MVCFramework.Serializer.Commons). The minimal
  // API argument resolver routes through the same function, so controller
  // actions and minimal handlers bind primitives identically.
  Result := MVCStringToTValue(AStringValue, AFormalParam.ParamType.Handle,
    AFormalParam.name);
end;

function TMVCEngine.GetActualParamMulti(const AFormalParam: TRttiParameter;
  const AStringMultiValue: TArray<String>): TValue;
var
  lTValueArray: TArray<TValue>;
  I: Integer;
begin
  case AFormalParam.ParamType.TypeKind of
    tkDynArray:
      begin
        SetLength(lTValueArray, Length(AStringMultiValue));
        if SameText(AFormalParam.ParamType.QualifiedName, 'System.TArray<System.string>') then
        begin
          for I := 0 to High(lTValueArray) do
            lTValueArray[I] := AStringMultiValue[I];
        end else if SameText(AFormalParam.ParamType.QualifiedName, 'System.TArray<System.Int64>') then
        begin
          for I := 0 to High(lTValueArray) do
            lTValueArray[I] := StrToInt64(AStringMultiValue[I]);
        end else if AFormalParam.ParamType.QualifiedName.StartsWith('System.TArray<System.Int', True) then
        begin
          for I := 0 to High(lTValueArray) do
            lTValueArray[I] := StrToInt(AStringMultiValue[I]);
        end else if AFormalParam.ParamType.QualifiedName.StartsWith('System.TArray<System.boolean', True) then
        begin
          for I := 0 to High(lTValueArray) do
            lTValueArray[I] := StrToBool(AStringMultiValue[I]);
        end
        else
        begin
          raise EMVCException.CreateFmt('Invalid type for dynamic array parameter "%s". Allowed types are ' +
            'TArray<String>, TArray<Integer>, TArray<Int64>', [AFormalParam.name]);
        end;
        Result := TValue.FromArray(AFormalParam.ParamType.Handle, lTValueArray);
      end
  else
    begin
      raise EMVCException.CreateFmt(http_status.BadRequest,
        'Invalid type for parameter %s. Allowed types are ' + ALLOWED_TYPED_ACTION_PARAMETERS_TYPES,
        [AFormalParam.name]);
    end
  end;
end;

function TMVCEngine.GetViewEngineClass: TMVCViewEngineClass;
begin
  if FViewEngineClass = nil then
    raise EMVCConfigException.Create
      ('No View Engine configured. [HINT: Use TMVCEngine.SetViewEngine() to set a valid view engine]');
  Result := FViewEngineClass;
end;

procedure TMVCEngine.HandleDefaultValueForInjectedParameter(var InjectedParamValue: String;
  const InjectableParamAttribute: MVCInjectableParamAttribute);
begin
  if InjectedParamValue.IsEmpty then
  begin
    if InjectableParamAttribute.CanBeUsedADefaultValue then
    begin
      InjectedParamValue := InjectableParamAttribute.DefaultValueAsString;
    end
    else
    begin
      raise EMVCException.CreateFmt
        ('Required parameter "%s" injected using "%s" has not provided and cannot be used a default value for it',
        [InjectableParamAttribute.ParamName, InjectableParamAttribute.Classname]);
    end;
  end;
end;

procedure TMVCEngine.SendHTTPStatus(const AContext: TWebContext; const HTTPStatusCode: Integer;
  const AReasonString: string; const AClassName: string);
var
  lSer: IMVCSerializer; lError: TMVCErrorResponse;
  lIgnored: TMVCIgnoredList;
  lContentType, lItem: String;
  lPreferredAcceptContentType: TArray<string>;
begin
  lPreferredAcceptContentType := [
    AContext.Request.BestAccept,
    FConfigCache_DefaultContentType,
    TMVCMediaType.TEXT_HTML,
    TMVCMediaType.TEXT_PLAIN];

  lError := TMVCErrorResponse.Create;
  try
    lError.Classname := AClassName;
    lError.StatusCode := HTTPStatusCode;
    lError.Message := IfThen(not AReasonString.IsEmpty, AReasonString, HTTP_STATUS.ReasonStringOrEmpty(HTTPStatusCode));

    lIgnored := ['ObjectDictionary'];
    if lError.fAppErrorCode = 0 then
      lIgnored := lIgnored + ['AppErrorCode'];
    if lError.Data = nil then
      lIgnored := lIgnored + ['Data'];
    if lError.Classname.IsEmpty then
      lIgnored := lIgnored + ['ClassName'];
    if lError.DetailedMessage.IsEmpty then
      lIgnored := lIgnored + ['DetailedMessage'];
    if lError.Items.Count = 0 then
    begin
      lIgnored := lIgnored + ['Items'];
    end;

    for lItem in lPreferredAcceptContentType do
    begin
      lSer := Serializer(lItem, False);
      if lSer <> nil then
      begin
        lContentType := lItem;
        Break;
      end;
    end;
    if lSer = nil then
    begin
      raise EMVCConfigException.Create('Cannot find a proper serializer among ' + string.Join(',', lPreferredAcceptContentType));
    end;

    AContext.Response.SetContentType(
      BuildContentType(lItem, AContext.Config[TMVCConfigKey.DefaultContentCharset]));
    AContext.Response.SetContent(lSer.SerializeObject(lError, stDefault, lIgnored));
    // the phrase comes from the RFC 9110 table (set with the status): the
    // message is request text ("Unknown HTTP method [PROPFIND]"), body and log only
    AContext.Response.SetStatusCode(HTTPStatusCode);
  finally
    lError.Free;
  end;
end;

procedure TMVCEngine.LoadSystemControllers;
begin
  if FConfig[TMVCConfigKey.LoadSystemControllers] = 'true' then
  begin
    LogI('Loading System Controllers');
    AddController(TMVCSystemController);
  end;
end;

procedure TMVCEngine.OnBeforeDispatch(ASender: TObject; ARequest: TWebRequest;
  AResponse: TWebResponse; var AHandled: Boolean);
begin
  AHandled := False;
  { there is a bug in WebBroker Linux on 10.2.1 tokyo }
  // if Assigned(FSavedOnBeforeDispatch) then
  // begin
  // FSavedOnBeforeDispatch(ASender, ARequest, AResponse, AHandled);
  // end;

  if IsShuttingDown then
  begin
    AResponse.StatusCode := http_status.ServiceUnavailable;
    AResponse.ReasonString := HTTP_STATUS.ReasonStringFor(http_status.ServiceUnavailable);
    AResponse.ContentType := TMVCMediaType.TEXT_PLAIN;
    AResponse.Content := 'Server is shutting down';
    AHandled := True;
  end;

  if not AHandled then
  begin
    try
      AHandled := ExecuteAction(ASender, ARequest, AResponse);
      if not AHandled then
      begin
        AResponse.ContentStream := nil;
      end;
    except
      on E: Exception do
      begin
        Log.Error('[%s] %s', [E.Classname, E.Message], LOGGERPRO_TAG);

        AResponse.StatusCode := http_status.InternalServerError; // default is Internal Server Error
        if E is EMVCException then
        begin
          AResponse.StatusCode := (E as EMVCException).HTTPStatusCode;
        end;
        // a raw TWebResponse: without this the host's own phrase table answers
        AResponse.ReasonString := HTTP_STATUS.ReasonStringOrEmpty(AResponse.StatusCode);

        AResponse.Content := E.Message;
        AResponse.SendResponse;
        AHandled := True;
      end;
    end;
  end;
end;

procedure TMVCEngine.OnWebContextCreate(
  const WebContextCreateEvent: TWebContextCreateEvent);
begin
  fWebContextCreateEvent := WebContextCreateEvent;
end;

procedure TMVCEngine.OnWebContextDestroy(
  const WebContextDestroyEvent: TWebContextDestroyEvent);
begin
  fWebContextDestroyEvent := WebContextDestroyEvent;
end;

function TMVCEngine.PublishObject(const AObjectCreatorDelegate: TMVCObjectCreatorDelegate;
      const AURLSegment: string; ExceptionHandler: TMVCJSONRPCExceptionHandlerProc = nil): TMVCEngine;
begin
  Result := AddController(TMVCJSONRPCPublisher,
    function: TMVCController
    begin
      Result := TMVCJSONRPCPublisher.Create(AObjectCreatorDelegate(),
        True, ExceptionHandler);
    end, AURLSegment);
end;

procedure TMVCEngine.RegisterDefaultsSerializers;
var lDefaultSerializerContentType: string;
begin
  fSerializers.OnValueNotify := SerializersChanged;
  // lDefaultSerializerContentType := BuildContentType(TMVCMediaType.APPLICATION_JSON, TMVCCharset.UTF_8);
  // if not FSerializers.ContainsKey(lDefaultSerializerContentType) then
  // begin
  // FSerializers.Add(lDefaultSerializerContentType, TMVCJSONDataObjectsSerializer.Create);
  // end;

  // register the same serializer without the charset in the contenttype
  lDefaultSerializerContentType := BuildContentType(TMVCMediaType.APPLICATION_JSON, '');
  if not FSerializers.ContainsKey(lDefaultSerializerContentType) then
  begin
    // assigned before Add: SerializersChanged compares what is stored with it
    fBuiltinJSONSerializer := TMVCJSONDataObjectsSerializer.Create(Config);
    fBuiltinJSONSerializerObj := fBuiltinJSONSerializer as TObject;
    fBuiltinTypeSerializersBaseline := TMVCAbstractSerializer(fBuiltinJSONSerializerObj).TypeSerializersChangeCount;
    FSerializers.Add(lDefaultSerializerContentType, fBuiltinJSONSerializer);
  end;

  // this is used only for exceptions (dt 2020-09-16)
  lDefaultSerializerContentType := BuildContentType(TMVCMediaType.TEXT_HTML, '');
  if not FSerializers.ContainsKey(lDefaultSerializerContentType) then
  begin
    FSerializers.Add(lDefaultSerializerContentType, TMVCHTMLSerializer.Create(Config));
  end;

  // this is used only for TMVCError (dt 2024-02-22)
  lDefaultSerializerContentType := BuildContentType(TMVCMediaType.TEXT_PLAIN, '');
  if not FSerializers.ContainsKey(lDefaultSerializerContentType) then
  begin
    FSerializers.Add(lDefaultSerializerContentType, TMVCTextSerializer.Create(Config));
  end;

  // required for [MVCFromBody] with application/x-www-form-urlencoded (HTML form POST)
  lDefaultSerializerContentType := BuildContentType(TMVCMediaType.APPLICATION_FORM_URLENCODED, '');
  if not FSerializers.ContainsKey(lDefaultSerializerContentType) then
  begin
    FSerializers.Add(lDefaultSerializerContentType, TMVCURLEncodedSerializer.Create(Config));
  end;
end;

procedure TMVCEngine.SerializersChanged(Sender: TObject; const Item: IMVCSerializer; Action: TCollectionNotification);
var
  lStored: IMVCSerializer;
begin
  // Notified on every change of the dictionary, which carries the value and not the key: read the key again
  fJSONSerializerIsBuiltin := Assigned(fBuiltinJSONSerializer) and
    fSerializers.TryGetValue(TMVCMediaType.APPLICATION_JSON, lStored) and (lStored = fBuiltinJSONSerializer);
end;

function TMVCEngine.RegisterRoute(const AURLSegment: string; const AControllerClazz: TMVCControllerClazz): TMVCEngine;
begin
  Result := AddController(AControllerClazz, AURLSegment);
end;

procedure TMVCEngine.ResponseErrorPage(const AException: Exception; const ARequest: TWebRequest;
const AResponse: TWebResponse);
begin
  // An error page must report a 5xx status, not 200 (a 200 hides the failure
  // from clients and monitoring).
  AResponse.StatusCode := http_status.InternalServerError;
  AResponse.ContentType := TMVCMediaType.TEXT_PLAIN;
  {$IFDEF DEBUG}
  AResponse.SetCustomHeader('x-mvc-error', AException.Classname + ': ' + AException.Message);
  AResponse.Content := Config[TMVCConfigKey.ServerName] + ' ERROR:' + sLineBreak +
    'Exception raised of class: ' + AException.Classname + sLineBreak +
    '***********************************************' + sLineBreak + AException.Message +
    sLineBreak + '***********************************************';
  {$ELSE}
  // Do not leak the exception class/message to the client in production; log it
  // server-side instead.
  LogException(AException, 'Unhandled exception rendered by ResponseErrorPage');
  AResponse.Content := Config[TMVCConfigKey.ServerName] + ' ERROR: Internal Server Error';
  {$ENDIF}
end;

procedure TMVCEngine.SaveCacheConfigValues;
var
  lMaxReq: string;
  lCache: string;
begin
  FConfigCache_MaxRequestSize := StrToInt64Def(Config[TMVCConfigKey.MaxRequestSize],
    TMVCConstants.DEFAULT_MAX_REQUEST_SIZE);
  FConfigCache_ExposeServerSignature := Config[TMVCConfigKey.ExposeServerSignature] = 'true';
  FConfigCache_ServerSignature := Config[TMVCConfigKey.ServerName];
  FConfigCache_ExposeXPoweredBy := Config[TMVCConfigKey.ExposeXPoweredBy] = 'true';
  FConfigCache_DefaultContentType := Config[TMVCConfigKey.DefaultContentType];
  FConfigCache_DefaultContentCharset := Config[TMVCConfigKey.DefaultContentCharset];
  FConfigCache_PathPrefix := Config[TMVCConfigKey.PathPrefix];
  FConfigCache_UseViewCache := Config[TMVCConfigKey.ViewCache] = 'true';

  // Surface the effective configuration at startup, one short line per key.
  // The minimal-API scaffolds no longer pass a config callback, so these
  // values are otherwise invisible in user code: logging them here keeps the
  // active settings discoverable (defaults plus any callback override).
  if FConfigCache_MaxRequestSize mod 1048576 = 0 then
    lMaxReq := IntToStr(FConfigCache_MaxRequestSize div 1048576) + ' MiB'
  else
    lMaxReq := IntToStr(FConfigCache_MaxRequestSize) + ' bytes';
  if FConfigCache_UseViewCache then
    lCache := 'on'
  else
    lCache := 'off';
  LogI('Effective configuration:');
  LogI('  content-type : ' + FConfigCache_DefaultContentType);
  LogI('  charset      : ' + FConfigCache_DefaultContentCharset);
  LogI('  max-req-size : ' + lMaxReq);
  LogI('  view-path    : ' + Config[TMVCConfigKey.ViewPath] + ' (cache ' + lCache + ')');
end;

//class function TMVCEngine.SendSessionCookie(const aContext: TWebContext; aHttpOnly: Boolean; const aSessionId: string): string;
//var
//  lCookie: TCookie;
//  lSessionTimeout: Integer;
//begin
//  ClearSessionCookiesAlreadySet(AContext.Response.Cookies);
//  lCookie := AContext.Response.Cookies.Add;
//  lCookie.name := TMVCConstants.SESSION_TOKEN_NAME;
//  lCookie.Value := aSessionId;
//  lCookie.HttpOnly := aHttpOnly;
//  lSessionTimeout := aContext.GetSessionFactory.GetTimeout;
//
//  if lSessionTimeout = 0 then
//    lCookie.Expires := 0 // session cookie
//  else
//    lCookie.Expires := Now + OneMinute * lSessionTimeout;
//
//  lCookie.Path := '/';
//  Result := ASessionId;
//end;

function TMVCEngine.Serializer(const AContentType: string; const ARaiseExceptionIfNotExists: Boolean): IMVCSerializer;
var
  lContentMediaType: string;
  lContentCharSet: string;
begin
  SplitContentMediaTypeAndCharset(AContentType.ToLower, lContentMediaType, lContentCharSet);
  // the one registered for the type or, for application/<x>+json, the application/json one
  if not FindSerializer(FSerializers, lContentMediaType, Result) then
  begin
    if ARaiseExceptionIfNotExists then
    begin
      raise EMVCException.CreateFmt('The serializer for %s could not be found. [HINT] Register on TMVCEngine instance using "AddSerializer" method.',
        [lContentMediaType]);
    end
    else
    begin
      Result := nil;
    end;
  end;
end;

function TMVCEngine.SetExceptionHandler(const AExceptionHandlerProc: TMVCExceptionHandlerProc)
  : TMVCEngine;
begin
  FOnException := AExceptionHandlerProc;
  Result := Self;
end;

function TMVCEngine.SetViewEngine(const AViewEngineClass: TMVCViewEngineClass): TMVCEngine;
begin
  FViewEngineClass := AViewEngineClass;
  Result := Self;
end;

// Public entry point so minimal-API dispatch (and filters) can delegate an
// exception to the engine's configured exception handler (UseExceptionHandler /
// SetExceptionHandler). Returns True if the handler produced the response.
function TMVCEngine.HandleException(const E: Exception;
  const AContext: TWebContext): Boolean;
begin
  Result := CustomExceptionHandling(E, nil, AContext);
end;

function TMVCEngine.ErrorViewExists(const AContext: TWebContext;
  const AViewName: string): Boolean;
var
  lViewPath: string;
  lFile: string;
begin
  lViewPath := AContext.Config[TMVCConfigKey.ViewPath];
  if not TDirectory.Exists(lViewPath) then
    lViewPath := TPath.Combine(
      TPath.GetDirectoryName(GetModuleName(HInstance)), lViewPath);
  lFile := TPath.Combine(lViewPath,
    AViewName + '.' + AContext.Config[TMVCConfigKey.DefaultViewFileExtension]);
  Result := TFile.Exists(lFile);
end;


function TMVCEngine.UseExceptionHandler(const AErrorViewName, AAppName: string;
  const AOptions: TMVCExceptionHandlerOptions): TMVCEngine;
var
  lAppName: string;
begin
  if AAppName <> '' then
    lAppName := AAppName
  else
    lAppName := TPath.GetFileNameWithoutExtension(GetModuleName(HInstance));
  Result := SetExceptionHandler(
    procedure(E: Exception; SelectedController: TMVCController;
      WebContext: TWebContext; var Handled: Boolean)
    var
      lStatus: Integer;
      lMsg: string;
      lReason: string;
      lView: TMVCBaseViewEngine;
      lSB: TStringBuilder;
    begin
      Handled := False;
      if E = nil then
        lStatus := WebContext.Response.StatusCode
      else if E is EMVCException then
        lStatus := EMVCException(E).HTTPStatusCode
      else
        lStatus := HTTP_STATUS.InternalServerError;
      if lStatus < 400 then
        lStatus := HTTP_STATUS.InternalServerError;
      try
        lReason := HTTP_STATUS.ReasonStringFor(lStatus);
      except
        lReason := 'Error';
      end;

      if Assigned(E) and (ehShowDetails in AOptions) then
        lMsg := E.Message
      else
        lMsg := '';

      // Browser detection for the HTML error page: require an explicit text/html
      // in Accept. A bare wildcard (Accept: */*, the curl / HTTP-library default)
      // is NOT treated as an HTML preference, so API clients keep the framework's
      // default RFC 7807 problem+json rendering unchanged.
      if not ((AnsiPos('text/html', LowerCase(WebContext.Request.Accept)) > 0)
              and ErrorViewExists(WebContext, AErrorViewName)) then
        Exit;

      WebContext.ViewData['status']       := lStatus;
      WebContext.ViewData['statustext']   := lReason;
      WebContext.ViewData['error']        := lMsg;
      WebContext.ViewData['app_name']     := lAppName;
      WebContext.ViewData['dmvc_version'] := DMVCFRAMEWORK_VERSION;
      WebContext.ViewData['current_year'] := IntToStr(YearOf(Now));
      WebContext.ViewData['ispage']       := True;

      lView := nil;
      lSB := nil;
      try
        try
          // Creating the view engine can itself raise (e.g. no view engine
          // configured, or a custom engine constructor that throws). Keep it
          // inside the protected region so any failure degrades to the framework
          // default render instead of escaping the exception handler.
          lView := ViewEngineClass.Create(Self, WebContext, nil, WebContext.ViewData,
            TMVCMediaType.TEXT_HTML);
          lSB := TStringBuilder.Create;
          lView.Execute(AErrorViewName, lSB);
          // Response content is assigned only after a successful Execute, so the
          // Response is untouched if anything above raised.
          WebContext.Response.StatusCode := lStatus;
          WebContext.Response.ReasonString := lReason;
          WebContext.Response.ContentType := TMVCMediaType.TEXT_HTML;
          WebContext.Response.Content := lSB.ToString;
          Handled := True;
        except
          on Ex: Exception do
          begin
            // Setup/render threw; leave Handled=False so the framework default
            // error rendering runs instead.
            LogE(Format('UseExceptionHandler render failed: %s', [Ex.Message]));
            Handled := False;
          end;
        end;
      finally
        lSB.Free;
        lView.Free;
      end;
    end);
end;

{ TMVCBase }

class function TMVCBase.GetApplicationFileName: string;
begin
  Result := GetModuleName(HInstance);
end;

class function TMVCBase.GetApplicationFileNamePath: string;
begin
  Result := IncludeTrailingPathDelimiter(ExtractFilePath(GetApplicationFileName));
end;

function TMVCBase.GetConfig: TMVCConfig;
begin
  Result := Engine.Config;
end;

function TMVCBase.GetEngine: TMVCEngine;
begin
  if not Assigned(FEngine) then
    raise EMVCException.CreateFmt('MVCEngine not assigned to this %s instance.', [Classname]);
  Result := FEngine;
end;

procedure TMVCBase.SetEngine(const AValue: TMVCEngine);
begin
  FEngine := AValue;
end;

{ TMVCControllerDelegate }

constructor TMVCControllerDelegate.Create(const AClazz: TMVCControllerClazz;
const ACreateAction: TMVCControllerCreateAction; const AURLSegment: string = '');
begin
  inherited Create;
  FClazz := AClazz;
  FCreateAction := ACreateAction;
  FURLSegment := AURLSegment;
end;

{ TMVCStaticContents }

class function TMVCStaticContents.IsScriptableFile(const AStaticFileName: string;
const AConfig: TMVCConfig): Boolean;
begin
  Result := TPath.GetExtension(AStaticFileName).ToLower = '.' +
    AConfig[TMVCConfigKey.DefaultViewFileExtension].ToLower;
end;

class function TMVCStaticContents.IsStaticFile(const AViewPath, AWebRequestPath: string;
out ARealFileName: string; out AIsDirectoryTraversalAttack: Boolean): Boolean;
var lFileName: string; lWebRoot: string;
begin
  AIsDirectoryTraversalAttack := False;
  if TDirectory.Exists(AViewPath) then
  begin
    lWebRoot := TPath.GetFullPath(AViewPath);
  end
  else
  begin
    lWebRoot := TPath.GetFullPath(GetApplicationFileNamePath + AViewPath);
  end;

  lFileName := TPath.Combine(lWebRoot, AWebRequestPath.Replace('/', TPath.DirectorySeparatorChar));
{$IFDEF MSWINDOWS}
  { Checked on the request path, not on the combined name, which legitimately
    contains the drive colon. None of these is a traversal - the resolved file
    really does sit under the web root - but Win32 normalises them away, so they
    defeat any deny rule written on the name:
      f.txt::$DATA  alternate data stream, and ':' is not an invalid path char
      f.txt.        trailing dot and trailing space are stripped by the API
      SECRET~1.TXT  the 8.3 alias is a different string for the same file
      *  ?          HasValidPathChars(True) allows them on purpose
    The 8.3 form cannot be spotted here; the rest can. }
  if (Pos(':', AWebRequestPath) > 0) or (Pos('*', AWebRequestPath) > 0) or
    (Pos('?', AWebRequestPath) > 0) or AWebRequestPath.EndsWith('.') or
    AWebRequestPath.EndsWith(' ') then
  begin
    AIsDirectoryTraversalAttack := True;
    Exit(False);
  end;
{$ENDIF}
  if not TPath.HasValidPathChars(lFileName, True) then
  begin
    { Flagged like a traversal on purpose. The callers use this flag as their
      only reason to stop, and a path this function refuses to resolve must not
      be handed to the directory and SPA branches, which do no checking of
      their own. }
    AIsDirectoryTraversalAttack := True;
    Exit(False);
  end;

  lFileName := TPath.GetFullPath(lFileName);
  // AVOID PATH TRAVERSAL: the resolved file must live *under* the web root.
  // Compare against the web root with a trailing separator, otherwise a sibling
  // directory whose name merely starts with the web-root folder name (e.g.
  // "wwwroot-secret" vs "wwwroot") would pass the prefix test. On Windows the
  // file system is case-insensitive, so the comparison must be too.
  { Both sides get a trailing separator before the comparison. On the right it
    stops a sibling whose name merely starts with the web-root folder name
    ("wwwroot-secret" vs "wwwroot"); on the left it lets the web root itself
    through, which is what an empty request path resolves to - the directory
    request for "/static/". The separator is only for comparing, never for IO. }
  if not IncludeTrailingPathDelimiter(lFileName)
    .StartsWith(IncludeTrailingPathDelimiter(lWebRoot),
    {$IFDEF MSWINDOWS}True{$ELSE}False{$ENDIF}) then
  begin
    AIsDirectoryTraversalAttack := True;
    Exit(False);
  end;
  ARealFileName := lFileName;
  Result := TFile.Exists(ARealFileName);
end;

class procedure TMVCStaticContents.SendFile(
  const AFileName, AMediaType: string; AContext: TWebContext);
var
  FileDate: TDateTime;
  IfModifiedSinceDate: TDateTime;
  lIfModifiedSince: string;
begin
  if not FileExists(AFileName) then
  begin
    AContext.Response.StatusCode := 404;
  end
  else
  begin
    //https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/If-Modified-Since
    if AContext.Request.HTTPMethod in [httpGET, httpHEAD] then
    begin
      lIfModifiedSince := AContext.Request.Headers['If-Modified-Since'];
      FileDate := IndyFileAge(AFileName);
      if lIfModifiedSince <> '' then
      begin
        IfModifiedSinceDate := GMTToLocalDateTime(lIfModifiedSince);
        if (IfModifiedSinceDate <> 0) and (abs(IfModifiedSinceDate - FileDate) < 2 * (1 / (24 * 60 * 60))) then
        begin
          AContext.Response.ContentType := AMediaType;
          AContext.Response.StatusCode := 304;
          Exit;
        end
      end;
      AContext.Response.SetCustomHeader('Last-Modified', LocalDateTimeToHttpStr(FileDate));
      AContext.Response.SetContentStream(
        TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone), AMediaType);
    end
    else
    begin
      AContext.Response.SetContentStream(
        TFileStream.Create(AFileName, fmOpenRead or fmShareDenyNone), AMediaType);
    end;
  end;
end;

{ TMVCController }

procedure TMVCController.CheckIfMatch(const Data: String);
var
  lReqETag: String;
begin
  if Data.IsEmpty then
  begin
    raise EMVCException.Create(HTTP_STATUS.InternalServerError, 'Cannot calculate ETag using empty value');
  end;

  // https://developer.mozilla.org/en-US/docs/Web/HTTP/Headers/ETag#avoiding_mid-air_collisions
  lReqETag := GetIfMatch;
  if lReqETag.IsEmpty then
  begin
    raise EMVCException.Create(HTTP_STATUS.PreconditionFailed, 'If-Match header is empty');
  end;

  if lReqETag <> GetSHA1HashFromString(Data) then
  begin
    raise EMVCException.Create(HTTP_STATUS.PreconditionFailed, 'mid-air collisions detected (invalid "if-match" value), cannot update or delete resource.');
  end;
end;

constructor TMVCController.Create;
begin
  inherited Create;
  fViewModel := nil;
  fPageHeaders := nil;
  fPageFooters := nil;
end;

destructor TMVCController.Destroy;
begin
  fViewModel.Free;
  inherited Destroy;
end;

function TMVCController.GetClientId: string;
begin
  Result := Session[CLIENTID_KEY];
  if Result.IsEmpty then
    raise EMVCException.Create('Invalid ClientID' + sLineBreak +
      'Hint: Messaging extensions require a valid clientid. Did you call /messages/clients/YOUR_CLIENT_ID ?');
end;

function TMVCRenderer.AcceptedResponse(const Location: string;
  const Body: TObject; const Message: String): IMVCResponse;
var
  lRespBuilder: IMVCResponseBuilder;
begin
  lRespBuilder := MVCResponseBuilder;
  if not Location.IsEmpty then
  begin
    lRespBuilder.Header('location', Location)
  end;
  if Assigned(Body) then
  begin
    lRespBuilder.Body(Body, True);
  end;
  if not Message.IsEmpty then
  begin
    lRespBuilder.Body(Message);
  end;
  Result := lRespBuilder.StatusCode(HTTP_STATUS.Accepted).Build;
end;

function TMVCRenderer.BadRequestResponse: IMVCResponse;
begin
  Result := BadRequest;
end;

function TMVCRenderer.BadRequestResponse(const Error: TObject): IMVCResponse;
begin
  Result := BadRequest(Error);
end;

function TMVCRenderer.BadRequestResponse(const Message: String): IMVCResponse;
begin
  Result := BadRequest(Message);
end;

function TMVCRenderer.UnprocessableContentResponse: IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.UnprocessableEntity, nil);
end;

function TMVCRenderer.UnprocessableContentResponse(const Error: TObject): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.UnprocessableEntity, Error);
end;

function TMVCRenderer.UnauthorizedResponse(const Message: String): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.Unauthorized, nil, Message);
end;

function TMVCRenderer.UnprocessableContentResponse(const Message: String): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.UnprocessableEntity, nil, Message);
end;

function TMVCRenderer.ConflictResponse: IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.Conflict, nil);
end;

constructor TMVCRenderer.Create;
begin
  inherited;
  FContext := nil;
  FContentCharset := TMVCConstants.DEFAULT_CONTENT_CHARSET;
  FContentMediaType := TMVCConstants.DEFAULT_CONTENT_TYPE;
  FResponseStream := nil;
end;

function TMVCRenderer.CreatedResponse(const Location: string ; const Message: String): IMVCResponse;
begin
  Result := Created(Location, Message);
end;

destructor TMVCRenderer.Destroy;
begin
  FResponseStream.Free;
  inherited;
end;

function TMVCRenderer.ForbiddenResponse(const Message: String): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.Forbidden, nil, Message);
end;

function TMVCRenderer.CreatedResponse(const Location: string;
  const Body: TObject; const AOwns: Boolean): IMVCResponse;
begin
  if Assigned(Body) then
    Result := Created(Location, Body, AOwns)
  else
    Result := Created(Location);
end;

function TMVCRenderer.GetContentType: string;
begin
  Result := GetContext.Response.ContentType;
//  if Result.IsEmpty then
//  begin
//    Result := FContext.FConfig[MVCFramework.Commons.TMVCConfigKey.DefaultContentType];
//    GetContext.Response.ContentType := Result;
//    SplitContentMediaTypeAndCharset(Result, FContentMediaType, FContentCharset); //update FContentMediaType, FContentCharset
//  end;
end;

function TMVCRenderer.GetContext: TWebContext;
begin
  if not Assigned(FContext) then
    raise EMVCException.CreateFmt('Context is not set %s.', [Classname]);
  Result := FContext;
end;

function TMVCController.GetCurrentWebModule: TWebModule;
begin
  Result := Engine.WebModule;
end;

function TMVCController.ETagFromString(const Data: String): String;
begin
  Result := GetSHA1HashFromString(Data);
end;

procedure TMVCController.InternalToFree(aObject: TObject);
begin
  if not Assigned(fFreeList) then
  begin
    fFreeList := TObjectList<TObject>.Create(True);
  end;
  fFreeList.Add(aObject);
end;

procedure TMVCController.ToFree(aObject: TObject);
begin
  InternalToFree(aObject);
end;

function TMVCController.ToFree<T>(aObject: T): T;
begin
  InternalToFree(aObject);
  Result := aObject;
end;

function TMVCController.GetIfMatch: String;
begin
  Result := Context.Request.GetHeader('If-Match');
end;

function TMVCController.GetIfNoneMatch: String;
begin
  Result := Context.Request.GetHeader('If-None-Match');
end;

function TMVCController.GetRenderedView(const AViewNames: TArray<string>; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
var
  lView: TMVCBaseViewEngine; lViewName: string; lStrStream: TStringBuilder;
begin
  lStrStream := TStringBuilder.Create;
  try
    lView := FEngine.ViewEngineClass.Create(Engine, Context, Self, FViewModel, ContentType);
    try
      lView.FBeforeRenderCallback := OnBeforeRenderCallback;
      for lViewName in AViewNames do
      begin
        lView.Execute(lViewName, lStrStream);
      end;
    finally
      lView.Free;
    end;
    Result := lStrStream.ToString;
  finally
    lStrStream.Free;
  end;
end;

function TMVCController.GetSession: TMVCWebSession;
begin
  Result := GetContext.Session;
end;

function TMVCRenderer.GetStatusCode: Integer;
begin
  Result := GetContext.Response.StatusCode;
end;

function TMVCRenderer.BuiltinJSONSerializerApplies: Boolean;
var
  lMediaType, lCharset: string;
begin
  Result := False;
  // the serializer of the user always wins. Without an engine nobody can have registered one
  if (FEngine <> nil) and not FEngine.fJSONSerializerIsBuiltin then
    Exit;
  // a type serializer registered on the built-in instance is unknown to the streaming plan, which
  // probes a fresh serializer: let the serializer write the response
  if (FEngine <> nil) and (FEngine.fBuiltinJSONSerializerObj <> nil) and
    (TMVCAbstractSerializer(FEngine.fBuiltinJSONSerializerObj).TypeSerializersChangeCount <>
    FEngine.fBuiltinTypeSerializersBaseline) then
    Exit;
  // The type of the response, which is what the serializer lookup of the full path reads: an action may set it
  // directly, without telling the renderer. The hot path: a Boolean and a compare, no lookup, no allocation
  if GetContext.Response.IsContentMediaType(TMVCMediaType.APPLICATION_JSON) then
    Exit(True);
  if FEngine = nil then
    Exit;
  // application/<x>+json with nothing registered for it is answered by the JSON serializer: the built-in one
  // too writes it directly (not the hot path: the name is lower-cased)
  SplitContentMediaTypeAndCharset(GetContext.Response.ContentType.ToLower, lMediaType, lCharset);
  Result := IsPlusJSONMediaType(lMediaType) and not FEngine.fSerializers.ContainsKey(lMediaType);
end;

class procedure TMVCRenderer.InternalRenderMVCResponse(
  const Controller: TMVCRenderer; const MVCResponse: TMVCResponse);

  { [PERF] Fast-path match for the common OKResponse(TJsonBaseObject) shape:
    an exact TMVCResponse (no subclass) whose only set body field is Data,
    pointing to a TJsonBaseObject. Emitted as an object literal with a
    single "data" key directly to the response stream, skipping the
    serializer's string-tree construction and the UTF-16 to UTF-8
    re-encode, which dominate CPU on JSON-heavy APIs. }
  function TryFastJsonBaseObjectPath: Boolean;
  const
    PREFIX: AnsiString = '{"data":';
    SUFFIX: AnsiString = '}';
  var
    LStream: TMemoryStream;
    LData: TObject;
  begin
    Result := False;
    if MVCResponse.ClassType <> TMVCResponse then Exit;       // no subclasses (errors etc.)
    // only for a JSON response whose serializer is the built-in one: the user's, and the one of another type, decide
    if not Controller.BuiltinJSONSerializerApplies then Exit;
    if MVCResponse.Message <> '' then Exit;
    if Assigned(MVCResponse.ObjectDictionary) then Exit;
    LData := MVCResponse.Data;
    if not (LData is TJsonBaseObject) then Exit;
    if not (SameText(TMVCCharSet.UTF_8, Controller.FContentCharset) or
            SameText(TMVCCharSet.UTF_8_WITHOUT_DASH, Controller.FContentCharset) or
            Controller.FContentCharset.IsEmpty) then Exit;

    LStream := TMemoryStream.Create;
    try
      LStream.WriteBuffer(PREFIX[1], Length(PREFIX));
      TJsonBaseObject(LData).SaveToStream(LStream, True, nil, True);
      LStream.WriteBuffer(SUFFIX[1], Length(SUFFIX));
      LStream.Position := 0;
    except
      LStream.Free;
      raise;
    end;
    Controller.FContext.Response.SetContentStream(LStream, Controller.GetContentType);
    Result := True;
  end;

  { [PERF] Streaming fast path for OKResponse(TObject) / OKResponse(TObjectList).
    When Data is a plain class whose public/published properties are all
    primitives (or a list of such), TMVCStreamingJsonSerializer writes the
    inner JSON straight to the response stream via System.JSON.Writers.
    No intermediate TJDOJsonObject tree, no UTF-16 string. Falls back to
    the legacy path if the shape is not supported (nested objects, records,
    datasets, custom type serializers, etc.). }
  function TryFastStreamingPath: Boolean;
  const
    PREFIX: AnsiString = '{"data":';
    SUFFIX: AnsiString = '}';
  var
    LStream: TMemoryStream;
    LData: TObject;
    LOK: Boolean;
    LMark: Int64;
  begin
    Result := False;
    if MVCResponse.ClassType <> TMVCResponse then Exit;
    if not Controller.BuiltinJSONSerializerApplies then Exit;
    if MVCResponse.Message <> '' then Exit;
    if Assigned(MVCResponse.ObjectDictionary) then Exit;
    LData := MVCResponse.Data;
    if LData = nil then Exit;
    if LData is TJsonBaseObject then Exit;   // handled by TryFastJsonBaseObjectPath
    if not (SameText(TMVCCharSet.UTF_8, Controller.FContentCharset) or
            SameText(TMVCCharSet.UTF_8_WITHOUT_DASH, Controller.FContentCharset) or
            Controller.FContentCharset.IsEmpty) then Exit;

    LStream := TMemoryStream.Create;
    try
      LStream.WriteBuffer(PREFIX[1], Length(PREFIX));
      LMark := LStream.Position;
      if LData is TDataSet then
      begin
        { Dataset path: write rows directly — never fall through to object path. }
        LOK := TMVCStreamingJsonSerializer.TryWriteDataSet(TDataSet(LData), LStream);
      end
      else
      begin
        { Prefer list path when the object exposes a Count + indexed Items. }
        LOK := TMVCStreamingJsonSerializer.TryWriteList(LData, LStream);
        if not LOK then
        begin
          LStream.Position := LMark;
          LStream.Size := LMark;
          LOK := TMVCStreamingJsonSerializer.TryWriteObject(LData, LStream);
        end;
      end;
      if not LOK then
      begin
        LStream.Free;
        Exit;
      end;
      LStream.WriteBuffer(SUFFIX[1], Length(SUFFIX));
      LStream.Position := 0;
    except
      LStream.Free;
      raise;
    end;
    Controller.FContext.Response.SetContentStream(LStream, Controller.GetContentType);
    Result := True;
  end;

begin
  if MVCResponse.HasHeaders then
  begin
    Controller.FContext.Response.CustomHeaders.AddStrings(MVCResponse.fHeaders);
  end;
  // HTML fast path: minimal-API RenderView produces a TMVCHTMLResponse whose
  // body is already rendered HTML. Emit it raw with text/html — bypassing
  // JSON serialization entirely — while still honouring the response's
  // StatusCode and any custom headers copied above.
  if MVCResponse is TMVCHTMLResponse then
  begin
    Controller.SetContentType(TMVCMediaType.TEXT_HTML + '; charset=' + TMVCCharSet.UTF_8);
    Controller.ResponseStatus(MVCResponse.StatusCode);
    Controller.Render(TMVCHTMLResponse(MVCResponse).HTMLBody);
    Exit;
  end;
  if MVCResponse is TMVCProblemDetailsResponse then
  begin
    Controller.SetContentType('application/problem+json; charset=' + TMVCCharSet.UTF_8);
    Controller.ResponseStatus(MVCResponse.StatusCode);
    Controller.Render(TJsonObject(MVCResponse.Data).ToJSON);
    Exit;
  end;
  if MVCResponse.HasBody then
  begin
    Controller.ResponseStatus(MVCResponse.StatusCode);
    if TryFastJsonBaseObjectPath then
      Exit;
    if TryFastStreamingPath then
      Exit;
    Controller.Render(MVCResponse.StatusCode, MVCResponse, False, nil, MVCResponse.GetIgnoredList);
  end
  else
  begin
    {
      This useless call is required because otherwise
      the IdCustomHTTPServer.pas at line 2211 (11 alexandria)
      emits some useless HTML. Call Render('') cause
      the internal contentstream to be created so the empty
      stream is rendered and not the useless HTML.
    }
    Controller.Render(''); {required}
    Controller.ResponseStatus(MVCResponse.StatusCode);
  end;
end;

function TMVCRenderer.RedirectResponse(Location: String; Permanent: Boolean = False; PreserveMethod: Boolean = False): IMVCResponse;
var
  lStatus: Word;
begin
  // Permanent / PreserveMethod -> HTTP status:
  //   (False, False) -> 302 Found             temporary, method MAY change
  //   (False, True ) -> 307 Temporary Redirect temporary, method preserved
  //   (True,  False) -> 301 Moved Permanently  permanent, method MAY change
  //   (True,  True ) -> 308 Permanent Redirect permanent, method preserved

  if Permanent then
  begin
    if PreserveMethod then
      lStatus := HTTP_STATUS.PermanentRedirect
    else
      lStatus := HTTP_STATUS.MovedPermanently;
  end
  else
  begin
    if PreserveMethod then
      lStatus := HTTP_STATUS.TemporaryRedirect
    else
      lStatus := HTTP_STATUS.Found;
  end;
  Result := MVCResponseBuilder
    .StatusCode(lStatus)
    .Header('location', Location)
    .Build;
end;

function TMVCRenderer.InternalServerErrorResponse: IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.InternalServerError, nil);
end;


function TMVCRenderer.InternalServerErrorResponse(const Error: TObject): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.InternalServerError, Error);
end;

function TMVCRenderer.InternalServerErrorResponse(const Message: String): IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.InternalServerError, nil, Message);
end;


function TMVCRenderer.NoContentResponse: IMVCResponse;
begin
  Result := NoContent;
end;

function TMVCRenderer.NotFoundResponse: IMVCResponse;
begin
  Result := NotFound;
end;

function TMVCRenderer.NotFoundResponse(const Body: TObject): IMVCResponse;
begin
  Result := NotFound(Body);
end;

function TMVCRenderer.NotFoundResponse(const Message: String): IMVCResponse;
begin
  Result := NotFound(Message);
end;

function TMVCRenderer.NotModifiedResponse: IMVCResponse;
begin
  Result := InternalStatusCodeResponse(HTTP_STATUS.NotModified, nil);
end;

function TMVCRenderer.OKResponse: IMVCResponse;
begin
  Result := Ok;
end;

function TMVCRenderer.OKResponse(const Message: String): IMVCResponse;
begin
  Result := Ok(Message);
end;

function TMVCRenderer.OKResponse(const Body: TObject): IMVCResponse;
begin
  Result := Ok(Body);
end;

function TMVCRenderer.OKResponse(const Body: IMVCObjectDictionary): IMVCResponse;
begin
  Result := MVCResponseBuilder
    .StatusCode(HTTP_STATUS.OK)
    .Body(Body)
    .Build;
end;

function TMVCRenderer.StatusResponse(const StatusCode: Word): IMVCResponse;
begin
  Result := Status(StatusCode);
end;

function TMVCRenderer.StatusResponse(const StatusCode: Word; const Message: String): IMVCResponse;
begin
  Result := Status(StatusCode, Message);
end;

function TMVCRenderer.StatusResponse(const StatusCode: Word; const Body: TObject): IMVCResponse;
begin
  Result := Status(StatusCode, Body);
end;

function TMVCController.GetViewData(const aModelName: string): TValue;
begin
  if not FViewModel.TryGetValue(aModelName, Result) then
    Result := nil;
end;

function TMVCController.GetViewModel: TMVCViewDataObject;
begin
  if not Assigned(FViewModel) then
    FViewModel := TMVCViewDataObject.Create;
  Result := FViewModel;
end;

procedure TMVCController.MVCControllerAfterCreate;
begin
  { Implement if need be. }
end;

procedure TMVCController.MVCControllerBeforeDestroy;
begin
  { Implement if need be. }
end;

procedure TMVCController.OnAfterAction(AContext: TWebContext; const AActionName: string);
begin
  { Implement if need be. }
end;

procedure TMVCController.OnBeforeAction(AContext: TWebContext; const AActionName: string;
var AHandled: Boolean);
begin
  AHandled := False;
  if ContentType.IsEmpty then
  begin
    ContentType := BuildContentType(Config[TMVCConfigKey.DefaultContentType], Config[TMVCConfigKey.DefaultContentCharset]);
  end;
  { Implement if need be. }
end;

procedure TMVCController.OnException(const aContext: TWebContext; const aException: Exception; var aHandled: Boolean);
begin
  //do nothing
end;

function TMVCController.Page(const AViewName: string; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
begin
  Result := RenderView(AViewName, OnBeforeRenderCallback);
end;

function TMVCController.Page(const AViewNames: TArray<string>; const UseCommonHeadersAndFooters: Boolean; const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
begin
  Result := RenderViews(AViewNames, UseCommonHeadersAndFooters, OnBeforeRenderCallback);
end;

procedure TMVCController.PushObjectToView(const aModelName: string; const AModel: TObject);
begin
  GetViewModel.Add(aModelName, AModel);
end;

procedure TMVCController.RaiseSessionExpired;
begin
  raise EMVCSessionExpiredException.Create;
end;

function TMVCController.RenderView(const AViewName: string;
  const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
begin
  Result := GetRenderedView([AViewName], OnBeforeRenderCallback);
end;

function TMVCController.RenderView(const AViewName: string; const UseCommonHeadersAndFooters: Boolean;
  const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
begin
  if UseCommonHeadersAndFooters then
    Result := GetRenderedView(fPageHeaders + [AViewName] + fPageFooters, OnBeforeRenderCallback)
  else
    Result := GetRenderedView([AViewName], OnBeforeRenderCallback);
end;

function TMVCController.RenderViews(const AViewNames: TArray<string>; const UseCommonHeadersAndFooters: Boolean;
  const OnBeforeRenderCallback: TMVCSSVBeforeRenderCallback): string;
begin
  if UseCommonHeadersAndFooters then
    Result := GetRenderedView(fPageHeaders + AViewNames + fPageFooters, OnBeforeRenderCallback)
  else
    Result := GetRenderedView(AViewNames, OnBeforeRenderCallback);
end;

procedure TMVCRenderer.Redirect(const AUrl: string);
begin
  GetContext.Response.SendRedirect(AUrl);
end;

procedure TMVCRenderer.Render(
  const AObject: TObject;
  const AOwns: Boolean;
  const ASerializationAction: TMVCSerializationAction = nil;
  const AIgnoredFields: TMVCIgnoredList = nil);
begin
  Render(AObject, AOwns, stDefault, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render(const AStatusCode: Integer; const AContent: string);
begin
  SetStatusCode(AStatusCode);
  Render(AContent);
end;

procedure TMVCRenderer.Render(const AStatusCode: Integer);
begin
  RenderStatusMessage(AStatusCode, HTTP_STATUS.ReasonStringOrEmpty(AStatusCode));
end;

procedure TMVCRenderer.Render(const AContent: string);
var
  lOutEncoding: TEncoding;
  lWebResponse: TMVCWebResponse;
begin
  lWebResponse := GetContext.Response;

  if SameText(TMVCCharSet.UTF_8, FContentCharset) or SameText(TMVCCharSet.UTF_8_WITHOUT_DASH, FContentCharset) then
  begin
    lWebResponse.SetContentStream(TStringStream.Create(AContent, gEncodingUTF8, False), GetContentType);
  end
  else
  begin
    if FContentCharset.IsEmpty then
    begin
      lWebResponse.SetContentStream(TStringStream.Create(AContent, TEncoding.Default, False), GetContentType);
    end
    else
    begin
      lOutEncoding := TEncoding.GetEncoding(FContentCharset);
      try
        lWebResponse
          .SetContentStream(
            TBytesStream.Create(
              TEncoding.Convert(
                TEncoding.Default,
                lOutEncoding,
                TEncoding.Default.GetBytes(AContent))), GetContentType);
      finally
        lOutEncoding.Free;
      end;
    end;
  end;
end;

procedure TMVCRenderer.Render<T>(const ACollection: TObjectList<T>; const AOwns: Boolean;
const ASerializationAction: TMVCSerializationAction<T>);
begin
  Self.Render<T>(ACollection, AOwns, stDefault, ASerializationAction);
end;

procedure TMVCRenderer.Render202Accepted(const HREF: string; const ID: string;
const Reason: string);
begin
  if HREF.IsEmpty then
  begin
    raise EMVCException.Create('Cannot send 202 without provide an HREF');
  end;
  ResponseStatus(http_status.Accepted, Reason);
  Render(TMVCAcceptedResponse.Create(HREF, ID));
end;

procedure TMVCRenderer.Render201Created(const Location, Reason: string);
begin
  if not Location.IsEmpty then
  begin
{$IF defined(BERLINORBETTER)}
    FContext.Response.CustomHeaders.AddPair('location', Location);
{$ELSE}
    FContext.Response.CustomHeaders.Add('location' + FContext.Response.CustomHeaders.NameValueSeparator + Location);
{$ENDIF}
  end;
  ResponseStatus(http_status.Created, Reason);
{$IF CompilerVersion >= 34}
  Render(''); // in 10.4 INDY requires something on the content
{$ENDIF}
end;

procedure TMVCRenderer.Render204NoContent(const Location, Reason: string);
begin
  if not Location.IsEmpty then
  begin
{$IF defined(BERLINORBETTER)}
    FContext.Response.CustomHeaders.AddPair('location', Location);
{$ELSE}
    FContext.Response.CustomHeaders.Add('location' + FContext.Response.CustomHeaders.NameValueSeparator + Location);
{$ENDIF}
  end;
  ResponseStatus(http_status.NoContent, Reason);
end;

procedure TMVCRenderer.ResponseStatus(const AStatusCode: Integer; const AReasonString: string);
begin
  SetStatusCode(AStatusCode);
  if AReasonString = '' then
    GetContext.Response.ReasonString := HTTP_STATUS.ReasonStringOrEmpty(AStatusCode)
  else
    GetContext.Response.ReasonString := AReasonString;
end;

function TMVCRenderer.ResponseStream: TStringBuilder;
begin
  if not Assigned(FResponseStream) then
    FResponseStream := TStringBuilder.Create;
  Result := FResponseStream;
end;

function TMVCRenderer.Serializer: IMVCSerializer;
begin
  Result := Serializer(GetContentType);
end;

procedure TMVCRenderer.SendFile(const AFileName: string);
begin
  TMVCStaticContents.SendFile(AFileName, GetContentType, GetContext);
end;

procedure TMVCRenderer.SendStream(const AStream: TStream; const AOwns: Boolean;
const ARewind: Boolean);
var lTemp: TStream;
begin
  if ARewind then
  begin
    AStream.Position := 0;
  end;

  lTemp := TMemoryStream.Create;
  try
    lTemp.CopyFrom(AStream, 0);
    lTemp.Position := 0;
  except
    lTemp.Free;
    raise;
  end;

  if AOwns then
  begin
    AStream.Free;
  end;

  GetContext.Response.Content := EmptyStr;
//  GetContext.Response.ContentType := GetContentType;
  GetContext.Response.InternalSetContentStream(lTemp, True);
end;

function TMVCRenderer.Serializer(
  const AContentType: string;
  const ARaiseExceptionIfNotExists: Boolean): IMVCSerializer;
begin
  Result := Engine.Serializer(AContentType, ARaiseExceptionIfNotExists);
end;

function TMVCController.SessionAs<T>: T;
begin
  Result := Session as T;
end;

procedure TMVCRenderer.SetContentType(const AValue: string);
var
  lContentType, lContentMediaType, lContentCharset: String;
begin
  lContentType := AValue.Trim;
  GetContext.Response.ContentType := lContentType;
  SplitContentMediaTypeAndCharset(lContentType, lContentMediaType, lContentCharset);
  FContentCharset := lContentCharset;
  FContentMediaType := lContentMediaType;
end;

procedure TMVCRenderer.SetContext(const Context: TWebContext);
begin
  FContext := Context;
end;

procedure TMVCRenderer.SetStatusCode(const AValue: Integer);
begin
  GetContext.Response.StatusCode := AValue;
end;

function TMVCRenderer.InternalStatusCodeResponse(const StatusCode: Word; const Body: TObject; const Message: String = ''): IMVCResponse;
begin
  if Body = nil then
  begin
    if Message.IsEmpty then
      Result := MVCResponseBuilder.StatusCode(StatusCode).Build
    else
      Result := MVCResponseBuilder.StatusCode(StatusCode).Body(Message).Build;
  end
  else
  begin
    if Message.IsEmpty then
      Result := MVCResponseBuilder.StatusCode(StatusCode).Body(Body, True).Build
    else
      Result := MVCResponseBuilder
        .StatusCode(StatusCode)
        .Body(Body)
        .Body(Message)
        .Build;
  end;
end;

function TMVCRenderer.ToMVCList(const AObject: TObject; AOwnsObject: Boolean): IMVCList;
begin
  Result := MVCFramework.DuckTyping.WrapAsList(AObject, AOwnsObject);
end;

function TMVCRenderer.UnauthorizedResponse: IMVCResponse;
begin
  Result := UnauthorizedResponse('');
end;

function TMVCRenderer.ForbiddenResponse: IMVCResponse;
begin
  Result := ForbiddenResponse('');
end;

procedure TMVCController.SetETag(const Data: String; const NeedsToBeHashed: Boolean);
begin
  if NeedsToBeHashed then
    Context.Response.SetCustomHeader('ETag', GetSHA1HashFromString(Data))
  else
    Context.Response.SetCustomHeader('ETag', Data);
end;

procedure TMVCController.SetPagesCommonFooters(const AViewNames: TArray<string>);
begin
  fPageFooters := AViewNames;
end;

procedure TMVCController.SetPagesCommonHeaders(const AViewNames: TArray<string>);
begin
  fPageHeaders := AViewNames;
end;

procedure TMVCController.SetViewData(const aModelName: string; const Value: TValue);
begin
  GetViewModel.AddOrSetValue(aModelName, Value);
end;

procedure TMVCRenderer.Render(
  const AObject: TObject;
  const AOwns: Boolean;
  const AType: TMVCSerializationType;
  const ASerializationAction: TMVCSerializationAction = nil;
  const AIgnoredFields: TMVCIgnoredList = nil);
var
  lObjList: IMVCList;
  lSerializer: IMVCSerializer;
  lJsonStream: TMemoryStream;
begin
  try
    { [PERF] Fast path for TJsonBaseObject: write UTF-8 JSON directly into
      the response stream via TJsonBaseObject.SaveToStream, skipping the
      UTF-16 string intermediate produced by ToJSON and the subsequent
      UTF-8 re-encode inside Render(AContent: string). On typical REST
      handlers that build a JsonDataObjects tree and return it, this
      saves ~2x the payload size in allocations and one encoding pass
      per request. }
    if Assigned(AObject) and
       AObject.InheritsFrom(TJsonBaseObject) and
       BuiltinJSONSerializerApplies and
       (SameText(TMVCCharSet.UTF_8, FContentCharset) or
        SameText(TMVCCharSet.UTF_8_WITHOUT_DASH, FContentCharset) or
        FContentCharset.IsEmpty) then
    begin
      lJsonStream := TMemoryStream.Create;
      try
        TJsonBaseObject(AObject).SaveToStream(lJsonStream, True, nil, True);
        lJsonStream.Position := 0;
      except
        lJsonStream.Free;
        raise;
      end;
      GetContext.Response.SetContentStream(lJsonStream, GetContentType);
      Exit;
    end;

    lSerializer := Serializer(GetContentType);
    { If object can be wrapped as list (duck typing) AND no custom type serializer
      is registered for this specific type, use collection serialization.
      Otherwise use object serialization (which will use the custom type serializer
      if one is registered, e.g., for TMVCListOfString, TMVCListOfInteger, etc.) }
    if Assigned(AObject) and
       (not AObject.InheritsFrom(TJsonBaseObject)) and
       (not lSerializer.TypeSerializerExists(AObject.ClassInfo)) and
       TDuckTypedList.CanBeWrappedAsList(AObject, lObjList) then
    begin
      Render(lSerializer.SerializeCollection(TObject(lObjList), AType, AIgnoredFields, ASerializationAction));
    end
    else
    begin
      Render(lSerializer.SerializeObject(AObject, AType, AIgnoredFields, ASerializationAction));
    end;
  finally
    if AOwns then
      AObject.Free;
  end;
end;

procedure TMVCRenderer.Render(const AStream: TStream; const AOwns: Boolean);
begin
  SendStream(AStream, AOwns);
end;

procedure TMVCRenderer.RenderStatusMessage(
  const AStatusCode: Integer;
  const AReasonMessage, AErrorClassName: string;
  const ADataObject: TObject;
  const AOwns: Boolean);
var
  lResponse: IMVCResponse;
begin
  lResponse := MVCResponseBuilder
      .StatusCode(AStatusCode)
      .Body(AReasonMessage)
      .Body(ADataObject, AOwns)
      .Build;
  TMVCRenderer.InternalRenderMVCResponse(Self, TMVCResponse(lResponse));
end;

procedure TMVCRenderer.RenderStream(const AStream: TStream; const AOwns,
  ARewind: Boolean);
begin
  SendStream(AStream, AOwns, ARewind);
end;

procedure TMVCRenderer.Render(
  const ADataSet: TDataSet;
  const AOwns: Boolean;
  const AIgnoredFields: TMVCIgnoredList;
  const ANameCase: TMVCNameCase;
  const ASerializationType: TMVCDatasetSerializationType;
  const ASerializationAction: TMVCDatasetSerializationAction);
var
{$IFDEF MVC_HAS_STREAMING_JSON}
  LStream: TMemoryStream;
{$ENDIF}
  LOK: Boolean;
begin
  if Assigned(ADataSet) then
  begin
    try
      case ASerializationType of
        dstSingleRecord:
          begin
            Render(Serializer(GetContentType).SerializeDataSetRecord(ADataSet, AIgnoredFields,
              ANameCase, ASerializationAction))
          end;
        dstAllRecords:
          begin
            LOK := False;
{$IFDEF MVC_HAS_STREAMING_JSON}
            if (Length(AIgnoredFields) = 0) and (not Assigned(ASerializationAction)) and
               BuiltinJSONSerializerApplies and
               (SameText(TMVCCharSet.UTF_8, FContentCharset) or
                SameText(TMVCCharSet.UTF_8_WITHOUT_DASH, FContentCharset) or
                (FContentCharset = '')) then
            begin
              LStream := TMemoryStream.Create;
              try
                LOK := TMVCStreamingJsonSerializer.TryWriteDataSet(ADataSet, LStream, ANameCase);
                if LOK then
                begin
                  LStream.Position := 0;
                  FContext.Response.SetContentStream(LStream, GetContentType);
                  LStream := nil;
                end;
              finally
                LStream.Free;
              end;
            end;
{$ENDIF}
            if not LOK then
              Render(Serializer(GetContentType).SerializeDataSet(ADataSet, AIgnoredFields,
                ANameCase, ASerializationAction));
          end
      else
        begin
          raise EMVCSerializationException.Create('Invalid dataset serialization type');
        end;
      end;
    finally
      if AOwns then
        ADataSet.Free;
    end;
  end
  else
    raise EMVCException.Create('Can not render an empty dataset.');
end;

procedure TMVCRenderer.Render(
  const AStatusCode: Integer;
  const AObject: IInterface;
  const ASerializationAction: TMVCSerializationAction;
  const AIgnoredFields: TMVCIgnoredList);
begin
  SetStatusCode(AStatusCode);
  Render(AObject, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render(
  const AObject: IInterface;
  const ASerializationAction: TMVCSerializationAction;
  const AIgnoredFields: TMVCIgnoredList);
begin
  Render(TObject(AObject), False, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render(const AStatusCode: Integer; AObject: TObject; const AOwns: Boolean;
const ASerializationAction: TMVCSerializationAction; const AIgnoredFields: TMVCIgnoredList);
begin
  ResponseStatus(AStatusCode);
  Render(AObject, AOwns, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render(
  const AStatusCode: Integer;
  const AObject: TObject;
  const ASerializationAction: TMVCSerializationAction;
  const AIgnoredFields: TMVCIgnoredList);
begin
  ResponseStatus(AStatusCode);
  Render(AObject, True, stDefault, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render<T>(const ACollection: TObjectList<T>; const AOwns: Boolean;
const AType: TMVCSerializationType; const ASerializationAction: TMVCSerializationAction<T>);
var lSerializationAction: TMVCSerializationAction;
begin
  if Assigned(ACollection) then
  begin
    try
      if Assigned(ASerializationAction) then
      begin
        lSerializationAction := procedure(const AObject: TObject; const Dict: IMVCLinks)
          begin
            ASerializationAction(T(AObject), Dict);
          end;
      end
      else
      begin
        lSerializationAction := nil;
      end;
      Render(Serializer(GetContentType).SerializeCollection(ACollection, AType, [],
        lSerializationAction));
    finally
      if AOwns then
        ACollection.Free;
    end;
  end
  else
    raise EMVCException.Create('Can not render an empty collection.');
end;

procedure TMVCRenderer.RenderFile(const AFileName: string);
begin
  SendFile(AFileName);
end;

procedure TMVCRenderer.Render<T>(const AStatusCode: Integer; var ARecord: T);
begin
  SetStatusCode(AStatusCode);
  Render(
    Serializer(GetContentType)
      .SerializeRecord(@ARecord, TypeInfo(T), TMVCSerializationType.stFields,nil,nil));
end;

procedure TMVCRenderer.Render<T>(const AStatusCode: Integer; const ACollection: TObjectList<T>;
const AOwns: Boolean; const ASerializationAction: TMVCSerializationAction<T>);
begin
  SetStatusCode(AStatusCode);
  Render<T>(ACollection, AOwns, ASerializationAction);
end;

procedure TMVCRenderer.Render<T>(const ACollection: TObjectList<T>;
const ASerializationAction: TMVCSerializationAction<T>);
begin
  Self.Render<T>(ACollection, True, ASerializationAction);
end;

procedure TMVCRenderer.RenderResponseStream;
begin
  Render(ResponseStream.ToString);
end;

procedure TMVCRenderer.RenderStreamed(const AStreamed: TMVCStreamedResponse);
var
  lWriter: IMVCChunkedResponseWriter;
begin
  // May raise on an unsupported backend BEFORE any byte is sent -> handled by
  // the normal error pipeline (e.g. 501).
  lWriter := FContext.Response.CreateChunkedWriter;
  try
    AStreamed.StreamTo(lWriter, FContext);
    lWriter.Finish;
  except
    on E: Exception do
    begin
      // Nothing sent yet: still a normal error response.
      if not AStreamed.HeadersSent then
        raise;
      // Mid-stream failure: headers already sent, so no HTTP error is
      // possible. Do NOT Finish (leave the body truncated) and do NOT
      // re-raise past the handler. Log and let the connection close.
      LogE('RenderStreamed aborted mid-stream: ' + E.Message);
    end;
  end;
end;

function TMVCRenderer.StreamDataSet(const ADataSet: TDataSet;
  const ANameCase: TMVCNameCase; const AOwnsDataSet: Boolean;
  const AIgnoredFields: TMVCIgnoredList): TMVCStreamedResponse;
begin
  Result := TMVCStreamedDataSet.Create(ADataSet, ANameCase, AOwnsDataSet, AIgnoredFields);
end;

function TMVCRenderer.StreamItems<T>(const ANext: TMVCItemSource<T>;
  const AOwnsItems: Boolean; const AOnDone: TProc): TMVCStreamedResponse;
begin
  Result := TMVCStreamedItems<T>.Create(ANext, AOwnsItems, AOnDone);
end;

function TMVCRenderer.StreamItems<T>(const AItems: IEnumerable<T>;
  const AOwnsItems: Boolean; const AOnDone: TProc): TMVCStreamedResponse;
begin
  Result := TMVCStreamedItems<T>.Create(AItems, AOwnsItems, AOnDone);
end;

function TMVCRenderer.StreamEach<T>(const AProducer: TMVCItemProducer<T>;
  const AOwnsItems: Boolean; const AOnDone: TProc): TMVCStreamedResponse;
begin
  Result := TMVCStreamedItems<T>.CreateProducer(AProducer, AOwnsItems, AOnDone);
end;

procedure TMVCRenderer.RenderSSE(const EventID, EventData: string; EventName: string;
const Retry: Integer);
begin
  // setting up the correct SSE headers
  SetContentType(BuildContentType(TMVCMediaType.TEXT_EVENTSTREAM, TMVCCharSet.UTF_8));
  GetContext.Response.SetCustomHeader('Cache-Control', 'no-cache');
  GetContext.Response.StatusCode := HTTP_STATUS.OK;

  // render the response using SSE compliant data format (LF per spec)

  // current event id (the client will resend this number at the next request)
  ResponseStream.Append(Format('id:%s'#10, [EventID]));

  // The browser attempts to reconnect to the source roughly 3 seconds after
  // each connection is closed. You can change that timeout by including a line
  // beginning with "retry:", followed by the number of milliseconds to wait
  // before trying to reconnect.

  if Retry > -1 then
  begin
    ResponseStream.Append(Format('retry:%d'#10, [Retry]));
  end;

  if not EventName.IsEmpty then
  begin
    ResponseStream.Append(Format('event:%s'#10, [EventName]));
  end;

  // actual message
  ResponseStream.Append('data:' + EventData.Replace(sLineBreak, '', [rfReplaceAll]) + #10#10);

  // render all the stuff
  RenderResponseStream;
end;

procedure TMVCRenderer.Render(const ACollection: IMVCList);
begin
  Render(ACollection, stDefault);
end;

procedure TMVCRenderer.Render(const ACollection: IMVCList; const AType: TMVCSerializationType);
begin
  if Assigned(ACollection) then
    Render(Serializer(GetContentType).SerializeCollection(TObject(ACollection), AType))
  else
    raise EMVCException.Create('Can not render an empty collection.');
end;

procedure TMVCRenderer.Render(const ATextWriter: TTextWriter; const AOwns: Boolean);
begin
  if Assigned(ATextWriter) then
  begin
    try
      Render(ATextWriter.ToString);
    finally
      if AOwns then
        ATextWriter.Free;
    end;
  end
  else
    raise EMVCException.Create('Can not render an empty textwriter.');
end;

procedure TMVCRenderer.Render(const AException: Exception; AExceptionItems: TList<string>;
const AOwns: Boolean);
var S: string; R: TMVCErrorResponse; I: TMVCErrorResponseItem;
begin
  try
    if AException is EMVCException then
      ResponseStatus(EMVCException(AException).HTTPStatusCode)
    else
      ResponseStatus(http_status.InternalServerError);

    R := TMVCErrorResponse.Create;
    try
      R.StatusCode := GetContext.Response.StatusCode;
      { Only the framework's own exceptions carry a message written for the
        client. Anything else is an internal error whose text was never meant to
        travel: a FireDAC EFDDBEngineException carries the whole SQL statement
        with real table and column names, an IO error carries a server-side
        absolute path. The detail is already logged server-side. }
      R.Message := MVCClientSafeExceptionMessage(AException);
      // The internal exception class name is reconnaissance for an attacker and
      // is not part of the API contract; expose it only in DEBUG builds.
      {$IFDEF DEBUG}
      R.Classname := AException.Classname;
      {$ELSE}
      R.Classname := '';
      {$ENDIF}
      if AException is EMVCException then
      begin
        R.AppErrorCode := EMVCException(AException).ApplicationErrorCode;
        R.DetailedMessage := EMVCException(AException).DetailedMessage;
        for S in EMVCException(AException).ErrorItems do
        begin
          R.Items.Add(TMVCErrorResponseItem.Create(S));
        end;
      end;
      if Assigned(AExceptionItems) and (AExceptionItems.Count > 0) then
      begin
        for S in AExceptionItems do
        begin
          I := TMVCErrorResponseItem.Create;
          I.Message := S;
          R.Items.Add(I);
        end;
      end;


      //We try to honor the client ACCEPT for exception as well...
      // with the charset: Indy adds one on its own, HTTP.sys and WebBroker do not
      if Serializer(FContext.Request.BestAccept, False) <> nil then
        GetContext.Response.ContentType := BuildContentType(FContext.Request.BestAccept,
          Engine.FConfigCache_DefaultContentCharset)
      else
        GetContext.Response.ContentType := BuildContentType(Engine.FConfigCache_DefaultContentType,
          Engine.FConfigCache_DefaultContentCharset);

      Render(R, False, nil, R.GetIgnoredList);
    finally
      R.Free;
    end;
  finally
    if AOwns then
      AExceptionItems.Free;
  end;
end;

procedure TMVCRenderer.Render(const AResponse: TMVCResponse; const AOwns: Boolean);
begin
  if Assigned(AResponse) then
  begin
    try
      GetContext.Response.StatusCode := AResponse.StatusCode;
      Render(AResponse, False, stProperties, nil, AResponse.GetIgnoredList);
    finally
      if AOwns then
        AResponse.Free;
    end;
  end
  else
    raise EMVCException.Create('Cannot render an empty response object.');
end;

procedure TMVCRenderer.Render(const ADataSet: TDataSet;
const ASerializationAction: TMVCDatasetSerializationAction);
begin
  Render(ADataSet, True, ASerializationAction);
end;

procedure TMVCRenderer.Render(
  const ADataSet: TDataSet;
  const AOwns: Boolean;
  const ASerializationAction: TMVCDatasetSerializationAction);
begin
  Render(ADataSet, AOwns, dstAllRecords, ASerializationAction);
end;

procedure TMVCRenderer.Render(
      const AObject: TObject;
      const ASerializationAction: TMVCSerializationAction = nil;
      const AIgnoredFields: TMVCIgnoredList = nil);
begin
  Render(AObject, True, stDefault, ASerializationAction, AIgnoredFields);
end;

procedure TMVCRenderer.Render(const ADataSet: TDataSet; const AOwns: Boolean;
const AIgnoredFields: TMVCIgnoredList; const ASerializationType: TMVCDatasetSerializationType;
const ASerializationAction: TMVCDatasetSerializationAction);
begin
  Render(ADataSet, AOwns, AIgnoredFields, TMVCNameCase.ncLowerCase, ASerializationType, ASerializationAction);
end;

procedure TMVCRenderer.Render(const ADataSet: TDataSet; const AOwns: Boolean;
const ASerializationType: TMVCDatasetSerializationType;
const ASerializationAction: TMVCDatasetSerializationAction);
begin
  Render(ADataSet, AOwns, [], ASerializationType, ASerializationAction);
end;

constructor TMVCResponse.Create;
begin
  inherited Create;
  fOwnsData := True;
  fData := nil;
  fHeaders := nil;
  fMessage := '';
  fObjectDictionary := nil;
end;

constructor TMVCErrorResponse.Create;
begin
  inherited Create;
  FItems := TObjectList<TMVCErrorResponseItem>.Create(True);
end;

constructor TMVCResponse.Create(const StatusCode: Integer;
  const Message: String);
begin
  Create;
  fStatusCode := StatusCode;
  fMessage := Message;
end;

destructor TMVCResponse.Destroy;
begin
  fHeaders.Free;
  if FOwnsData then
  begin
    fData.Free;
  end;
  inherited;
end;

function TMVCResponse.GetData: TObject;
begin
  Result := fData;
end;

function TMVCResponse.GetHeaders: TStringList;
begin
  Result := fHeaders;
end;

function TMVCResponse.GetIgnoredList: TMVCIgnoredList;
var
  lCount: Integer;
begin
  SetLength(Result, 3);
  lCount := 0;
  if fData = nil then
  begin
    Result[lCount] := 'Data';
    Inc(lCount);
  end;

  if fMessage.IsEmpty then
  begin
    Result[lCount] := 'Message';
    Inc(lCount);
  end;

  if fObjectDictionary = nil then
  begin
    Result[lCount] := 'ObjectDictionary';
    Inc(lCount);
  end;
  SetLength(Result, lCount);
end;

function TMVCResponse.GetMessage: string;
begin
  Result := fMessage;
end;

function TMVCResponse.GetObjectDictionary: IMVCObjectDictionary;
begin
  Result := fObjectDictionary;
end;

function TMVCResponse.GetReasonString: string;
begin
  if fReasonString.IsEmpty then
    Result := HTTP_STATUS.ReasonStringFor(fStatusCode)
  else
    Result := fReasonString;
end;

function TMVCResponse.GetStatusCode: Integer;
begin
  Result := fStatusCode;
end;

function TMVCResponse.HasBody: Boolean;
begin
  Result := (not fMessage.IsEmpty) or (fData <> nil) or (fObjectDictionary <> nil);
end;

function TMVCHTMLResponse.HasBody: Boolean;
begin
  // Non-empty HTML counts as a body. InternalRenderMVCResponse short-circuits
  // on TMVCHTMLResponse before consulting HasBody, so this override exists for
  // external callers consulting the IMVCResponse contract (e.g. tests).
  Result := (fHTMLBody <> '') or inherited HasBody;
end;

function TMVCResponse.HasHeaders: Boolean;
begin
  Result := fHeaders <> nil;
end;

procedure TMVCResponse.SetData(const Value: TObject);
begin
  fData := Value;
end;

procedure TMVCResponse.SetHeaders(const Value: TStringList);
begin
  FreeAndNil(fHeaders);
  fHeaders := Value;
end;

procedure TMVCResponse.SetMessage(const Value: string);
begin
  fMessage := Value;
end;

procedure TMVCResponse.SetObjectDictionary(const Value: IMVCObjectDictionary);
begin
  fObjectDictionary := Value;
end;

procedure TMVCResponse.SetOwnsData(const Value: Boolean);
begin
  fOwnsData := Value;
end;

procedure TMVCResponse.SetReasonString(const Value: string);
begin
  fReasonString := Value;
end;

procedure TMVCResponse.SetStatusCode(const Value: Integer);
begin
  fStatusCode := Value;
end;

constructor TMVCErrorResponse.Create(const AStatusCode: Integer;
  const AMessage: String);
begin
  Create;
  fStatusCode := AStatusCode;
  fMessage := AMessage;
end;

destructor TMVCErrorResponse.Destroy;
begin
  FItems.Free;
  inherited Destroy;
end;

function TMVCErrorResponse.GetIgnoredList: TMVCIgnoredList;
var
  lCount: Integer;
begin
  SetLength(Result, 3);
  lCount := 0;
  if Items.Count = 0 then
  begin
    Result[lCount] := 'Items';
    Inc(lCount);
  end;

  if AppErrorCode = 0 then
  begin
    Result[lCount] := 'AppErrorCode';
    Inc(lCount);
  end;

  if DetailedMessage.IsEmpty then
  begin
    Result[lCount] := 'DetailedMessage';
    Inc(lCount);
  end;
  SetLength(Result, lCount);
  Result := (inherited GetIgnoredList) + Result;
end;

procedure TMVCErrorResponse.SetAppErrorCode(const Value: Integer);
begin
  FAppErrorCode := Value;
end;

{ TMVCBaseView }

constructor TMVCBaseViewEngine.Create(
      const AEngine: TMVCEngine;
      const AWebContext: TWebContext;
      const AController: TMVCController;
      const AViewModel: TMVCViewDataObject;
      const AContentType: string);
begin
  inherited Create;
  Engine := AEngine;
  FWebContext := AWebContext;
  FController := AController;
  FViewModel := AViewModel;
  FContentType := AContentType;
  FOutput := EmptyStr;
  FUseViewCache := Engine.fConfigCache_UseViewCache;
  FViewPath :=  Engine.Config[TMVCConfigKey.ViewPath];
  FDefaultViewFileExtension := WebContext.Config[TMVCConfigKey.DefaultViewFileExtension];
end;

destructor TMVCBaseViewEngine.Destroy;
begin
  inherited Destroy;
end;

function TMVCBaseViewEngine.GetRealFileName(const AViewName: string; out ActualCalculatedFileName: String): string;
var
  lFileName: string;
  lDefaultViewFileExtension: string;
  lTemplateFolder: string;
begin
  lDefaultViewFileExtension := Config[TMVCConfigKey.DefaultViewFileExtension];
  lFileName := StringReplace(AViewName, '/', PathDelim, [rfReplaceAll]);

  if (lFileName = PathDelim) then
  begin
    lFileName := PathDelim + 'index.' + lDefaultViewFileExtension
  end
  else
  begin
    lFileName := lFileName + '.' + lDefaultViewFileExtension;
  end;

  lTemplateFolder := Config[TMVCConfigKey.ViewPath];
  if DirectoryExists(lTemplateFolder) then
  begin
    lFileName := ExpandFileName(IncludeTrailingPathDelimiter(lTemplateFolder) + lFileName)
  end
  else
  begin
    lFileName := ExpandFileName(IncludeTrailingPathDelimiter(
      GetApplicationFileNamePath + lTemplateFolder) + lFileName);
  end;

  ActualCalculatedFileName := lFileName;
  if FileExists(lFileName) then
    Result := lFileName
  else
    Result := EmptyStr;
end;

{ MVCIntegerAttribute }

constructor MVCIntegerAttribute.Create(const AValue: Int64);
begin
  FValue := AValue;
end;

{ MVCPathParamAttribute }

constructor MVCPathParamAttribute.Create(AType: TSwagTypeParameter; APattern, AFormat: string);
begin
  inherited Create;
  FType := AType;
  FValue := APattern;
  FFormat := AFormat;
end;

{ MVCParamAttribute }

constructor MVCParamAttribute.Create(
  Name: string;
  Location: TSwagRequestParameterInLocation;
  AType: TSwagTypeParameter; APattern, AFormat: string);
begin
  FName := name;
  FLocation := Location;
  FType := AType;
  FPattern := APattern;
  FFormat := AFormat;
end;

constructor MVCParamAttribute.Create(
  Name: string;
  Location: TSwagRequestParameterInLocation;
  AType: TClass; APattern, AFormat: string);
begin
  FName := name;
  FLocation := Location;
  FClassType := AType;
  FPattern := APattern;
  FFormat := AFormat;
end;

function MVCResponseBuilder: IMVCResponseBuilder;
begin
  Result := TMVCResponseBuilder.Create;
end;

// ---------------------------------------------------------------------------
// Standalone response helpers
// ---------------------------------------------------------------------------

function Status(const StatusCode: Word): IMVCResponse;
begin
  Result := MVCResponseBuilder.StatusCode(StatusCode).Build;
end;

function Status(const StatusCode: Word; const Message: string): IMVCResponse;
begin
  Result := MVCResponseBuilder.StatusCode(StatusCode).Body(Message).Build;
end;

function Status(const StatusCode: Word; const Body: TObject;
  const Owns: Boolean): IMVCResponse;
begin
  Result := MVCResponseBuilder.StatusCode(StatusCode).Body(Body, Owns).Build;
end;

function Ok: IMVCResponse;
begin
  Result := Status(http_status.OK);
end;

function Ok(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.OK, Body, Owns);
end;

function Ok(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.OK, Message);
end;

function Created(const Location: string; const Message: string): IMVCResponse;
var
  lBuilder: IMVCResponseBuilder;
begin
  lBuilder := MVCResponseBuilder.StatusCode(http_status.Created);
  if Location <> '' then
    lBuilder.Header('location', Location);
  if Message <> '' then
    lBuilder.Body(Message);
  Result := lBuilder.Build;
end;

function Created(const Location: string; const Body: TObject;
  const Owns: Boolean): IMVCResponse;
var
  lBuilder: IMVCResponseBuilder;
begin
  lBuilder := MVCResponseBuilder.StatusCode(http_status.Created);
  if Location <> '' then
    lBuilder.Header('location', Location);
  lBuilder.Body(Body, Owns);
  Result := lBuilder.Build;
end;

function NoContent: IMVCResponse;
begin
  Result := Status(http_status.NoContent);
end;

function NotFound: IMVCResponse;
begin
  Result := Status(http_status.NotFound);
end;

function NotFound(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.NotFound, Body, Owns);
end;

function NotFound(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.NotFound, Message);
end;

function BadRequest: IMVCResponse;
begin
  Result := Status(http_status.BadRequest);
end;

function BadRequest(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.BadRequest, Body, Owns);
end;

function BadRequest(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.BadRequest, Message);
end;

function Unauthorized: IMVCResponse;
begin
  Result := Status(http_status.Unauthorized);
end;

function Unauthorized(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.Unauthorized, Body, Owns);
end;

function Unauthorized(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.Unauthorized, Message);
end;

function Forbidden: IMVCResponse;
begin
  Result := Status(http_status.Forbidden);
end;

function Forbidden(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.Forbidden, Body, Owns);
end;

function Forbidden(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.Forbidden, Message);
end;

function Conflict: IMVCResponse;
begin
  Result := Status(http_status.Conflict);
end;

function Conflict(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.Conflict, Body, Owns);
end;

function Conflict(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.Conflict, Message);
end;

function UnsupportedMediaType: IMVCResponse;
begin
  Result := Status(http_status.UnsupportedMediaType);
end;

function UnsupportedMediaType(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.UnsupportedMediaType, Body, Owns);
end;

function UnsupportedMediaType(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.UnsupportedMediaType, Message);
end;

function UnprocessableEntity: IMVCResponse;
begin
  Result := Status(http_status.UnprocessableEntity);
end;

function UnprocessableEntity(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.UnprocessableEntity, Body, Owns);
end;

function UnprocessableEntity(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.UnprocessableEntity, Message);
end;

function InternalServerError: IMVCResponse;
begin
  Result := Status(http_status.InternalServerError);
end;

function InternalServerError(const Body: TObject; const Owns: Boolean): IMVCResponse;
begin
  Result := Status(http_status.InternalServerError, Body, Owns);
end;

function InternalServerError(const Message: string): IMVCResponse;
begin
  Result := Status(http_status.InternalServerError, Message);
end;

function Accepted(const Location: string; const Message: string): IMVCResponse;
var
  lBuilder: IMVCResponseBuilder;
begin
  lBuilder := MVCResponseBuilder.StatusCode(http_status.Accepted);
  if Location <> '' then
    lBuilder.Header('location', Location);
  if Message <> '' then
    lBuilder.Body(Message);
  Result := lBuilder.Build;
end;

function Accepted(const Location: string; const Body: TObject;
  const Owns: Boolean): IMVCResponse;
var
  lBuilder: IMVCResponseBuilder;
begin
  lBuilder := MVCResponseBuilder.StatusCode(http_status.Accepted);
  if Location <> '' then
    lBuilder.Header('location', Location);
  lBuilder.Body(Body, Owns);
  Result := lBuilder.Build;
end;

function NotModified: IMVCResponse;
begin
  Result := Status(http_status.NotModified);
end;

function Redirect(const Location: string): IMVCResponse;
begin
  Result := Redirect(Location, http_status.Found);
end;

function Redirect(const Location: string; const Permanent: Boolean;
  const PreserveMethod: Boolean): IMVCResponse;
var
  lStatus: Word;
begin
  if Permanent then
  begin
    if PreserveMethod then
      lStatus := http_status.PermanentRedirect    // 308: permanent + method preserved
    else
      lStatus := http_status.MovedPermanently;    // 301: permanent + method may change
  end
  else
  begin
    if PreserveMethod then
      lStatus := http_status.TemporaryRedirect    // 307: temporary + method preserved
    else
      lStatus := http_status.Found;               // 302: temporary + method may change
  end;
  Result := Redirect(Location, lStatus);
end;

function Redirect(const Location: string; const StatusCode: Word): IMVCResponse;
begin
  Result := MVCResponseBuilder
    .StatusCode(StatusCode)
    .Header('location', Location)
    .Build;
end;

function ProblemDetails(const StatusCode: Word; const Title: string;
  const Detail: string; const Instance: string): IMVCResponse;
var
  J: TJsonObject;
  lResp: TMVCProblemDetailsResponse;
begin
  J := TJsonObject.Create;
  J.S['type']   := 'about:blank';
  J.S['title']  := Title;
  J.I['status'] := StatusCode;
  if Detail <> '' then   J.S['detail']   := Detail;
  if Instance <> '' then J.S['instance'] := Instance;
  lResp := TMVCProblemDetailsResponse.Create;
  lResp.StatusCode := StatusCode;
  lResp.Data := J;
  lResp.OwnsData := True;
  Result := lResp;
end;

function ReasonPhraseFor(const StatusCode: Word): string;
begin
  Result := HTTP_STATUS.ReasonStringOrEmpty(StatusCode);
  if Result = '' then
    Result := 'Error';
end;

function TMVCResponseBuilder.Body(const MessageText: String): IMVCResponseBuilder;
begin
  Result := Self.Message(MessageText);
end;

function TMVCResponseBuilder.Build: IMVCResponse;
begin
  Result := TMVCResponse.Create;
  Result.Data := fData;
  TMVCResponse(Result).OwnsData := fOwnsData;
  Result.Message := fMessage;
  Result.ObjectDictionary := fObjectDict;
  Result.StatusCode := fStatusCode;
  Result.Headers := fHeaders;
  fBuilt := True;
end;

constructor TMVCResponseBuilder.Create;
begin
  inherited;
  fOwnsData := True;
  fBuilt := False;
  fStatusCode := HTTP_STATUS.OK;
  fHeaders := nil;
end;

function TMVCResponseBuilder.Body(const Data: TObject; const Owns: Boolean): IMVCResponseBuilder;
begin
  if fData <> nil then
  begin
    raise EMVCResponseBuilderException.Create('Body already contains a "Data" node - To add two or more "Data" nodes use "ObjectDict"');
  end;
  fData := Data;
  fOwnsData := Owns;
  Result := Self;
end;

destructor TMVCResponseBuilder.Destroy;
begin
  if not fBuilt then
  begin
    FreeAndNil(fData);
    FreeAndNil(fHeaders);
  end;
  inherited;
end;

function TMVCResponseBuilder.HasHeaders: Boolean;
begin
  Result := fHeaders <> nil;
end;

function TMVCResponseBuilder.Header(const Name: String; const Value: String): IMVCResponseBuilder;
begin
  if not HasHeaders then
  begin
    fHeaders := TStringList.Create;
  end;
  { Defence at the source, so a header carried by an IMVCResponse is already
    clean whatever host flushes it. }
  fHeaders.Values[MVCStripCRLF(Name)] := MVCStripCRLF(Value);
  Result := Self;
end;

function TMVCResponseBuilder.Message(
  const Message: String): IMVCResponseBuilder;
begin
  if not fMessage.IsEmpty then
  begin
    raise EMVCResponseBuilderException.Create('Body already contains a "Message" node');
  end;
  fMessage := Message;
  Result := Self;
end;

function TMVCResponseBuilder.Body(
  const ObjDictionary: IMVCObjectDictionary): IMVCResponseBuilder;
begin
  if fObjectDict <> nil then
  begin
    raise EMVCResponseBuilderException.Create('Body already contains an ObjectDict');
  end;
  fObjectDict := ObjDictionary;
  Result := Self;
end;

function TMVCResponseBuilder.StatusCode(
  const StatusCode: Integer): IMVCResponseBuilder;
begin
  fStatusCode := StatusCode;
  Result := Self;
end;

{ TMVCBaseResponse }

constructor TMVCBaseResponse.Create;
begin
  inherited;
end;

{ MVCInjectAttribute }

{ MVCInjectAttribute }

constructor MVCInjectAttribute.Create(ServiceName: String);
begin
  inherited Create;
  fServiceName := ServiceName;
end;

initialization

// https://quality.embarcadero.com/browse/RSP-38281
TRttiContext.KeepContext;

gIsShuttingDown := False;

gEncodingUTF8 := TEncoding.GetEncoding(TMVCCharSet.UTF_8);

finalization

FreeAndNil(gEncodingUTF8);

// https://quality.embarcadero.com/browse/RSP-38281
TRttiContext.DropContext;

end.
