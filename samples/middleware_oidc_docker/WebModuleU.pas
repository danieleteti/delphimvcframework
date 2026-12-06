unit WebModuleU;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  Web.HTTPApp,
  MVCFramework,
  JsonDataObjects;

type
  TOIDCDockerSampleWebModule = class(TWebModule)
    procedure WebModuleCreate(Sender: TObject);
    procedure WebModuleDestroy(Sender: TObject);
  private
    FEngine: TMVCEngine;
    procedure ConfigureDatabase;
    procedure HandleOIDCUser(
      const AContext: TWebContext;
      const AIDTokenClaims: TJsonObject;
      const AUserInfo: TJsonObject;
      const AUserRoles: TList<string>;
      const ASessionData: TDictionary<string, string>);
    procedure HandleAuthRequired(
      const AContext: TWebContext;
      const AControllerQualifiedClassName: string;
      const AActionName: string;
      var AAuthenticationRequired: Boolean);
  end;

var
  WebModuleClass: TComponentClass = TOIDCDockerSampleWebModule;

implementation

{$R *.dfm}

uses
  System.DateUtils,
  MVCFramework.Commons,
  MVCFramework.DotEnv,
  MVCFramework.JWT,
  MVCFramework.Logger,
  MVCFramework.View.Renderers.TemplatePro,
  MVCFramework.Filters.OIDC,
  MVCFramework.Filters.ActiveRecord,
  MVCFramework.ActiveRecord,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Def,
  FireDAC.Stan.Pool,
  FireDAC.Phys.PGDef,
  FireDAC.Phys.PG,
  FireDAC.DApt,
  FireDAC.Comp.Client,
  AppConfigU,
  MigrationServiceU,
  UserEntityU,
  HomeControllerU,
  DashboardControllerU,
  UserControllerU,
  HealthControllerU;

procedure TOIDCDockerSampleWebModule.ConfigureDatabase;
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + TAppConfig.DBName);
    LParams.Add('Server=' + TAppConfig.DBHost);
    LParams.Add('Port=' + TAppConfig.DBPort.ToString);
    LParams.Add('User_Name=' + TAppConfig.DBUser);
    LParams.Add('Password=' + TAppConfig.DBPassword);
    LParams.Add('Pooled=True');
    LParams.Add('POOL_MaximumItems=20');
    FDManager.AddConnectionDef('pgconnection', 'PG', LParams);
  finally
    LParams.Free;
  end;
end;

procedure TOIDCDockerSampleWebModule.WebModuleCreate(Sender: TObject);
var
  lOIDC: TMVCOIDCOptions;
begin
  // Database connection pool
  ConfigureDatabase;

  // Run database migrations
  try
    var LConn := TFDConnection.Create(nil);
    try
      LConn.ConnectionDefName := 'pgconnection';
      LConn.Connected := True;
      TMigrationService.ApplyMigrations(LConn);
    finally
      LConn.Free;
    end;
  except
    on E: Exception do
      LogE('Database migration failed: ' + E.Message);
  end;

  FEngine := TMVCEngine.Create(Self,
    procedure(Config: TMVCConfig)
    begin
      Config[TMVCConfigKey.DefaultContentType] := TMVCMediaType.TEXT_HTML;
      Config[TMVCConfigKey.DefaultContentCharset] := TMVCConstants.DEFAULT_CONTENT_CHARSET;
      Config[TMVCConfigKey.AllowUnhandledAction] := 'false';
      Config[TMVCConfigKey.DefaultViewFileExtension] := 'html';
      Config[TMVCConfigKey.ViewPath] := dotEnv.Env('DMVC_VIEW_PATH', 'templates');
      Config[TMVCConfigKey.ViewCache] := dotEnv.Env('DMVC_VIEW_CACHE', 'false');
      Config[TMVCConfigKey.ExposeServerSignature] := 'false';
      Config[TMVCConfigKey.ExposeXPoweredBy] := 'false';
    end);

  // View engine
  FEngine.SetViewEngine(TMVCTemplateProViewEngine);

  // Controllers
  FEngine.AddController(THomeController);
  FEngine.AddController(TDashboardController);
  FEngine.AddController(TUserController);
  FEngine.AddController(THealthController);

  // Filters (order matters: the first registered is the outermost)
  // 1. ActiveRecord: the DB connection per request. It must wrap OIDC, whose
  //    callback (HandleOIDCUser) reads and writes TUser.
  FEngine.Use(ActiveRecordHTTPFilter('pgconnection'));
  // 2. OIDC authentication
  lOIDC := TMVCOIDCOptions.Default;
  lOIDC.OnUserAuthenticated := HandleOIDCUser;
  lOIDC.OnAuthRequired := HandleAuthRequired;
  lOIDC.Issuer := TAppConfig.OIDCIssuer;
  lOIDC.ClientId := TAppConfig.OIDCClientId;
  lOIDC.ClientSecret := TAppConfig.OIDCClientSecret;
  lOIDC.RedirectUri := TAppConfig.OIDCRedirectUri;
  lOIDC.JWTSecret := TAppConfig.JWTSecret;
  lOIDC.PostLoginRedirectURL := '/dashboard';
  lOIDC.PostLogoutRedirectURL := '/';
  lOIDC.JWTExpirationMinutes := TAppConfig.JWTExpirationHours * 60;
  lOIDC.ClaimsToCheck := [TJWTCheckableClaim.ExpirationTime, TJWTCheckableClaim.IssuedAt];
  lOIDC.Cookie.Name := 'oidc_docker_session';
  lOIDC.Cookie.Secure := TAppConfig.BaseURL.StartsWith('https');
  lOIDC.BaseURL := TAppConfig.BaseURL;
  FEngine.Use(OIDCAuthenticationBundle(lOIDC));
end;

procedure TOIDCDockerSampleWebModule.HandleOIDCUser(
  const AContext: TWebContext;
  const AIDTokenClaims: TJsonObject;
  const AUserInfo: TJsonObject;
  const AUserRoles: TList<string>;
  const ASessionData: TDictionary<string, string>);
var
  LUser: TUser;
  LEmail, LDisplayName: string;
  LUserCount: Int64;
begin
  LEmail := '';
  LDisplayName := '';
  if Assigned(AUserInfo) then
  begin
    LEmail := AUserInfo.S['email'];
    LDisplayName := AUserInfo.S['name'];
    if LDisplayName.IsEmpty then
      LDisplayName := AUserInfo.S['preferred_username'];
  end;

  // Try to find existing user by OIDC subject
  LUser := TMVCActiveRecord.GetFirstByWhere<TUser>(
    'oidc_subject = ?', [AIDTokenClaims.S['sub']], False);
  try
    if Assigned(LUser) then
    begin
      LUser.Email := LEmail;
      LUser.DisplayName := LDisplayName;
      LUser.LastLoginAt := Now;
      LUser.Update;
    end
    else
    begin
      LUser := TUser.Create;
      LUser.OidcSubject := AIDTokenClaims.S['sub'];
      LUser.Email := LEmail;
      LUser.DisplayName := LDisplayName;
      LUser.LastLoginAt := Now;

      // First user to register becomes admin
      LUserCount := TMVCActiveRecord.Count<TUser>;
      if LUserCount = 0 then
        LUser.Role := 'admin'
      else
        LUser.Role := 'viewer';

      LUser.Insert;
      LogI('New user created: ' + LEmail + ' with role: ' + LUser.Role);
    end;

    AUserRoles.Add(LUser.Role);
    ASessionData.AddOrSetValue('user_id', LUser.Id.Value.ToString);
    ASessionData.AddOrSetValue('display_name', LUser.DisplayName.Value);
    ASessionData.AddOrSetValue('email', LEmail);
    ASessionData.AddOrSetValue('role', LUser.Role);
    ASessionData.AddOrSetValue('sub', AIDTokenClaims.S['sub']);
  finally
    LUser.Free;
  end;
end;

procedure TOIDCDockerSampleWebModule.HandleAuthRequired(
  const AContext: TWebContext;
  const AControllerQualifiedClassName: string;
  const AActionName: string;
  var AAuthenticationRequired: Boolean);
begin
  AAuthenticationRequired := True;

  if SameText(AControllerQualifiedClassName, 'HealthControllerU.THealthController') then
    AAuthenticationRequired := False
  else if SameText(AControllerQualifiedClassName, 'HomeControllerU.THomeController') then
    AAuthenticationRequired := False;
end;

procedure TOIDCDockerSampleWebModule.WebModuleDestroy(Sender: TObject);
begin
  FEngine.Free;
end;

end.
