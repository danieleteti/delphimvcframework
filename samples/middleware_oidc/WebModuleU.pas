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
  TOIDCSampleWebModule = class(TWebModule)
    procedure WebModuleCreate(Sender: TObject);
    procedure WebModuleDestroy(Sender: TObject);
  private
    FEngine: TMVCEngine;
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
  WebModuleClass: TComponentClass = TOIDCSampleWebModule;

implementation

{$R *.dfm}

uses
  MVCFramework.Commons,
  MVCFramework.DotEnv,
  MVCFramework.JWT,
  MVCFramework.Filters.OIDC,
  MVCFramework.View.Renderers.TemplatePro,
  HomeControllerU;

procedure TOIDCSampleWebModule.WebModuleCreate(Sender: TObject);
var
  lOIDC: TMVCOIDCOptions;
begin
  FEngine := TMVCEngine.Create(Self,
    procedure(Config: TMVCConfig)
    begin
      Config[TMVCConfigKey.DefaultContentType] := TMVCMediaType.TEXT_HTML;
      Config[TMVCConfigKey.DefaultContentCharset] := TMVCConstants.DEFAULT_CONTENT_CHARSET;
      Config[TMVCConfigKey.DefaultViewFileExtension] := 'html';
      Config[TMVCConfigKey.ViewPath] := dotEnv.Env('DMVC_VIEW_PATH', 'templates');
    end);

  FEngine.SetViewEngine(TMVCTemplateProViewEngine);
  FEngine.AddController(THomeController);

  lOIDC := TMVCOIDCOptions.Default;
  lOIDC.OnUserAuthenticated := HandleOIDCUser;
  lOIDC.OnAuthRequired := HandleAuthRequired;
  lOIDC.Issuer := dotEnv.Env('OIDC_ISSUER', '');
  lOIDC.ClientId := dotEnv.Env('OIDC_CLIENT_ID', '');
  lOIDC.ClientSecret := dotEnv.Env('OIDC_CLIENT_SECRET', '');
  lOIDC.RedirectUri := dotEnv.Env('BASE_URL', 'http://localhost:8080') + '/auth/callback';
  lOIDC.JWTSecret := dotEnv.Env('JWT_SECRET', '');
  lOIDC.PostLoginRedirectURL := '/dashboard';
  lOIDC.PostLogoutRedirectURL := '/';
  lOIDC.JWTExpirationMinutes := dotEnv.Env('JWT_EXPIRATION_HOURS', 8) * 60;
  lOIDC.ClaimsToCheck := [TJWTCheckableClaim.ExpirationTime, TJWTCheckableClaim.IssuedAt];
  lOIDC.Cookie.Name := 'oidc_sample_session';
  lOIDC.Cookie.Secure := False; // plain http on localhost
  lOIDC.BaseURL := dotEnv.Env('BASE_URL', 'http://localhost:8080');
  FEngine.Use(OIDCAuthenticationBundle(lOIDC));
end;

procedure TOIDCSampleWebModule.HandleOIDCUser(
  const AContext: TWebContext;
  const AIDTokenClaims: TJsonObject;
  const AUserInfo: TJsonObject;
  const AUserRoles: TList<string>;
  const ASessionData: TDictionary<string, string>);
var
  LDisplayName: string;
begin
  ASessionData.AddOrSetValue('sub', AIDTokenClaims.S['sub']);

  if Assigned(AUserInfo) then
  begin
    ASessionData.AddOrSetValue('email', AUserInfo.S['email']);
    LDisplayName := AUserInfo.S['name'];
    if LDisplayName.IsEmpty then
      LDisplayName := AUserInfo.S['preferred_username'];
    ASessionData.AddOrSetValue('display_name', LDisplayName);
  end
  else
  begin
    ASessionData.AddOrSetValue('email', AIDTokenClaims.S['email']);
    ASessionData.AddOrSetValue('display_name', AIDTokenClaims.S['name']);
  end;

  AUserRoles.Add('user');
end;

procedure TOIDCSampleWebModule.HandleAuthRequired(
  const AContext: TWebContext;
  const AControllerQualifiedClassName: string;
  const AActionName: string;
  var AAuthenticationRequired: Boolean);
begin
  AAuthenticationRequired := not (SameText(AActionName, 'Index') and
    SameText(AControllerQualifiedClassName, 'HomeControllerU.THomeController'));
end;

procedure TOIDCSampleWebModule.WebModuleDestroy(Sender: TObject);
begin
  FEngine.Free;
end;

end.
