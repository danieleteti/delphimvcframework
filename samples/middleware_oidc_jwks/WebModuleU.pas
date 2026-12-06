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
  TOIDCJWKSSampleWebModule = class(TWebModule)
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
  WebModuleClass: TComponentClass = TOIDCJWKSSampleWebModule;

implementation

{$R *.dfm}

uses
  MVCFramework.Commons,
  MVCFramework.DotEnv,
  MVCFramework.JWT,
  MVCFramework.Filters.OIDC,
  // JWKS support - opt-in, requires TaurusTLS + OpenSSL DLLs at runtime.
  // Without this unit, OIDC works but relies on TLS trust for ID token validation.
  // With this unit, ID token signatures are cryptographically verified against
  // the provider's public keys fetched from the JWKS endpoint.
  MVCFramework.OIDC.JWKS,
  MVCFramework.View.Renderers.TemplatePro,
  HomeControllerU;

procedure TOIDCJWKSSampleWebModule.WebModuleCreate(Sender: TObject);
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

  // The OIDC options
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

  // Cookie settings
  lOIDC.Cookie.Name := 'oidc_jwks_session';
  lOIDC.Cookie.Secure := False;  // Set True for HTTPS in production
  lOIDC.BaseURL := dotEnv.Env('BASE_URL', 'http://localhost:8080');

  // ---------------------------------------------------------------
  // JWKS SIGNATURE VERIFICATION (opt-in)
  // ---------------------------------------------------------------
  // When enabled, the bundle verifies the cryptographic signature
  // of ID tokens against the OIDC provider's public keys.
  //
  // TMVCJWKSClient.CreateFromIssuer() does:
  //   1. Fetches .well-known/openid-configuration from the issuer
  //   2. Extracts the jwks_uri field
  //   3. Downloads public keys (RSA, EC, Ed25519) in JWK format
  //   4. Caches them (default: 1 hour TTL, auto-refetches on key rotation)
  //   5. Converts JWK to PEM and creates the appropriate IJWTSigner
  //
  // This requires:
  //   - MVCFramework.OIDC.JWKS in the uses clause
  //   - TaurusTLS in the search path
  //   - OpenSSL DLLs (1.1.1+ or 3.x) in the application directory
  // ---------------------------------------------------------------
  if dotEnv.Env('OIDC_VERIFY_SIGNATURE', True) then
    lOIDC.JWKSProvider :=
      TMVCJWKSClient.CreateFromIssuer(
        dotEnv.Env('OIDC_ISSUER', ''),
        3600  // Cache TTL: 1 hour
      );

  FEngine.Use(OIDCAuthenticationBundle(lOIDC));
end;

procedure TOIDCJWKSSampleWebModule.HandleOIDCUser(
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

procedure TOIDCJWKSSampleWebModule.HandleAuthRequired(
  const AContext: TWebContext;
  const AControllerQualifiedClassName: string;
  const AActionName: string;
  var AAuthenticationRequired: Boolean);
begin
  AAuthenticationRequired := not (SameText(AActionName, 'Index') and
    SameText(AControllerQualifiedClassName, 'HomeControllerU.THomeController'));
end;

procedure TOIDCJWKSSampleWebModule.WebModuleDestroy(Sender: TObject);
begin
  FEngine.Free;
end;

end.
