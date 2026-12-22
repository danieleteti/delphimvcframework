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

unit MVCFramework.WebBroker.Response;

{$I dmvcframework.inc}

interface

uses
  System.Classes,
  System.SysUtils,
  Web.HTTPApp,
  MVCFramework;

type
  TMVCWebBrokerResponse = class(TMVCWebResponse)
  private
    FWebResponse: TWebResponse;
    fCookieExpiresInGMT: Boolean;
    procedure StripCRLFFromHeaders;
    procedure CookieExpiresToGMT;
    procedure PrepareToSend;
  protected
    function GetCustomHeaders: TStrings; override;
    function GetReasonString: string; override;
    function GetStatusCode: Integer; override;
    function GetCookies: TCookieCollection; override;
    function GetContentType: string; override;
    function GetContentEncoding: string; override;
    function GetLocation: string; override;
    function GetContent: string; override;
    procedure SetReasonString(const AValue: string); override;
    procedure SetStatusCode(const AValue: Integer); override;
    procedure SetContentType(const AValue: string); override;
    procedure SetLocation(const AValue: string); override;
    procedure SetContent(const AValue: string); override;
    procedure SetContentEncoding(const Value: string); override;
    function GetContentStream: TStream; override;
    function GetContentLength: Int64; override;
    procedure SetDate(const AValue: TDateTime); override;
    function GetRawWebResponse: TWebResponse; override;
  public
    constructor Create(const AWebResponse: TWebResponse);
    procedure Flush; override;
    procedure SetCustomHeader(const AName, AValue: string); override;
    procedure SetContentStream(const AStream: TStream; const AContentType: string); override;
    procedure InternalSetContentStream(const AStream: TStream; const AOwns: Boolean); override;
    function GetCustomHeader(const AName: string): string; override;
    procedure SendRedirect(const AUrl: string); override;
    procedure SendResponse; override;
    property WebResponse: TWebResponse read FWebResponse;
  end;

implementation

uses
  System.DateUtils,
  MVCFramework.Commons;

{ TMVCWebBrokerResponse }

constructor TMVCWebBrokerResponse.Create(const AWebResponse: TWebResponse);
begin
  inherited Create;
  FWebResponse := AWebResponse;
end;

procedure TMVCWebBrokerResponse.StripCRLFFromHeaders;
var
  I: Integer;
  lHeaders: TStrings;
  lLine: string;
begin
  { CustomHeaders is WebBroker's own TStrings and every writer reaches it
    directly, so this is the last point before it goes out. A CR/LF in a header
    value is response splitting; the other two hosts strip it in their own flush
    loop. }
  lHeaders := FWebResponse.CustomHeaders;
  for I := 0 to lHeaders.Count - 1 do
  begin
    lLine := lHeaders[I];
    if (Pos(#13, lLine) > 0) or (Pos(#10, lLine) > 0) then
      lHeaders[I] := MVCStripCRLF(lLine);
  end;
end;

{ TIdHTTPAppResponse by name, for the reason given in MVCFramework.WebBroker.Request:
  a unit reference would link IdHTTPWebBrokerBridge into every ISAPI and Apache binary }
function IsOrInheritsFromTIdHTTPAppResponse(AClass: TClass): Boolean;
begin
  while AClass <> nil do
  begin
    if AClass.ClassNameIs('TIdHTTPAppResponse') then
      Exit(True);
    AClass := AClass.ClassParent;
  end;
  Result := False;
end;

procedure TMVCWebBrokerResponse.CookieExpiresToGMT;
var
  I: Integer;
  lCookie: TCookie;
begin
  { TCookie.Expires is local time, as on the other hosts. The Indy bridge converts
    it to GMT when it copies the cookie to Indy; ISAPI and Apache write it through
    TCookie.GetHeaderValue, which prints it as it is followed by "GMT". }
  if fCookieExpiresInGMT or IsOrInheritsFromTIdHTTPAppResponse(FWebResponse.ClassType) then
    Exit;
  fCookieExpiresInGMT := True;
  for I := 0 to FWebResponse.Cookies.Count - 1 do
  begin
    lCookie := FWebResponse.Cookies[I];
    if lCookie.Expires > -1 then // -1: no Expires, a session cookie
    try
      lCookie.Expires := TTimeZone.Local.ToUniversalTime(lCookie.Expires);
    except
      on ELocalTimeInvalid do // inside the hour skipped by the switch to daylight saving time
        lCookie.Expires := TTimeZone.Local.ToUniversalTime(IncHour(lCookie.Expires)) - OneHour;
    end;
  end;
end;

procedure TMVCWebBrokerResponse.PrepareToSend;
begin
  StripCRLFFromHeaders;
  CookieExpiresToGMT;
end;

procedure TMVCWebBrokerResponse.Flush;
begin
  PrepareToSend;
  if not FWebResponse.Sent then
  begin
    // an empty response stays empty: with no body the Indy bridge writes
    // "<HTML><BODY><B>202 Accepted</B></BODY></HTML>"; a zero-length stream is Content-Length: 0
    if (FWebResponse.ContentStream = nil) and (FWebResponse.Content = '') then
      FWebResponse.ContentStream := TMemoryStream.Create;
    FWebResponse.SendResponse;
  end;
end;

function TMVCWebBrokerResponse.GetContent: string;
begin
  Result := FWebResponse.Content;
end;

function TMVCWebBrokerResponse.GetContentEncoding: string;
begin
  Result := FWebResponse.ContentEncoding;
end;

function TMVCWebBrokerResponse.GetContentType: string;
begin
  Result := FWebResponse.ContentType;
end;

function TMVCWebBrokerResponse.GetCookies: TCookieCollection;
begin
  Result := FWebResponse.Cookies;
end;

function TMVCWebBrokerResponse.GetCustomHeaders: TStrings;
begin
  Result := FWebResponse.CustomHeaders;
end;

function TMVCWebBrokerResponse.GetLocation: string;
begin
  Result := CustomHeaders.Values['location'];
end;

function TMVCWebBrokerResponse.GetRawWebResponse: TWebResponse;
begin
  Result := FWebResponse;
end;

function TMVCWebBrokerResponse.GetReasonString: string;
begin
  Result := FWebResponse.ReasonString;
end;

function TMVCWebBrokerResponse.GetStatusCode: Integer;
begin
  Result := FWebResponse.StatusCode;
end;

procedure TMVCWebBrokerResponse.SetContent(const AValue: string);
begin
  FWebResponse.Content := AValue;
end;

procedure TMVCWebBrokerResponse.SetContentEncoding(const Value: string);
begin
  FWebResponse.ContentEncoding := Value;
end;

procedure TMVCWebBrokerResponse.SetContentStream(const AStream: TStream; const AContentType: string);
begin
  FWebResponse.ContentStream := AStream;
  ContentType := AContentType;
end;

procedure TMVCWebBrokerResponse.SetContentType(const AValue: string);
begin
  FWebResponse.ContentType := AValue;
end;

procedure TMVCWebBrokerResponse.SetCustomHeader(const AName, AValue: string);
begin
  FWebResponse.SetCustomHeader(MVCStripCRLF(AName), MVCStripCRLF(AValue));
end;

procedure TMVCWebBrokerResponse.SetLocation(const AValue: string);
begin
  CustomHeaders.Values['location'] := AValue;
end;

procedure TMVCWebBrokerResponse.SetReasonString(const AValue: string);
begin
  FWebResponse.ReasonString := MVCStripCRLF(AValue);
end;

procedure TMVCWebBrokerResponse.SetStatusCode(const AValue: Integer);
var
  lReason: string;
begin
  FWebResponse.StatusCode := AValue;
  // WebBroker's StatusString table is older than RFC 9110: the framework's wins
  lReason := HTTP_STATUS.ReasonStringOrEmpty(AValue);
  if lReason <> '' then
    FWebResponse.ReasonString := lReason;
end;

function TMVCWebBrokerResponse.GetContentStream: TStream;
begin
  Result := FWebResponse.ContentStream;
end;

procedure TMVCWebBrokerResponse.InternalSetContentStream(const AStream: TStream; const AOwns: Boolean);
begin
  FWebResponse.ContentStream := AStream;
  FWebResponse.FreeContentStream := AOwns;
end;

function TMVCWebBrokerResponse.GetContentLength: Int64;
begin
  Result := FWebResponse.ContentLength;
end;

procedure TMVCWebBrokerResponse.SetDate(const AValue: TDateTime);
begin
  FWebResponse.Date := AValue;
end;

function TMVCWebBrokerResponse.GetCustomHeader(const AName: string): string;
begin
  Result := FWebResponse.GetCustomHeader(AName);
end;

procedure TMVCWebBrokerResponse.SendRedirect(const AUrl: string);
begin
  CookieExpiresToGMT;
  FWebResponse.SendRedirect(MVCStripCRLF(AUrl));
end;

procedure TMVCWebBrokerResponse.SendResponse;
begin
  PrepareToSend;
  FWebResponse.SendResponse;
end;

end.
