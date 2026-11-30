// *************************************************************************** }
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
// ***************************************************************************
//
// The ActiveRecord HTTP filter on UniDAC (package dmvcframeworkUniDAC): the
// equivalent of ActiveRecordHTTPFilter, with UniDAC connect strings instead of
// FireDAC connection definitions. Pooling is UniDAC's own (TUniConnection.Pooling).
//
//   lEngine.Use(UniDACActiveRecordHTTPFilter(
//     'ProviderName=PostgreSQL;Server=localhost;Database=mydb;User ID=me;Password=secret'));

unit MVCFramework.Filters.ActiveRecord.UniDAC;

{$I dmvcframework.inc}

interface

uses
  Uni,
  MVCFramework,
  MVCFramework.Filters;

type
  TMVCUniDACConnectionDef = record
    ARConnectionName: string;
    ConnectString: string;
  end;

  /// <summary>Called on every new connection, after the connect string and before it is used:
  /// SpecificOptions, PoolingOptions and so on.</summary>
  TMVCUniDACConfigureProc = reference to procedure(const aConnection: TUniConnection);

function UniDACActiveRecordHTTPFilter(const ADefaultConnectString: string;
  const AConfigure: TMVCUniDACConfigureProc = nil): TMVCHTTPFilter; overload;
function UniDACActiveRecordHTTPFilter(const ADefaultConnectString: string;
  const AAdditionalConnections: TArray<TMVCUniDACConnectionDef>;
  const AConfigure: TMVCUniDACConfigureProc = nil): TMVCHTTPFilter; overload;

implementation

uses
  System.SysUtils,
  MVCFramework.ActiveRecord,
  MVCFramework.ActiveRecord.Connection,
  MVCFramework.ActiveRecord.UniDAC;

function NewConnection(const aConnectString: string; const aConfigure: TMVCUniDACConfigureProc): TUniConnection;
begin
  Result := TUniConnection.Create(nil);
  try
    Result.ConnectString := aConnectString;
    Result.LoginPrompt := False; // a login dialog in a server would hang the request
    Result.Pooling := True;
    if Assigned(aConfigure) then
      aConfigure(Result);
  except
    Result.Free;
    raise;
  end;
end;

procedure RegisterConnection(const aName, aConnectString: string; const aConfigure: TMVCUniDACConfigureProc);
var
  lConn: TUniConnection;
begin
  lConn := NewConnection(aConnectString, aConfigure);
  try
    AddUniDACConnection(aName, lConn, aoOwned);
  except
    lConn.Free; // not registered (e.g. duplicated name): still ours
    raise;
  end;
end;

function UniDACActiveRecordHTTPFilter(const ADefaultConnectString: string;
  const AConfigure: TMVCUniDACConfigureProc): TMVCHTTPFilter;
begin
  Result := UniDACActiveRecordHTTPFilter(ADefaultConnectString, nil, AConfigure);
end;

function UniDACActiveRecordHTTPFilter(const ADefaultConnectString: string;
  const AAdditionalConnections: TArray<TMVCUniDACConnectionDef>;
  const AConfigure: TMVCUniDACConfigureProc): TMVCHTTPFilter;
var
  lAdditional: TArray<TMVCUniDACConnectionDef>;
begin
  lAdditional := Copy(AAdditionalConnections);
  Result :=
    procedure (const AContext: TWebContext; const ANext: TMVCHTTPFilterNext)
    var
      I: Integer;
    begin
      try
        if ADefaultConnectString <> '' then
          RegisterConnection('default', ADefaultConnectString, AConfigure);
        for I := 0 to High(lAdditional) do
          RegisterConnection(lAdditional[I].ARConnectionName, lAdditional[I].ConnectString, AConfigure);
        ANext();
      finally
        // also when the action raises: the connections go back to the UniDAC pool
        if ADefaultConnectString <> '' then
          ActiveRecordConnectionsRegistry.RemoveDefaultConnection(False);
        for I := 0 to High(lAdditional) do
          ActiveRecordConnectionsRegistry.RemoveConnection(lAdditional[I].ARConnectionName, False);
      end;
    end;
end;

end.
