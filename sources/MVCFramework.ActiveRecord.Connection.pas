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
// The connection and the command TMVCActiveRecord works with, independent of the
// data access library. The FireDAC implementation is in MVCFramework.ActiveRecord
// (MVCFireDACConnection); others live in their own packages.
//
// Parameters are TFDParams on every library: ActiveRecord binds them as it always
// did, and an implementation for another library copies them onto its own.
//
// Each library registers, in the initialization of its unit, an adapter for its
// connection class (MVCActiveRecordConnection picks it) and a data access library
// that builds a connection from a FireDAC connection definition
// (ActiveRecordConnectionsRegistry.UseDataAccessLibrary selects it).

unit MVCFramework.ActiveRecord.Connection;

interface

uses
  System.SysUtils,
  System.Generics.Collections,
  Data.DB,
  FireDAC.Stan.Param,
  FireDAC.Comp.Client;

type
  EMVCActiveRecordAdapter = class(Exception)
  end;

  TMVCARCommandOption = (coUnidirectional, coDirectExecute);
  TMVCARCommandOptions = set of TMVCARCommandOption;

  TMVCARConnectionOwnership = (aoBorrowed, aoOwned);

  IMVCActiveRecordCommand = interface
    ['{ADC95417-B380-4504-8864-2F2EFB3B0141}']
    function Params: TFDParams;
    procedure Execute;
    /// <summary>The command owns the dataset.</summary>
    function Open: TDataSet;
    /// <summary>From now on the caller owns the dataset; the command no longer frees it.</summary>
    function DetachDataSet: TDataSet;
    function RowsAffected: Int64;
    procedure OpenWithValues(const aValues: array of Variant; const aTypes: array of TFieldType);
  end;

  IMVCActiveRecordConnection = interface
    ['{870CA240-2F33-4D34-8754-7A0F7E68B2FC}']
    function CreateCommand(const aSQL: string; const aOptions: TMVCARCommandOptions): IMVCActiveRecordCommand;
    /// <summary>One of the TMVCActiveRecordBackEnd values; connects if needed.</summary>
    function GetBackEnd: string;
    procedure StartTransaction;
    procedure Commit;
    procedure Rollback;
    function InTransaction: Boolean;
    function ConnectionObject: TCustomConnection;
    /// <summary>nil when the connection is not a FireDAC one.</summary>
    function AsFireDAC: TFDConnection;
  end;

  TMVCARConnectionAdapterFactory = reference to function(const aConnection: TCustomConnection): IMVCActiveRecordConnection;
  /// <summary>A new connection, owned by the caller, built from the FireDAC connection definition aConnectionDefName.</summary>
  TMVCARConnectionDefFactory = reference to function(const aConnectionDefName: string): TCustomConnection;

/// <summary>Assigns a value of unknown type. A string is bound as Unicode, as the fields of an entity are: left to
/// itself TFDParam makes it an ftString and converts it to ANSI.</summary>
procedure SetARParamValue(const aParam: TFDParam; const aValue: Variant);

/// <summary>Register in the initialization of the adapter unit, unregister in its finalization.</summary>
procedure RegisterARConnectionAdapter(aConnectionClass: TClass; aFactory: TMVCARConnectionAdapterFactory);
procedure UnregisterARConnectionAdapter(aConnectionClass: TClass);
/// <summary>The adapter of the most derived registered class aConnection inherits from. The adapter never owns
/// aConnection. Raises EMVCActiveRecordAdapter, naming the unit to add, when there is none.</summary>
function MVCActiveRecordConnection(const aConnection: TCustomConnection): IMVCActiveRecordConnection;

/// <summary>aName is case-insensitive ('firedac', 'unidac'). Register in the initialization of the library unit,
/// unregister in its finalization.</summary>
procedure RegisterARDataAccessLibrary(const aName: string; aFactory: TMVCARConnectionDefFactory);
procedure UnregisterARDataAccessLibrary(const aName: string);
/// <summary>Raises EMVCActiveRecordAdapter when aName is not registered.</summary>
function ARDataAccessLibrary(const aName: string): TMVCARConnectionDefFactory;

implementation

uses
  System.Variants;

// shortcut: no lock, registration is meant for initialization/finalization sections; add one if libraries
// ever get registered while requests run
var
  gAdapters: TDictionary<TClass, TMVCARConnectionAdapterFactory>;
  gLibraries: TDictionary<string, TMVCARConnectionDefFactory>;

type
  TAdapterUnit = record
    ConnectionClassName: string;
    UnitName: string;
  end;

const
  // the unit to add when a connection of a known library has no adapter
  ADAPTER_UNITS: array [0 .. 1] of TAdapterUnit = (
    (ConnectionClassName: 'TFDConnection'; UnitName: 'MVCFramework.ActiveRecord'),
    (ConnectionClassName: 'TUniConnection'; UnitName: 'MVCFramework.ActiveRecord.UniDAC (package dmvcframeworkUniDAC)'));

procedure SetARParamValue(const aParam: TFDParam; const aValue: Variant);
begin
  if (aParam.DataType = ftUnknown) and VarIsStr(aValue) then
    aParam.DataType := ftWideString;
  aParam.Value := aValue;
end;

procedure RegisterARConnectionAdapter(aConnectionClass: TClass; aFactory: TMVCARConnectionAdapterFactory);
begin
  gAdapters.AddOrSetValue(aConnectionClass, aFactory);
end;

procedure UnregisterARConnectionAdapter(aConnectionClass: TClass);
begin
  gAdapters.Remove(aConnectionClass);
end;

function MissingAdapterMessage(const aConnection: TCustomConnection): string;
var
  lClass: TClass;
  I: Integer;
begin
  lClass := aConnection.ClassType;
  while lClass <> nil do
  begin
    for I := Low(ADAPTER_UNITS) to High(ADAPTER_UNITS) do
      if SameText(lClass.ClassName, ADAPTER_UNITS[I].ConnectionClassName) then
        Exit(Format('No ActiveRecord adapter for %s: add %s to the uses clause',
          [aConnection.ClassName, ADAPTER_UNITS[I].UnitName]));
    lClass := lClass.ClassParent;
  end;
  Result := Format('No ActiveRecord adapter for %s: register one with RegisterARConnectionAdapter',
    [aConnection.ClassName]);
end;

function MVCActiveRecordConnection(const aConnection: TCustomConnection): IMVCActiveRecordConnection;
var
  lClass: TClass;
  lFactory: TMVCARConnectionAdapterFactory;
begin
  if aConnection = nil then
    raise EMVCActiveRecordAdapter.Create('MVCActiveRecordConnection: the connection is nil');
  lClass := aConnection.ClassType;
  while lClass <> nil do
  begin
    if gAdapters.TryGetValue(lClass, lFactory) then
      Exit(lFactory(aConnection));
    lClass := lClass.ClassParent;
  end;
  raise EMVCActiveRecordAdapter.Create(MissingAdapterMessage(aConnection));
end;

procedure RegisterARDataAccessLibrary(const aName: string; aFactory: TMVCARConnectionDefFactory);
begin
  gLibraries.AddOrSetValue(aName.ToLower, aFactory);
end;

procedure UnregisterARDataAccessLibrary(const aName: string);
begin
  gLibraries.Remove(aName.ToLower);
end;

function ARDataAccessLibrary(const aName: string): TMVCARConnectionDefFactory;
begin
  if not gLibraries.TryGetValue(aName.ToLower, Result) then
  begin
    if SameText(aName, 'unidac') then
      raise EMVCActiveRecordAdapter.Create('Unknown data access library "unidac": add ' +
        'MVCFramework.ActiveRecord.UniDAC (package dmvcframeworkUniDAC) to the uses clause');
    raise EMVCActiveRecordAdapter.CreateFmt('Unknown data access library "%s"', [aName]);
  end;
end;

initialization

gAdapters := TDictionary<TClass, TMVCARConnectionAdapterFactory>.Create;
gLibraries := TDictionary<string, TMVCARConnectionDefFactory>.Create;

finalization

gLibraries.Free;
gAdapters.Free;

end.
