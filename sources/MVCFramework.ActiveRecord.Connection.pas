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
/// The connection and the command TMVCActiveRecord works with, independent of the
// data access library. The FireDAC implementation is in MVCFramework.ActiveRecord
// (MVCFireDACConnection); others live in their own packages. This unit uses no
// data access library.
//
// ActiveRecord binds the parameters through IMVCARParam: each library implements
// it on its own parameter objects.
//
// Each library registers, in the initialization of its unit, an adapter for its
// connection class (MVCActiveRecordConnection picks it). A library can also register
// named connection definitions (RegisterARConnectionDef): AddConnection(name, defname),
// AddDefaultConnection(defname) and the ActiveRecord filters build their connections
// from them, and from the FireDAC connection definitions for the other names.

unit MVCFramework.ActiveRecord.Connection;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  Data.DB,
  Data.SqlTimSt;

type
  EMVCActiveRecordAdapter = class(Exception)
  end;

  TMVCARCommandOption = (coUnidirectional, coDirectExecute);
  TMVCARCommandOptions = set of TMVCARCommandOption;

  TMVCARConnectionOwnership = (aoBorrowed, aoOwned);

  /// <summary>A parameter of a command, whatever the library. The setters work as the TParam ones of the
  /// same name: each sets the data type and the value.</summary>
  IMVCARParam = interface
    ['{60CCAC97-3BB2-4D9B-B9F5-F7342953A3BC}']
    function GetName: string;
    function GetDataType: TFieldType;
    procedure SetDataType(const aValue: TFieldType);
    function GetDataTypeName: string;
    procedure SetDataTypeName(const aValue: string);
    function GetParamType: TParamType;
    procedure SetParamType(const aValue: TParamType);
    function GetIsNull: Boolean;
    function GetValue: Variant;
    procedure SetValue(const aValue: Variant);
    function GetAsString: string;
    procedure SetAsString(const aValue: string);
    procedure SetAsWideString(const aValue: string);
    procedure SetAsMemo(const aValue: AnsiString);
    procedure SetAsWideMemo(const aValue: string);
    procedure SetAsInteger(const aValue: Integer);
    procedure SetAsLargeInt(const aValue: Int64);
    procedure SetAsBoolean(const aValue: Boolean);
    procedure SetAsFloat(const aValue: Double);
    procedure SetAsCurrency(const aValue: Currency);
    procedure SetAsDate(const aValue: TDateTime);
    procedure SetAsTime(const aValue: TDateTime);
    procedure SetAsDateTime(const aValue: TDateTime);
    procedure SetAsSQLTimeStamp(const aValue: TSQLTimeStamp);
    procedure SetAsGuid(const aValue: TGUID);
    procedure LoadFromStream(const aStream: TStream; const aBlobType: TFieldType);
    /// <summary>Null, keeping the data type.</summary>
    procedure Clear;
    /// <summary>The parameter object of the library (TFDParam, ...); nil when there is none.</summary>
    function NativeParam: TObject;
    property Name: string read GetName;
    property DataType: TFieldType read GetDataType write SetDataType;
    /// <summary>The column type name the entity declares (MVCTableField); '' when none.</summary>
    property DataTypeName: string read GetDataTypeName write SetDataTypeName;
    property ParamType: TParamType read GetParamType write SetParamType;
    property IsNull: Boolean read GetIsNull;
    property Value: Variant read GetValue write SetValue;
    property AsString: string read GetAsString write SetAsString;
    property AsWideString: string write SetAsWideString;
    property AsMemo: AnsiString write SetAsMemo;
    property AsWideMemo: string write SetAsWideMemo;
    property AsInteger: Integer write SetAsInteger;
    property AsLargeInt: Int64 write SetAsLargeInt;
    property AsBoolean: Boolean write SetAsBoolean;
    property AsFloat: Double write SetAsFloat;
    property AsCurrency: Currency write SetAsCurrency;
    property AsDate: TDateTime write SetAsDate;
    property AsTime: TDateTime write SetAsTime;
    property AsDateTime: TDateTime write SetAsDateTime;
    property AsSQLTimeStamp: TSQLTimeStamp write SetAsSQLTimeStamp;
    property AsGuid: TGUID write SetAsGuid;
  end;

  IMVCActiveRecordCommand = interface
    ['{392C89B5-1D3E-4A5C-BDE0-E132191AEE39}']
    /// <summary>One parameter per distinct name, in order of first appearance.</summary>
    function ParamCount: Integer;
    function Param(const aIndex: Integer): IMVCARParam;
    /// <summary>nil when the statement has no parameter aName (case-insensitive).</summary>
    function FindParam(const aName: string): IMVCARParam;
    /// <summary>The parameter collection of the library (TFDParams, ...); nil when there is none.</summary>
    function NativeParams: TObject;
    procedure Execute;
    /// <summary>The command owns the dataset.</summary>
    function Open: TDataSet;
    /// <summary>From now on the caller owns the dataset; the command no longer frees it.</summary>
    function DetachDataSet: TDataSet;
    function RowsAffected: Int64;
    procedure OpenWithValues(const aValues: array of Variant; const aTypes: array of TFieldType);
  end;

  IMVCActiveRecordConnection = interface
    ['{07C6F86C-3560-44B4-AD6B-9B011F7F33FE}']
    function CreateCommand(const aSQL: string; const aOptions: TMVCARCommandOptions): IMVCActiveRecordCommand;
    /// <summary>One of the TMVCActiveRecordBackEnd values; connects if needed.</summary>
    function GetBackEnd: string;
    procedure StartTransaction;
    procedure Commit;
    procedure Rollback;
    function InTransaction: Boolean;
    function ConnectionObject: TCustomConnection;
  end;

  TMVCARConnectionAdapterFactory = reference to function(const aConnection: TCustomConnection): IMVCActiveRecordConnection;
  /// <summary>A new connection, owned by the caller.</summary>
  TMVCARConnectionFactory = reference to function: TCustomConnection;

/// <summary>Assigns a value of unknown type. A string is bound as Unicode, as the fields of an entity are: left to
/// itself a parameter makes it an ftString and converts it to ANSI.</summary>
procedure SetARParamValue(const aParam: IMVCARParam; const aValue: Variant);

/// <summary>Register in the initialization of the adapter unit, unregister in its finalization.</summary>
procedure RegisterARConnectionAdapter(aConnectionClass: TClass; aFactory: TMVCARConnectionAdapterFactory);
procedure UnregisterARConnectionAdapter(aConnectionClass: TClass);
/// <summary>The adapter of the most derived registered class aConnection inherits from. The adapter never owns
/// aConnection. Raises EMVCActiveRecordAdapter, naming the unit to add, when there is none.</summary>
function MVCActiveRecordConnection(const aConnection: TCustomConnection): IMVCActiveRecordConnection;

/// <summary>A named connection definition of a library other than FireDAC (aLibrary: 'unidac', ...). The name is
/// case-insensitive and wins over a FireDAC connection definition with the same name. Raises
/// EMVCActiveRecordAdapter when aName is already defined. Register at startup, before the first request.</summary>
procedure RegisterARConnectionDef(const aName, aLibrary: string; aFactory: TMVCARConnectionFactory);
procedure UnregisterARConnectionDef(const aName: string);
function IsARConnectionDef(const aName: string): Boolean;
/// <summary>A new connection, owned by the caller, from the definition aName. Raises EMVCActiveRecordAdapter
/// when aName is not defined.</summary>
function CreateARConnectionFromDef(const aName: string): TCustomConnection;

implementation

uses
  System.Variants;

// shortcut: no lock, adapters and definitions are registered at startup (initialization, before the
// server listens); add one if they ever get registered while requests run
var
  gAdapters: TDictionary<TClass, TMVCARConnectionAdapterFactory>;
  gConnectionDefs: TDictionary<string, TPair<string, TMVCARConnectionFactory>>;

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

procedure SetARParamValue(const aParam: IMVCARParam; const aValue: Variant);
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

procedure RegisterARConnectionDef(const aName, aLibrary: string; aFactory: TMVCARConnectionFactory);
var
  lDef: TPair<string, TMVCARConnectionFactory>;
begin
  if aName.Trim.IsEmpty then
    raise EMVCActiveRecordAdapter.Create('A connection definition needs a name');
  if gConnectionDefs.TryGetValue(aName.ToLower, lDef) then
    raise EMVCActiveRecordAdapter.CreateFmt('The connection definition "%s" is already defined (%s)',
      [aName, lDef.Key]);
  gConnectionDefs.Add(aName.ToLower, TPair<string, TMVCARConnectionFactory>.Create(aLibrary, aFactory));
end;

procedure UnregisterARConnectionDef(const aName: string);
begin
  gConnectionDefs.Remove(aName.ToLower);
end;

function IsARConnectionDef(const aName: string): Boolean;
begin
  Result := gConnectionDefs.ContainsKey(aName.ToLower);
end;

function CreateARConnectionFromDef(const aName: string): TCustomConnection;
var
  lDef: TPair<string, TMVCARConnectionFactory>;
begin
  if not gConnectionDefs.TryGetValue(aName.ToLower, lDef) then
    raise EMVCActiveRecordAdapter.CreateFmt('Unknown connection definition "%s"', [aName]);
  Result := lDef.Value();
end;

initialization

gAdapters := TDictionary<TClass, TMVCARConnectionAdapterFactory>.Create;
gConnectionDefs := TDictionary<string, TPair<string, TMVCARConnectionFactory>>.Create;

finalization

gConnectionDefs.Free;
gAdapters.Free;

end.
