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
/// TMVCActiveRecord on a Devart UniDAC connection (package dmvcframeworkUniDAC).
//
// A TUniConnection goes wherever a TCustomConnection is accepted: TMyEntity.Create(lConn),
// AddDefaultConnection(lConn, True), Select(..., lConn), TMVCRepositoryWithConnection<T>.Create(lConn),
// or AddDefaultUniDACConnection(lConn).
//
// Named connection definitions, in UniDAC's own format: AddUniDACConnectionDef(name, connectstring,
// specificoptions), or from the .env with AddUniDACConnectionDefsFromDotEnv:
//
//   unidac.MainDB.ConnectString=Provider Name=PostgreSQL;Server=localhost;Database=mydb;User ID=app;Password=${db_password};Pooling=True
//   unidac.MainDB.SpecificOptions.UseUnicode=True
//
// AddConnection(name, 'MainDB'), AddDefaultConnection('MainDB') and ActiveRecordHTTPFilter('MainDB') then
// build TUniConnection objects from it. ActiveRecord sets nothing else on the connection: what the
// definition does not name keeps UniDAC's default.
//
// Parameters: ActiveRecord binds into IMVCARParam holders, one per distinct name; the command
// copies them onto TUniQuery.Params by name before executing, and output parameters back.
// Each command is a read-only TUniQuery without ExtendedFieldsInfo (ActiveRecord does not read it).
// Fetching: a command ActiveRecord asks for as unidirectional (the loads that fill entities,
// SelectUnidirectionalDataSet) is a UniDirectional TUniQuery, which keeps only the current row, on
// InterBase/Firebird, SQLite and PostgreSQL (with CursorWithHold, else the cursor runs on another
// session outside a transaction). On MySQL a UniDirectional cursor runs on another session, also in a
// transaction (it does not see its rows); SQL Server and Oracle are not verified: those fetch all at
// Open, as every other command does.

unit MVCFramework.ActiveRecord.UniDAC;

interface

uses
  Uni,
  MVCFramework.DotEnv,
  MVCFramework.ActiveRecord.Connection;

function MVCUniDACConnection(const aConnection: TUniConnection): IMVCActiveRecordConnection;
procedure AddUniDACConnection(const aName: string; const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership = aoBorrowed);
procedure AddDefaultUniDACConnection(const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership = aoBorrowed);

/// <summary>Defines the connection aName: each connection built from it is a new TUniConnection with
/// ConnectString := aConnectString, then every line of aSpecificOptions ('Option=Value' or
/// 'Provider.Option=Value') set in SpecificOptions. Nothing else is set. Raises when aName is already
/// defined or aConnectString is not valid for UniDAC. Call it at startup.</summary>
procedure AddUniDACConnectionDef(const aName, aConnectString: string; const aSpecificOptions: TArray<string> = nil);
/// <summary>AddUniDACConnectionDef for each unidac.&lt;name&gt;.ConnectString key of aDotEnv (nil: dotEnv), with the
/// unidac.&lt;name&gt;.SpecificOptions.&lt;option&gt; keys as its specific options. The connection name is the part
/// between the first two dots. Raises on any other unidac.* key and on a name without ConnectString.</summary>
procedure AddUniDACConnectionDefsFromDotEnv(const aDotEnv: IMVCDotEnv = nil);

implementation

uses
  System.SysUtils,
  System.StrUtils,
  System.Classes,
  System.Variants,
  System.Generics.Collections,
  System.Generics.Defaults,
  Data.DB,
  Data.SqlTimSt,
  DBAccess,
  VirtualTable,
  MVCFramework.Commons,
  MVCFramework.Logger,
  MVCFramework.ActiveRecord;

const
  UNIDAC_LIBRARY = 'unidac';
  DOTENV_PREFIX = 'unidac.';
  DOTENV_CONNECT_STRING = 'ConnectString';
  DOTENV_SPECIFIC_OPTIONS = 'SpecificOptions.';

// shortcut: unsynchronized, two threads can both log the warning once; harmless
var
  gWarnedEnableMemos: Boolean = False;
  gWarnedUseUnicode: Boolean = False;

type
  /// <summary>The value ActiveRecord binds to a parameter name, copied onto every UniDAC parameter with
  /// that name when the command runs.</summary>
  TMVCUniDACParam = class(TInterfacedObject, IMVCARParam)
  private
    fName: string;
    fDataType: TFieldType;
    fDataTypeName: string;
    fParamType: TParamType;
    fValue: Variant;
    fBlob: TBytes;
    fHasBlob: Boolean;
    procedure Put(const aDataType: TFieldType; const aValue: Variant);
  public
    constructor Create(const aName: string);
    procedure ApplyTo(const aParam: TDAParam);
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
    procedure Clear;
    function NativeParam: TObject;
  end;

  TMVCUniDACCommand = class(TInterfacedObject, IMVCActiveRecordCommand)
  private
    fQuery: TUniQuery;
    fOwnsQuery: Boolean;
    fParams: TArray<IMVCARParam>;
    fReturned: TVirtualTable;
    fOwnsReturned: Boolean;
    fInterBase: Boolean;
    function FindHolder(const aName: string): TMVCUniDACParam;
    procedure PrepareRun;
    procedure CopyParamsToQuery;
    procedure CopyOutputParamsBack;
    function HasReturningParams: Boolean;
    function OpenReturning: TDataSet;
  public
    constructor Create(const aConnection: TUniConnection; const aSQL: string;
      const aOptions: TMVCARCommandOptions);
    destructor Destroy; override;
    function ParamCount: Integer;
    function Param(const aIndex: Integer): IMVCARParam;
    function FindParam(const aName: string): IMVCARParam;
    function NativeParams: TObject;
    procedure Execute;
    function Open: TDataSet;
    function DetachDataSet: TDataSet;
    function RowsAffected: Int64;
    procedure OpenWithValues(const aValues: array of Variant; const aTypes: array of TFieldType);
  end;

  TMVCUniDACConnection = class(TInterfacedObject, IMVCActiveRecordConnection)
  private
    fConnection: TUniConnection;
    fBackEnd: string;
    function IsFirebird: Boolean;
  public
    constructor Create(const aConnection: TUniConnection);
    function CreateCommand(const aSQL: string; const aOptions: TMVCARCommandOptions): IMVCActiveRecordCommand;
    function GetBackEnd: string;
    procedure StartTransaction;
    procedure Commit;
    procedure Rollback;
    function InTransaction: Boolean;
    function ConnectionObject: TCustomConnection;
  end;

function MVCUniDACConnection(const aConnection: TUniConnection): IMVCActiveRecordConnection;
begin
  Result := TMVCUniDACConnection.Create(aConnection);
end;

procedure AddUniDACConnection(const aName: string; const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership);
begin
  ActiveRecordConnectionsRegistry.AddConnection(aName, MVCUniDACConnection(aConnection), aOwnership);
end;

procedure AddDefaultUniDACConnection(const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership);
begin
  ActiveRecordConnectionsRegistry.AddDefaultConnection(MVCUniDACConnection(aConnection), aOwnership);
end;

function NewUniDACConnection(const aConnectString: string; const aSpecificOptions: TArray<string>): TUniConnection;
var
  I, lEq: Integer;
begin
  Result := TUniConnection.Create(nil);
  try
    Result.ConnectString := aConnectString; // raises EConnectionStringError on an unknown parameter name
    if Result.ProviderName.IsEmpty then // e.g. a ${variable} missing from the .env
      raise EMVCActiveRecord.Create('UniDAC connect string without "Provider Name"');
    for I := 0 to High(aSpecificOptions) do
    begin
      lEq := Pos('=', aSpecificOptions[I]);
      if lEq < 2 then
        raise EMVCActiveRecord.CreateFmt('UniDAC specific option "%s": expected Option=Value',
          [aSpecificOptions[I]]);
      // Values, not Add: the connect string has already listed every option with its default, and an
      // added line would follow that one and be ignored
      Result.SpecificOptions.Values[Copy(aSpecificOptions[I], 1, lEq - 1)] :=
        Copy(aSpecificOptions[I], lEq + 1, MaxInt);
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure AddUniDACConnectionDef(const aName, aConnectString: string; const aSpecificOptions: TArray<string>);
var
  lConnectString: string;
  lOptions: TArray<string>;
begin
  lConnectString := aConnectString;
  lOptions := Copy(aSpecificOptions);
  NewUniDACConnection(lConnectString, lOptions).Free; // a wrong connect string fails here, not at the first request
  RegisterARConnectionDef(aName, UNIDAC_LIBRARY,
    function: TCustomConnection
    begin
      Result := NewUniDACConnection(lConnectString, lOptions);
    end);
end;

procedure AddUniDACConnectionDefsFromDotEnv(const aDotEnv: IMVCDotEnv);
var
  lDotEnv: IMVCDotEnv;
  lConnectStrings: TDictionary<string, string>;
  lOptions: TObjectDictionary<string, TList<string>>;
  lEntry, lKey, lRest, lName, lProperty: string;
  lPos: Integer;
  lNames: TArray<string>;
  lNameOptions: TList<string>;
begin
  lDotEnv := aDotEnv;
  if lDotEnv = nil then
    lDotEnv := dotEnv;
  lConnectStrings := TDictionary<string, string>.Create(TIStringComparer.Ordinal);
  lOptions := TObjectDictionary<string, TList<string>>.Create([doOwnsValues], TIStringComparer.Ordinal);
  try
    for lEntry in lDotEnv.ToArray do
    begin
      lKey := lEntry.Substring(0, lEntry.IndexOf('='));
      if not lKey.StartsWith(DOTENV_PREFIX, True) then
        Continue;
      lRest := lKey.Substring(Length(DOTENV_PREFIX));
      lPos := lRest.IndexOf('.');
      if lPos <= 0 then
        raise EMVCActiveRecord.CreateFmt('.env key "%s": expected %s<name>.%s or %s<name>.%s<option>',
          [lKey, DOTENV_PREFIX, DOTENV_CONNECT_STRING, DOTENV_PREFIX, DOTENV_SPECIFIC_OPTIONS]);
      lName := lRest.Substring(0, lPos);
      lProperty := lRest.Substring(lPos + 1);
      if SameText(lProperty, DOTENV_CONNECT_STRING) then
        lConnectStrings.AddOrSetValue(lName, lDotEnv.Env(lKey))
      else if lProperty.StartsWith(DOTENV_SPECIFIC_OPTIONS, True) and
        (Length(lProperty) > Length(DOTENV_SPECIFIC_OPTIONS)) then
      begin
        if not lOptions.TryGetValue(lName, lNameOptions) then
        begin
          lNameOptions := TList<string>.Create;
          lOptions.Add(lName, lNameOptions);
        end;
        lNameOptions.Add(lProperty.Substring(Length(DOTENV_SPECIFIC_OPTIONS)) + '=' + lDotEnv.Env(lKey));
      end
      else
        raise EMVCActiveRecord.CreateFmt('.env key "%s": expected %s<name>.%s or %s<name>.%s<option>',
          [lKey, DOTENV_PREFIX, DOTENV_CONNECT_STRING, DOTENV_PREFIX, DOTENV_SPECIFIC_OPTIONS]);
    end;
    for lName in lOptions.Keys do
      if not lConnectStrings.ContainsKey(lName) then
        raise EMVCActiveRecord.CreateFmt('.env: %s%s has specific options but no %s',
          [DOTENV_PREFIX, lName, DOTENV_CONNECT_STRING]);
    lNames := lConnectStrings.Keys.ToArray;
    TArray.Sort<string>(lNames);
    for lName in lNames do
    begin
      if lOptions.TryGetValue(lName, lNameOptions) then
        AddUniDACConnectionDef(lName, lConnectStrings[lName], lNameOptions.ToArray)
      else
        AddUniDACConnectionDef(lName, lConnectStrings[lName]);
    end;
  finally
    lOptions.Free;
    lConnectStrings.Free;
  end;
end;

function UniDACAdapter(const aConnection: TCustomConnection): IMVCActiveRecordConnection;
begin
  Result := MVCUniDACConnection(aConnection as TUniConnection);
end;

/// <summary>FireDAC accepts "?" markers (Where('a = ?', [...])), UniDAC does not: each "?"
/// outside string literals, quoted identifiers and comments becomes :dmvc_p1, :dmvc_p2, ...</summary>
function NamePositionalParams(const aSQL: string): string;
var
  lSB: TStringBuilder;
  I, lLen, lIndex: Integer;
  lCh: Char;
begin
  if Pos('?', aSQL) = 0 then
    Exit(aSQL);
  lSB := TStringBuilder.Create(Length(aSQL) + 32);
  try
    lLen := Length(aSQL);
    lIndex := 0;
    I := 1;
    while I <= lLen do
    begin
      lCh := aSQL[I];
      if (lCh = '''') or (lCh = '"') then
      begin
        // quoted: copy up to the closing quote (a doubled quote stays inside)
        lSB.Append(lCh);
        Inc(I);
        while I <= lLen do
        begin
          lSB.Append(aSQL[I]);
          if aSQL[I] = lCh then
          begin
            if (I < lLen) and (aSQL[I + 1] = lCh) then
            begin
              lSB.Append(lCh);
              Inc(I, 2);
              Continue;
            end;
            Break;
          end;
          Inc(I);
        end;
        Inc(I);
        Continue;
      end;
      if (lCh = '-') and (I < lLen) and (aSQL[I + 1] = '-') then
      begin
        while (I <= lLen) and (aSQL[I] <> #10) do
        begin
          lSB.Append(aSQL[I]);
          Inc(I);
        end;
        Continue;
      end;
      if (lCh = '/') and (I < lLen) and (aSQL[I + 1] = '*') then
      begin
        lSB.Append('/*');
        Inc(I, 2);
        while (I <= lLen) and not ((aSQL[I] = '*') and (I < lLen) and (aSQL[I + 1] = '/')) do
        begin
          lSB.Append(aSQL[I]);
          Inc(I);
        end;
        if I <= lLen then
        begin
          lSB.Append('*/');
          Inc(I, 2);
        end;
        Continue;
      end;
      if lCh = '?' then
      begin
        Inc(lIndex);
        lSB.Append(':dmvc_p').Append(lIndex); // a bind name must start with a letter (Oracle)
      end
      else
        lSB.Append(lCh);
      Inc(I);
    end;
    Result := lSB.ToString;
  finally
    lSB.Free;
  end;
end;

{ TMVCUniDACParam }

constructor TMVCUniDACParam.Create(const aName: string);
begin
  inherited Create;
  fName := aName;
  fValue := Null;
end;

procedure TMVCUniDACParam.Put(const aDataType: TFieldType; const aValue: Variant);
begin
  fDataType := aDataType;
  fValue := aValue;
  fHasBlob := False;
end;

procedure TMVCUniDACParam.ApplyTo(const aParam: TDAParam);
begin
  if fParamType <> ptUnknown then
    aParam.ParamType := fParamType;
  if fParamType = ptOutput then
  begin
    aParam.DataType := fDataType;
    Exit;
  end;
  if (fDataType = ftUnknown) and GetIsNull then
    raise EMVCActiveRecord.CreateFmt('UniDAC: parameter "%s" was never bound', [fName]);
  if fDataType = ftGuid then
    aParam.DataType := ftString // UniDAC providers bind a TGUID as its text, like FireDAC on a char column
  else if fDataType = ftDateTime then
    aParam.DataType := ftTimeStamp // ftDateTime drops the milliseconds on some UniDAC providers
  else
    aParam.DataType := fDataType;
  // no Size: UniDAC sizes the parameter from its value (a large Size makes Oracle bind it as LONG, ORA-24816)
  if GetIsNull then
    aParam.Value := Null
  else if fHasBlob then
    aParam.AsBlob := fBlob
  else if fDataType = ftGuid then
    aParam.AsString := VarToStr(fValue)
  else
    aParam.Value := fValue;
end;

function TMVCUniDACParam.GetName: string;
begin
  Result := fName;
end;

function TMVCUniDACParam.GetDataType: TFieldType;
begin
  Result := fDataType;
end;

procedure TMVCUniDACParam.SetDataType(const aValue: TFieldType);
begin
  fDataType := aValue;
end;

function TMVCUniDACParam.GetDataTypeName: string;
begin
  Result := fDataTypeName;
end;

procedure TMVCUniDACParam.SetDataTypeName(const aValue: string);
begin
  fDataTypeName := aValue;
end;

function TMVCUniDACParam.GetParamType: TParamType;
begin
  Result := fParamType;
end;

procedure TMVCUniDACParam.SetParamType(const aValue: TParamType);
begin
  fParamType := aValue;
end;

function TMVCUniDACParam.GetIsNull: Boolean;
begin
  Result := (not fHasBlob) and (VarIsNull(fValue) or VarIsEmpty(fValue));
end;

function TMVCUniDACParam.GetValue: Variant;
begin
  Result := fValue; // Null for a blob: ActiveRecord never reads a blob parameter back
end;

procedure TMVCUniDACParam.SetValue(const aValue: Variant);
begin
  // an untyped value takes the type of the variant, as a TParam does
  if (fDataType = ftUnknown) and not (VarIsNull(aValue) or VarIsEmpty(aValue)) then
    fDataType := VarTypeToDataType(VarType(aValue));
  fValue := aValue;
  fHasBlob := False;
end;

function TMVCUniDACParam.GetAsString: string;
begin
  Result := VarToStr(fValue);
end;

procedure TMVCUniDACParam.SetAsString(const aValue: string);
begin
  Put(ftString, aValue);
end;

procedure TMVCUniDACParam.SetAsWideString(const aValue: string);
begin
  Put(ftWideString, aValue);
end;

procedure TMVCUniDACParam.SetAsMemo(const aValue: AnsiString);
begin
  Put(ftMemo, string(aValue));
end;

procedure TMVCUniDACParam.SetAsWideMemo(const aValue: string);
begin
  Put(ftWideMemo, aValue);
end;

procedure TMVCUniDACParam.SetAsInteger(const aValue: Integer);
begin
  Put(ftInteger, aValue);
end;

procedure TMVCUniDACParam.SetAsLargeInt(const aValue: Int64);
begin
  Put(ftLargeint, aValue);
end;

procedure TMVCUniDACParam.SetAsBoolean(const aValue: Boolean);
begin
  Put(ftBoolean, aValue);
end;

procedure TMVCUniDACParam.SetAsFloat(const aValue: Double);
begin
  Put(ftFloat, aValue);
end;

procedure TMVCUniDACParam.SetAsCurrency(const aValue: Currency);
begin
  Put(ftCurrency, aValue);
end;

procedure TMVCUniDACParam.SetAsDate(const aValue: TDateTime);
begin
  Put(ftDate, VarFromDateTime(aValue));
end;

procedure TMVCUniDACParam.SetAsTime(const aValue: TDateTime);
begin
  Put(ftTime, VarFromDateTime(aValue));
end;

procedure TMVCUniDACParam.SetAsDateTime(const aValue: TDateTime);
begin
  Put(ftDateTime, VarFromDateTime(aValue));
end;

procedure TMVCUniDACParam.SetAsSQLTimeStamp(const aValue: TSQLTimeStamp);
begin
  Put(ftTimeStamp, VarSQLTimeStampCreate(aValue));
end;

procedure TMVCUniDACParam.SetAsGuid(const aValue: TGUID);
begin
  Put(ftGuid, GUIDToString(aValue));
end;

procedure TMVCUniDACParam.LoadFromStream(const aStream: TStream; const aBlobType: TFieldType);
begin
  SetLength(fBlob, aStream.Size - aStream.Position);
  if Length(fBlob) > 0 then
    aStream.ReadBuffer(fBlob[0], Length(fBlob));
  fDataType := aBlobType;
  fValue := Null;
  fHasBlob := True;
end;

procedure TMVCUniDACParam.Clear;
begin
  fValue := Null;
  fBlob := nil;
  fHasBlob := False;
end;

function TMVCUniDACParam.NativeParam: TObject;
begin
  Result := nil; // the value goes onto every UniDAC parameter with this name
end;

{ TMVCUniDACCommand }

constructor TMVCUniDACCommand.Create(const aConnection: TUniConnection; const aSQL: string;
  const aOptions: TMVCARCommandOptions);
var
  I: Integer;
begin
  inherited Create;
  fQuery := TUniQuery.Create(nil);
  fOwnsQuery := True;
  fQuery.Connection := aConnection;
  fInterBase := SameText(aConnection.ProviderName, 'InterBase');
  fQuery.ReadOnly := True;
  // ActiveRecord reads no NOT NULL / sequence / origin info: skip the extra catalog query per open that
  // fetches it (default True on InterBase/Firebird and PostgreSQL)
  if MatchText(aConnection.ProviderName, ['InterBase', 'PostgreSQL', 'SQLite']) then
    fQuery.SpecificOptions.Values['ExtendedFieldsInfo'] := 'False';
  // UniDirectional keeps only the current row (and implies FetchAll=False), where the cursor stays on the
  // session of the connection (see the unit header); otherwise fetch all at Open
  fQuery.UniDirectional := (coUnidirectional in aOptions) and
    MatchText(aConnection.ProviderName, ['InterBase', 'PostgreSQL', 'SQLite']);
  if fQuery.UniDirectional and SameText(aConnection.ProviderName, 'PostgreSQL') then
    fQuery.SpecificOptions.Values['CursorWithHold'] := 'True';
  if not fQuery.UniDirectional then
    fQuery.SpecificOptions.Values['FetchAll'] := 'True';
  fQuery.SQL.Text := NamePositionalParams(aSQL);
  // one holder per distinct name, in order of first appearance (FireDAC semantics)
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if fQuery.Params[I].ParamType = ptOutput then
      Continue; // created by UniDAC for a RETURNING clause
    if FindHolder(fQuery.Params[I].Name) = nil then
      fParams := fParams + [TMVCUniDACParam.Create(fQuery.Params[I].Name)];
  end;
end;

destructor TMVCUniDACCommand.Destroy;
begin
  if fOwnsReturned then
    fReturned.Free;
  if fOwnsQuery then
    fQuery.Free;
  inherited;
end;

function TMVCUniDACCommand.FindHolder(const aName: string): TMVCUniDACParam;
var
  I: Integer;
begin
  for I := 0 to High(fParams) do
    if SameText(fParams[I].Name, aName) then
      Exit(TMVCUniDACParam(fParams[I] as TObject));
  Result := nil;
end;

function TMVCUniDACCommand.ParamCount: Integer;
begin
  Result := Length(fParams);
end;

function TMVCUniDACCommand.Param(const aIndex: Integer): IMVCARParam;
begin
  Result := fParams[aIndex];
end;

function TMVCUniDACCommand.FindParam(const aName: string): IMVCARParam;
begin
  Result := FindHolder(aName);
end;

function TMVCUniDACCommand.NativeParams: TObject;
begin
  Result := fQuery.Params;
end;

procedure TMVCUniDACCommand.CopyParamsToQuery;
var
  I: Integer;
  lHolder: TMVCUniDACParam;
begin
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    lHolder := FindHolder(fQuery.Params[I].Name);
    if (lHolder = nil) and (fQuery.Params[I].ParamType = ptOutput) then
      Continue; // a RETURNING parameter of UniDAC
    if lHolder = nil then
      raise EMVCActiveRecord.CreateFmt('UniDAC: parameter "%s" has no value', [fQuery.Params[I].Name]);
    lHolder.ApplyTo(fQuery.Params[I]);
  end;
end;

procedure TMVCUniDACCommand.CopyOutputParamsBack;
var
  I: Integer;
  lHolder: TMVCUniDACParam;
begin
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if fQuery.Params[I].ParamType in [ptOutput, ptInputOutput] then
    begin
      lHolder := FindHolder(fQuery.Params[I].Name);
      if lHolder <> nil then
        lHolder.fValue := fQuery.Params[I].Value;
    end;
  end;
end;

procedure TMVCUniDACCommand.PrepareRun;
begin
  // InterBase/Firebird: the queries share the default transaction and commit after each statement
  // unless told otherwise, also inside an explicit transaction (TMVCTransactionContext would not roll back)
  if fInterBase then
    fQuery.SpecificOptions.Values['AutoCommit'] := BoolToStr(not fQuery.Connection.InTransaction, True);
  CopyParamsToQuery;
end;

procedure TMVCUniDACCommand.Execute;
begin
  PrepareRun;
  fQuery.Execute;
  CopyOutputParamsBack;
end;

function TMVCUniDACCommand.HasReturningParams: Boolean;
var
  I: Integer;
begin
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if (fQuery.Params[I].ParamType = ptOutput) and (FindHolder(fQuery.Params[I].Name) = nil) then
      Exit(True);
  end;
  Result := False;
end;

function TMVCUniDACCommand.OpenReturning: TDataSet;
var
  I: Integer;
  lName: string;
begin
  // InterBase/Firebird: UniDAC returns RETURNING columns as RET_<column> output parameters, not as
  // a result set; ActiveRecord reads them from a dataset, so they become a one-row table
  fQuery.Execute;
  fReturned := TVirtualTable.Create(nil);
  fOwnsReturned := True;
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if (fQuery.Params[I].ParamType <> ptOutput) or (FindHolder(fQuery.Params[I].Name) <> nil) then
      Continue;
    lName := fQuery.Params[I].Name;
    if lName.StartsWith('RET_', True) then
      lName := lName.Substring(4);
    with fReturned.FieldDefs.AddFieldDef do
    begin
      Name := lName;
      DataType := fQuery.Params[I].DataType;
      if DataType in [ftString, ftWideString, ftFixedChar, ftFixedWideChar] then
        Size := 8000;
    end;
  end;
  fReturned.Open;
  fReturned.Append;
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if (fQuery.Params[I].ParamType <> ptOutput) or (FindHolder(fQuery.Params[I].Name) <> nil) then
      Continue;
    lName := fQuery.Params[I].Name;
    if lName.StartsWith('RET_', True) then
      lName := lName.Substring(4);
    fReturned.FieldByName(lName).Value := fQuery.Params[I].Value;
  end;
  fReturned.Post;
  fReturned.First;
  Result := fReturned;
end;

function TMVCUniDACCommand.Open: TDataSet;
begin
  PrepareRun;
  if HasReturningParams then
    Exit(OpenReturning);
  fQuery.Open;
  Result := fQuery;
end;

function TMVCUniDACCommand.DetachDataSet: TDataSet;
begin
  if fReturned <> nil then
  begin
    fOwnsReturned := False;
    Exit(fReturned);
  end;
  fOwnsQuery := False;
  Result := fQuery;
end;

function TMVCUniDACCommand.RowsAffected: Int64;
begin
  Result := fQuery.RowsAffected;
  if (Result < 0) and fQuery.Active then
    Result := fQuery.RecordCount; // DML with RETURNING: bidirectional, fully fetched at Open
end;

procedure TMVCUniDACCommand.OpenWithValues(const aValues: array of Variant; const aTypes: array of TFieldType);
var
  I: Integer;
begin
  if Length(aValues) > Length(fParams) then
    raise EMVCActiveRecord.CreateFmt('UniDAC: %d values for %d parameters', [Length(aValues), Length(fParams)]);
  for I := 0 to Length(aValues) - 1 do
  begin
    if I < Length(aTypes) then
      fParams[I].DataType := aTypes[I];
    SetARParamValue(fParams[I], aValues[I]);
  end;
  Open;
end;

{ TMVCUniDACConnection }

constructor TMVCUniDACConnection.Create(const aConnection: TUniConnection);
begin
  inherited Create;
  fConnection := aConnection;
  // the configuration is the user's: only a warning where ActiveRecord cannot work without an option, once
  // per process (a connection is wrapped on every request)
  if (not gWarnedEnableMemos) and SameText(aConnection.ProviderName, 'InterBase') and
    not SameText(aConnection.SpecificOptions.Values['EnableMemos'], 'True') then
  begin
    gWarnedEnableMemos := True;
    LogW('ActiveRecord on UniDAC/InterBase: without SpecificOptions EnableMemos=True text blobs are read ' +
      'as binary and do not load into string properties');
  end;
  if (not gWarnedUseUnicode) and SameText(aConnection.ProviderName, 'Oracle') and
    not SameText(aConnection.SpecificOptions.Values['UseUnicode'], 'True') then
  begin
    gWarnedUseUnicode := True;
    LogW('ActiveRecord on UniDAC/Oracle: without UseUnicode=True an INSERT with a CLOB column fails with ORA-24816');
  end;
end;

function TMVCUniDACConnection.CreateCommand(const aSQL: string;
  const aOptions: TMVCARCommandOptions): IMVCActiveRecordCommand;
begin
  // coDirectExecute is FireDAC's ResourceOptions.DirectExecute: nothing on TUniQuery changes for it
  Result := TMVCUniDACCommand.Create(fConnection, aSQL, aOptions);
end;

function TMVCUniDACConnection.IsFirebird: Boolean;
begin
  // the InterBase provider serves both; the version string the server sent at connect names Firebird
  // ('WI-V3.0.14.33856 Firebird 3.0'): no query
  Result := ContainsText(fConnection.ServerVersionFull, 'Firebird');
end;

function TMVCUniDACConnection.GetBackEnd: string;
var
  lProvider: string;
begin
  if not fBackEnd.IsEmpty then
    Exit(fBackEnd);
  if not fConnection.Connected then
    fConnection.Connected := True;
  lProvider := fConnection.ProviderName;
  if SameText(lProvider, 'PostgreSQL') then
    fBackEnd := TMVCActiveRecordBackEnd.PostgreSQL
  else if SameText(lProvider, 'MySQL') then
    fBackEnd := TMVCActiveRecordBackEnd.MySQL // MariaDB too, as on FireDAC
  else if SameText(lProvider, 'SQL Server') then
    fBackEnd := TMVCActiveRecordBackEnd.MSSql
  else if SameText(lProvider, 'Oracle') then
    fBackEnd := TMVCActiveRecordBackEnd.Oracle
  else if SameText(lProvider, 'SQLite') then
    fBackEnd := TMVCActiveRecordBackEnd.SQLite
  else if SameText(lProvider, 'InterBase') then
  begin
    if IsFirebird then
      fBackEnd := TMVCActiveRecordBackEnd.FirebirdSQL
    else
      fBackEnd := TMVCActiveRecordBackEnd.Interbase;
  end
  else
    raise EMVCActiveRecord.CreateFmt('Unsupported UniDAC provider "%s"', [lProvider]);
  Result := fBackEnd;
end;

procedure TMVCUniDACConnection.StartTransaction;
begin
  // InterBase/Firebird: a read leaves the implicit default transaction open, and StartTransaction
  // then fails with "Can't perform operation on active transaction"
  if SameText(fConnection.ProviderName, 'InterBase') and (not fConnection.InTransaction) and
    fConnection.DefaultTransaction.Active then
    fConnection.DefaultTransaction.Commit;
  fConnection.StartTransaction;
end;

procedure TMVCUniDACConnection.Commit;
begin
  fConnection.Commit;
end;

procedure TMVCUniDACConnection.Rollback;
begin
  fConnection.Rollback;
end;

function TMVCUniDACConnection.InTransaction: Boolean;
begin
  Result := fConnection.InTransaction;
end;

function TMVCUniDACConnection.ConnectionObject: TCustomConnection;
begin
  Result := fConnection;
end;

initialization

RegisterARConnectionAdapter(TUniConnection, UniDACAdapter);

finalization

UnregisterARConnectionAdapter(TUniConnection);

end.
