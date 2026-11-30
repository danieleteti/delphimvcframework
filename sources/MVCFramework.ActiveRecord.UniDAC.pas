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
// TMVCActiveRecord on a Devart UniDAC connection (package dmvcframeworkUniDAC).
//
// Switching from FireDAC: add this unit and the UniDAC provider units of your databases
// (PostgreSQLUniProvider, ...) to the uses clause, then at startup
//
//   ActiveRecordConnectionsRegistry.UseDataAccessLibrary('unidac');
//
// and AddConnection(name, defname), AddDefaultConnection(defname) and ActiveRecordHTTPFilter build
// TUniConnection objects from the same FireDAC connection definitions (FDConnectionDefs.ini).
// A TUniConnection also goes wherever a TCustomConnection is accepted: TMyEntity.Create(lConn),
// AddDefaultConnection(lConn, True), Select(..., lConn), TMVCRepositoryWithConnection<T>.Create(lConn).
//
// ActiveRecord binds parameters into TFDParams on every library; the command copies
// them onto TUniQuery.Params by name before executing, and output parameters back.
// Fetching: always FetchAll and never UniDirectional, because a unidirectional cursor
// opens extra sessions on SQL Server (without MARS) and a hidden connection on
// PostgreSQL outside a transaction: the streaming overloads fetch all on UniDAC.

unit MVCFramework.ActiveRecord.UniDAC;

interface

uses
  System.Classes,
  Uni,
  MVCFramework.ActiveRecord.Connection;

function MVCUniDACConnection(const aConnection: TUniConnection): IMVCActiveRecordConnection;
procedure AddUniDACConnection(const aName: string; const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership = aoBorrowed);
procedure AddDefaultUniDACConnection(const aConnection: TUniConnection;
  const aOwnership: TMVCARConnectionOwnership = aoBorrowed);
/// <summary>A new TUniConnection, owned by the caller and not connected, from the parameters of a FireDAC
/// connection definition (DriverID, Server, Port, Database, User_Name, Password, CharacterSet, Pooled,
/// ODBCAdvanced), with the provider options ActiveRecord needs. Raises EMVCActiveRecord on a DriverID that
/// has no UniDAC provider.</summary>
function UniDACConnectionFromFireDACDef(const aDefParams: TStrings): TUniConnection;

implementation

uses
  System.SysUtils,
  System.StrUtils,
  System.Variants,
  Data.DB,
  DBAccess,
  FireDAC.Stan.Param,
  FireDAC.Comp.Client,
  MVCFramework.Logger,
  MVCFramework.ActiveRecord;

type
  TMVCUniDACCommand = class(TInterfacedObject, IMVCActiveRecordCommand)
  private
    fQuery: TUniQuery;
    fOwnsQuery: Boolean;
    fParams: TFDParams;
    fReturned: TFDMemTable;
    fOwnsReturned: Boolean;
    fInterBase: Boolean;
    procedure PrepareRun;
    procedure CopyParamsToQuery;
    procedure CopyOutputParamsBack;
    function HasReturningParams: Boolean;
    function OpenReturning: TDataSet;
  public
    constructor Create(const aConnection: TUniConnection; const aSQL: string);
    destructor Destroy; override;
    function Params: TFDParams;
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
    function AsFireDAC: TFDConnection;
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

type
  TFireDACDriverMap = record
    DriverID: string;
    ProviderName: string;
    CharsetOption: string; // the SpecificOptions value CharacterSet goes to; '' = not used
    DatabaseIsServer: Boolean; // Oracle: FireDAC's Database (EZConnect host:port/service) is UniDAC's Server
    Options: string; // the SpecificOptions ActiveRecord needs
  end;

const
  FIREDAC_TO_UNIDAC: array [0 .. 7] of TFireDACDriverMap = (
    // UseUnicode: without it UniDAC converts the text to the ANSI code page and loses what is not in it
    (DriverID: 'PG'; ProviderName: 'PostgreSQL'; CharsetOption: 'Charset'; DatabaseIsServer: False;
      Options: 'UseUnicode=True'),
    (DriverID: 'FB'; ProviderName: 'InterBase'; CharsetOption: 'Charset'; DatabaseIsServer: False;
      Options: 'EnableMemos=True;UseUnicode=True'),
    (DriverID: 'FBEmbedded'; ProviderName: 'InterBase'; CharsetOption: 'Charset'; DatabaseIsServer: False;
      Options: 'EnableMemos=True;UseUnicode=True'),
    (DriverID: 'IB'; ProviderName: 'InterBase'; CharsetOption: 'Charset'; DatabaseIsServer: False;
      Options: 'EnableMemos=True;UseUnicode=True'),
    (DriverID: 'MySQL'; ProviderName: 'MySQL'; CharsetOption: 'Charset'; DatabaseIsServer: False;
      Options: 'UseUnicode=True'),
    (DriverID: 'MSSQL'; ProviderName: 'SQL Server'; CharsetOption: ''; DatabaseIsServer: False;
      Options: 'Provider=prDirect'),
    (DriverID: 'Ora'; ProviderName: 'Oracle'; CharsetOption: ''; DatabaseIsServer: True;
      Options: 'Direct=True;UseUnicode=True'),
    // FireDAC waits 10 s for a locked file and creates a missing one; lmNormal lets more connections share it
    (DriverID: 'SQLite'; ProviderName: 'SQLite'; CharsetOption: ''; DatabaseIsServer: False;
      Options: 'Direct=True;UseUnicode=True;LockingMode=lmNormal;BusyTimeout=10000;ForceCreateDatabase=True'));

function UniDACConnectionFromFireDACDef(const aDefParams: TStrings): TUniConnection;
var
  I, lIndex: Integer;
  lMap: TFireDACDriverMap;
  lList: TStringList;
begin
  lIndex := -1;
  for I := Low(FIREDAC_TO_UNIDAC) to High(FIREDAC_TO_UNIDAC) do
    if SameText(aDefParams.Values['DriverID'], FIREDAC_TO_UNIDAC[I].DriverID) then
      lIndex := I;
  if lIndex < 0 then
    raise EMVCActiveRecord.CreateFmt('UniDAC: the FireDAC DriverID "%s" has no UniDAC provider ' +
      '(supported: PG, FB, FBEmbedded, IB, MySQL, MSSQL, Ora, SQLite)', [aDefParams.Values['DriverID']]);
  lMap := FIREDAC_TO_UNIDAC[lIndex];
  Result := TUniConnection.Create(nil);
  try
    Result.LoginPrompt := False; // a login dialog in a server would hang the request
    Result.ProviderName := lMap.ProviderName;
    if lMap.DatabaseIsServer then
      Result.Server := aDefParams.Values['Database']
    else
    begin
      Result.Server := aDefParams.Values['Server'];
      Result.Database := aDefParams.Values['Database'];
    end;
    if aDefParams.Values['Port'] <> '' then
      Result.Port := StrToInt(aDefParams.Values['Port']);
    Result.Username := aDefParams.Values['User_Name'];
    Result.Password := aDefParams.Values['Password'];
    if (lMap.CharsetOption <> '') and (aDefParams.Values['CharacterSet'] <> '') then
      Result.SpecificOptions.Values[lMap.CharsetOption] := aDefParams.Values['CharacterSet'];
    lList := TStringList.Create;
    try
      lList.Delimiter := ';';
      lList.StrictDelimiter := True;
      lList.DelimitedText := lMap.Options;
      for I := 0 to lList.Count - 1 do
        Result.SpecificOptions.Values[lList.Names[I]] := lList.ValueFromIndex[I];
      // SQL Server: ODBCAdvanced=TrustServerCertificate=yes, a self-signed certificate
      lList.DelimitedText := aDefParams.Values['ODBCAdvanced'];
      if SameText(lList.Values['TrustServerCertificate'], 'yes') or
        SameText(lList.Values['TrustServerCertificate'], 'true') then
        Result.SpecificOptions.Values['TrustServerCertificate'] := 'True';
    finally
      lList.Free;
    end;
    Result.Pooling := SameText(aDefParams.Values['Pooled'], 'True');
  except
    Result.Free;
    raise;
  end;
end;

function NewUniDACConnection(const aConnectionDefName: string): TCustomConnection;
var
  lParams: TStringList;
begin
  lParams := TStringList.Create;
  try
    FDManager.GetConnectionDefParams(aConnectionDefName, lParams); // raises when the definition is missing
    Result := UniDACConnectionFromFireDACDef(lParams);
  finally
    lParams.Free;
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

{ TMVCUniDACCommand }

constructor TMVCUniDACCommand.Create(const aConnection: TUniConnection; const aSQL: string);
var
  I: Integer;
begin
  inherited Create;
  fQuery := TUniQuery.Create(nil);
  fOwnsQuery := True;
  fQuery.Connection := aConnection;
  fInterBase := SameText(aConnection.ProviderName, 'InterBase');
  fQuery.ReadOnly := True;
  fQuery.UniDirectional := False;
  fQuery.SpecificOptions.Values['FetchAll'] := 'True';
  fQuery.SQL.Text := NamePositionalParams(aSQL);
  // one scratch parameter per distinct name, in order of first appearance (FireDAC semantics)
  fParams := TFDParams.Create;
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if fQuery.Params[I].ParamType = ptOutput then
      Continue; // created by UniDAC for a RETURNING clause
    if fParams.FindParam(fQuery.Params[I].Name) = nil then
      fParams.Add.Name := fQuery.Params[I].Name;
  end;
end;

destructor TMVCUniDACCommand.Destroy;
begin
  if fOwnsReturned then
    fReturned.Free;
  fParams.Free;
  if fOwnsQuery then
    fQuery.Free;
  inherited;
end;

function TMVCUniDACCommand.Params: TFDParams;
begin
  Result := fParams;
end;

procedure TMVCUniDACCommand.CopyParamsToQuery;
var
  I: Integer;
  lUni: TDAParam;
  lFD: TFDParam;
begin
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    lUni := fQuery.Params[I];
    lFD := fParams.FindParam(lUni.Name);
    if (lFD = nil) and (lUni.ParamType = ptOutput) then
      Continue; // a RETURNING parameter of UniDAC
    if lFD = nil then
      raise EMVCActiveRecord.CreateFmt('UniDAC: parameter "%s" has no value', [lUni.Name]);
    if lFD.ParamType <> ptUnknown then
      lUni.ParamType := lFD.ParamType;
    if lFD.ParamType = ptOutput then
    begin
      lUni.DataType := lFD.DataType;
      Continue;
    end;
    if (lFD.DataType = ftUnknown) and lFD.IsNull then
      raise EMVCActiveRecord.CreateFmt('UniDAC: parameter "%s" was never bound', [lUni.Name]);
    if lFD.DataType = ftGuid then
      lUni.DataType := ftString // UniDAC providers bind a TGUID as its text, like FireDAC on a char column
    else if lFD.DataType = ftDateTime then
      lUni.DataType := ftTimeStamp // ftDateTime drops the milliseconds on some UniDAC providers
    else
      lUni.DataType := lFD.DataType;
    // no Size: UniDAC sizes the parameter from its value (a large FireDAC Size makes Oracle bind it as LONG, ORA-24816)
    if lFD.IsNull then
      lUni.Value := Null
    else if lFD.DataType in [ftBlob, ftGraphic, ftOraBlob, ftStream, ftVarBytes, ftBytes] then
      lUni.AsBlob := BytesOf(lFD.AsBlob) // FireDAC holds blobs as RawByteString
    else if lFD.DataType = ftGuid then
      lUni.AsString := lFD.AsString
    else
      lUni.Value := lFD.Value;
  end;
end;

procedure TMVCUniDACCommand.CopyOutputParamsBack;
var
  I: Integer;
  lFD: TFDParam;
begin
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if fQuery.Params[I].ParamType in [ptOutput, ptInputOutput] then
    begin
      lFD := fParams.FindParam(fQuery.Params[I].Name);
      if lFD <> nil then
        lFD.Value := fQuery.Params[I].Value;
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
    if (fQuery.Params[I].ParamType = ptOutput) and (fParams.FindParam(fQuery.Params[I].Name) = nil) then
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
  fReturned := TFDMemTable.Create(nil);
  fOwnsReturned := True;
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if (fQuery.Params[I].ParamType <> ptOutput) or (fParams.FindParam(fQuery.Params[I].Name) <> nil) then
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
  fReturned.CreateDataSet;
  fReturned.Append;
  for I := 0 to fQuery.Params.Count - 1 do
  begin
    if (fQuery.Params[I].ParamType <> ptOutput) or (fParams.FindParam(fQuery.Params[I].Name) <> nil) then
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
    Result := fQuery.RecordCount; // after Open the dataset is fully fetched
end;

procedure TMVCUniDACCommand.OpenWithValues(const aValues: array of Variant; const aTypes: array of TFieldType);
var
  I: Integer;
begin
  if Length(aValues) > fParams.Count then
    raise EMVCActiveRecord.CreateFmt('UniDAC: %d values for %d parameters', [Length(aValues), fParams.Count]);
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
  // the provider options ActiveRecord needs: without them text blobs are read as binary
  // (InterBase/Firebird), the text outside the ANSI code page is lost, and on Oracle an INSERT
  // with a CLOB column fails with ORA-24816
  if SameText(aConnection.ProviderName, 'InterBase') and
    not SameText(aConnection.SpecificOptions.Values['EnableMemos'], 'True') then
    LogW('ActiveRecord on UniDAC/InterBase: set SpecificOptions.Values[''EnableMemos''] := ''True''');
  if MatchText(aConnection.ProviderName, ['PostgreSQL', 'MySQL', 'InterBase', 'Oracle', 'SQLite']) and
    not SameText(aConnection.SpecificOptions.Values['UseUnicode'], 'True') then
    LogW('ActiveRecord on UniDAC/' + aConnection.ProviderName +
      ': set SpecificOptions.Values[''UseUnicode''] := ''True''');
end;

function TMVCUniDACConnection.CreateCommand(const aSQL: string;
  const aOptions: TMVCARCommandOptions): IMVCActiveRecordCommand;
begin
  // aOptions ignored on purpose: see the unit header
  Result := TMVCUniDACCommand.Create(fConnection, aSQL);
end;

function TMVCUniDACConnection.IsFirebird: Boolean;
begin
  // the InterBase provider serves both; only Firebird answers this
  try
    fConnection.ExecSQL('SELECT rdb$get_context(''SYSTEM'', ''ENGINE_VERSION'') FROM rdb$database', []);
    Result := True;
  except
    Result := False;
  end;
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

function TMVCUniDACConnection.AsFireDAC: TFDConnection;
begin
  Result := nil;
end;

initialization

RegisterARConnectionAdapter(TUniConnection, UniDACAdapter);
RegisterARDataAccessLibrary('unidac', NewUniDACConnection);

finalization

UnregisterARDataAccessLibrary('unidac');
UnregisterARConnectionAdapter(TUniConnection);

end.
