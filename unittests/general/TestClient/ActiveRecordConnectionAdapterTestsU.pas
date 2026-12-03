unit ActiveRecordConnectionAdapterTestsU;

// The FireDAC implementation of IMVCActiveRecordConnection / IMVCActiveRecordCommand
// must behave exactly as the code it replaces (TMVCActiveRecord.CreateQuery & co.).

interface

uses
  DUnitX.TestFramework,
  System.Classes,
  Data.DB,
  FireDAC.Comp.Client,
  MVCFramework.ActiveRecord,
  MVCFramework.Repository;

type
  [MVCTable('t')]
  TAdapterTestEntity = class(TMVCActiveRecord)
  private
    [MVCTableField('id', [foPrimaryKey])]
    fID: Integer;
    [MVCTableField('descr')]
    fDescr: string;
  public
    property ID: Integer read fID write fID;
    property Descr: string read fDescr write fDescr;
  end;

  // 3.4 code: an entity bound to a connection by its own constructor
  [MVCTable('t')]
  TAdapterTestBoundEntity = class(TAdapterTestEntity)
  private
    fRuns: Integer;
  public
    class var BoundTo: TFDConnection;
    constructor Create; override;
    property Runs: Integer read fRuns;
  end;

  // 3.4 code: an entity with default values
  [MVCTable('t')]
  TAdapterTestDefaultsEntity = class(TAdapterTestEntity)
  public
    constructor Create; override;
  end;

  [MVCTable('g')]
  TAdapterTestGuidEntity = class(TMVCActiveRecord)
  private
    [MVCTableField('id', [foPrimaryKey])]
    fID: Integer;
    [MVCTableField('gid')]
    fGID: TGUID;
  public
    property ID: Integer read fID write fID;
    property GID: TGUID read fGID write fGID;
  end;

  // GetConnection is protected
  TAdapterTestRepository = class(TMVCRepositoryWithConnection<TAdapterTestEntity>)
  public
    function Connection: TFDConnection;
  end;

  // The library-neutral API (adapter by class, TCustomConnection twins, ExecSQL, connection
  // definitions) on FireDAC: the FireDAC overloads must behave as before, nil included.
  [TestFixture]
  TTestARNeutralConnectionAPI = class
  private
    fConnection: TFDConnection; // the default connection, one row
    fOther: TFDConnection; // not registered, two rows
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;
    [Test]
    procedure TestAdapterByClass;
    [Test]
    procedure TestAdapterOfTheMostDerivedClass;
    [Test]
    procedure TestMissingAdapterNamesTheUnit;
    [Test]
    procedure TestFireDACOverloadsNilIsTheCurrentConnection;
    [Test]
    procedure TestFireDACOverloadsExplicitConnection;
    [Test]
    procedure TestCustomConnectionTwins;
    [Test]
    procedure TestExecSQL;
    [Test]
    procedure TestCurrentARConnection;
    [Test]
    procedure TestConnectionDefRegistry;
    [Test]
    procedure TestRepositoryWithConnection;
    [Test]
    procedure TestRepositoryOperationsUseTheCurrentConnection;
    [Test]
    procedure TestEntityConstructorCallingInheritedCreateWithConnection;
    [Test]
    procedure TestNullTextColumnIntoAGuidField;
  end;

  [TestFixture]
  TTestFireDACConnectionAdapter = class
  private
    fConnection: TFDConnection;
  public
    [Setup]
    procedure Setup;
    [Teardown]
    procedure Teardown;
    [Test]
    procedure TestFireDACAdapterBackEnd;
    [Test]
    procedure TestFireDACAdapterAsFireDAC;
    [Test]
    procedure TestFireDACCommandExecuteAndRowsAffected;
    [Test]
    procedure TestFireDACCommandDetachDataSet;
    [Test]
    procedure TestFireDACCommandOptions;
    [Test]
    procedure TestFireDACStartTransactionKeepsIsolation;
  end;

implementation

uses
  System.SysUtils,
  System.Generics.Collections,
  FireDAC.Stan.Intf,
  FireDAC.Stan.Option,
  FireDAC.Stan.Def,
  FireDAC.Stan.Async,
  FireDAC.DApt,
  FireDAC.Phys.SQLite,
  FireDAC.Stan.Param,
  MVCFramework.SQLGenerators.Sqlite,
  MVCFramework.ActiveRecord.Connection;

type
  // a connection of a library whose adapter unit is not linked: same class name as UniDAC's
  TUniConnection = class(TCustomConnection)
  end;

  TConnectionWithoutAdapter = class(TCustomConnection)
  end;

  TDerivedFDConnection = class(TFDConnection)
  end;

function NewMemoryDB(const aRows: Integer): TFDConnection;
var
  I: Integer;
begin
  Result := TFDConnection.Create(nil);
  Result.DriverName := 'SQLite';
  Result.Params.Values['Database'] := ':memory:';
  Result.LoginPrompt := False;
  Result.Open;
  Result.ExecSQL('CREATE TABLE t (id INTEGER PRIMARY KEY, descr TEXT)');
  for I := 1 to aRows do
    Result.ExecSQL('INSERT INTO t (id, descr) VALUES (' + I.ToString + ', ''row'')');
end;

function RaisedMessage(const aProc: TProc; const aClass: ExceptClass): string;
begin
  Result := '';
  try
    aProc();
  except
    on E: Exception do
    begin
      Assert.InheritsFrom(E.ClassType, aClass, E.ClassName + ': ' + E.Message);
      Exit(E.Message);
    end;
  end;
  Assert.Fail('no exception raised');
end;

function ListCount(const aList: TMVCActiveRecordList): Integer;
begin
  try
    Result := Integer(aList.Count);
  finally
    aList.Free;
  end;
end;

{ TAdapterTestBoundEntity }

constructor TAdapterTestBoundEntity.Create;
begin
  Inc(fRuns);
  if fRuns > 1 then
    raise Exception.Create('Create(Connection) called the entity constructor back');
  inherited Create(BoundTo);
end;

{ TAdapterTestDefaultsEntity }

constructor TAdapterTestDefaultsEntity.Create;
begin
  inherited Create;
  Descr := 'default';
end;

{ TAdapterTestRepository }

function TAdapterTestRepository.Connection: TFDConnection;
begin
  Result := GetConnection;
end;

{ TTestARNeutralConnectionAPI }

procedure TTestARNeutralConnectionAPI.Setup;
begin
  fConnection := NewMemoryDB(1);
  fOther := NewMemoryDB(2);
  ActiveRecordConnectionsRegistry.AddDefaultConnection(fConnection);
end;

procedure TTestARNeutralConnectionAPI.Teardown;
begin
  ActiveRecordConnectionsRegistry.RemoveDefaultConnection(False);
  fOther.Free;
  fConnection.Free;
end;

procedure TTestARNeutralConnectionAPI.TestAdapterByClass;
var
  lConn: IMVCActiveRecordConnection;
begin
  lConn := MVCActiveRecordConnection(fConnection);
  Assert.IsTrue(AsFireDACConnection(lConn) = fConnection);
  Assert.IsTrue(lConn.ConnectionObject = fConnection);
  Assert.AreEqual(TMVCActiveRecordBackEnd.SQLite, lConn.GetBackEnd);
  Assert.AreEqual(TMVCActiveRecordBackEnd.SQLite, GetBackEndByConnection(fConnection));
  Assert.AreEqual(TMVCActiveRecordBackEnd.SQLite, GetBackEndByConnection(TCustomConnection(fOther)));
end;

procedure TTestARNeutralConnectionAPI.TestAdapterOfTheMostDerivedClass;
var
  lDerived: TDerivedFDConnection;
  lCalls: Integer;
begin
  lDerived := TDerivedFDConnection.Create(nil);
  try
    Assert.IsTrue(AsFireDACConnection(MVCActiveRecordConnection(lDerived)) = lDerived, 'a subclass gets the adapter of TFDConnection');
    lCalls := 0;
    RegisterARConnectionAdapter(TDerivedFDConnection,
      function(const aConnection: TCustomConnection): IMVCActiveRecordConnection
      begin
        Inc(lCalls);
        Result := MVCFireDACConnection(aConnection as TFDConnection);
      end);
    try
      MVCActiveRecordConnection(lDerived);
      Assert.AreEqual(1, lCalls, 'the adapter of the most derived class wins');
      MVCActiveRecordConnection(fConnection);
      Assert.AreEqual(1, lCalls, 'not used for the base class');
    finally
      UnregisterARConnectionAdapter(TDerivedFDConnection);
    end;
  finally
    lDerived.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestMissingAdapterNamesTheUnit;
var
  lUni: TCustomConnection;
  lOther: TCustomConnection;
  lMessage: string;
begin
  lUni := TUniConnection.Create(nil);
  lOther := TConnectionWithoutAdapter.Create(nil);
  try
    lMessage := RaisedMessage(
      procedure
      begin
        MVCActiveRecordConnection(lUni);
      end, EMVCActiveRecordAdapter);
    Assert.Contains(lMessage, 'MVCFramework.ActiveRecord.UniDAC');
    lMessage := RaisedMessage(
      procedure
      begin
        TAdapterTestEntity.Create(lUni).Free;
      end, EMVCActiveRecordAdapter);
    Assert.Contains(lMessage, 'MVCFramework.ActiveRecord.UniDAC', 'the twins say it too');
    lMessage := RaisedMessage(
      procedure
      begin
        MVCActiveRecordConnection(lOther);
      end, EMVCActiveRecordAdapter);
    Assert.Contains(lMessage, 'RegisterARConnectionAdapter');
    RaisedMessage(
      procedure
      begin
        MVCActiveRecordConnection(nil);
      end, EMVCActiveRecordAdapter);
  finally
    lOther.Free;
    lUni.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestFireDACOverloadsNilIsTheCurrentConnection;
var
  lEntity: TAdapterTestEntity;
  lList: TMVCActiveRecordList;
begin
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], nil)));
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Where(TAdapterTestEntity, '', [], nil)));
  lList := TMVCActiveRecordList.Create;
  try
    Assert.AreEqual(UInt32(1), TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], nil, lList));
    Assert.AreEqual(UInt32(2), TMVCActiveRecord.Where(TAdapterTestEntity, '', [], nil, lList));
  finally
    lList.Free;
  end;
  lEntity := TAdapterTestEntity.Create(nil);
  try
    Assert.IsTrue(AsFireDACConnection(lEntity.GetARConnection) = fConnection, 'nil: the current connection');
    Assert.IsTrue(lEntity.GetConnection = fConnection);
  finally
    lEntity.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestFireDACOverloadsExplicitConnection;
var
  lEntity: TAdapterTestEntity;
  lList: TMVCActiveRecordList;
begin
  Assert.AreEqual(2, ListCount(TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], fOther)));
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Where(TAdapterTestEntity, ' WHERE id = ?', [2], fOther)));
  lList := TMVCActiveRecordList.Create;
  try
    Assert.AreEqual(UInt32(2), TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], fOther, lList));
    Assert.AreEqual(UInt32(4), TMVCActiveRecord.Where(TAdapterTestEntity, '', [], fOther, lList));
  finally
    lList.Free;
  end;
  lEntity := TAdapterTestEntity.Create(fOther);
  try
    Assert.IsTrue(AsFireDACConnection(lEntity.GetARConnection) = fOther);
    Assert.IsTrue(lEntity.LoadByPK(2), 'the row exists only on the explicit connection');
  finally
    lEntity.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestCustomConnectionTwins;
var
  lConn: TCustomConnection;
  lEntity: TAdapterTestEntity;
  lList: TMVCActiveRecordList;
begin
  lConn := fOther;
  Assert.AreEqual(2, ListCount(TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], lConn)));
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Where(TAdapterTestEntity, ' WHERE id = ?', [2], lConn)));
  lList := TMVCActiveRecordList.Create;
  try
    Assert.AreEqual(UInt32(2), TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], lConn, lList));
    Assert.AreEqual(UInt32(4), TMVCActiveRecord.Where(TAdapterTestEntity, '', [], lConn, lList));
  finally
    lList.Free;
  end;
  lEntity := TAdapterTestEntity.Create(lConn);
  try
    Assert.IsTrue(AsFireDACConnection(lEntity.GetARConnection) = fOther);
    Assert.IsTrue(lEntity.LoadByPK(2));
  finally
    lEntity.Free;
  end;
  lConn := nil;
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Select(TAdapterTestEntity, 'SELECT id, descr FROM t', [], lConn)),
    'nil: the current connection');
  Assert.AreEqual(1, ListCount(TMVCActiveRecord.Where(TAdapterTestEntity, '', [], lConn)));
  lEntity := TAdapterTestEntity.Create(lConn);
  try
    Assert.IsTrue(AsFireDACConnection(lEntity.GetARConnection) = fConnection);
  finally
    lEntity.Free;
  end;
  // the registry twins: a TFDConnection typed as TCustomConnection takes the same path
  fOther.TxOptions.Isolation := xiSnapshot;
  ActiveRecordConnectionsRegistry.AddConnection('other', TCustomConnection(fOther));
  try
    Assert.IsTrue(ActiveRecordConnectionsRegistry.GetByName('other') = fOther, 'still a FireDAC connection');
    Assert.IsTrue(fOther.TxOptions.Isolation = xiReadCommitted, 'as AddConnection(TFDConnection) does');
  finally
    ActiveRecordConnectionsRegistry.RemoveConnection('other');
    ActiveRecordConnectionsRegistry.SetDefault; // RemoveConnection clears the current connection
  end;
  Assert.IsTrue(fOther.Connected, 'borrowed: not freed');
end;

procedure TTestARNeutralConnectionAPI.TestExecSQL;
begin
  Assert.AreEqual(Int64(1), TMVCActiveRecord.ExecSQL('INSERT INTO t (id, descr) VALUES (?, ?)', [10, 'ten']));
  Assert.AreEqual(Int64(1), TMVCActiveRecord.ExecSQL('INSERT INTO t (id, descr) VALUES (:id, :descr)', [11, 'eleven']));
  Assert.AreEqual(Int64(3), TMVCActiveRecord.ExecSQL('UPDATE t SET descr = ''all'''));
  Assert.AreEqual(Int64(0), TMVCActiveRecord.ExecSQL('DELETE FROM t WHERE id = ?', [999]));
  Assert.AreEqual(Integer(3), Integer(fConnection.ExecSQLScalar('SELECT count(*) FROM t WHERE descr = ''all''')),
    'on the current connection');
  Assert.AreEqual(Integer(0), Integer(fOther.ExecSQLScalar('SELECT count(*) FROM t WHERE descr = ''all''')));
  Assert.WillRaise(
    procedure
    begin
      TMVCActiveRecord.ExecSQL('DELETE FROM t WHERE id = ?', [1, 2]);
    end, EMVCActiveRecord);
end;

procedure TTestARNeutralConnectionAPI.TestCurrentARConnection;
begin
  Assert.IsTrue(AsFireDACConnection(TMVCActiveRecord.CurrentARConnection) = fConnection);
  Assert.IsTrue(TMVCActiveRecord.CurrentARConnection.ConnectionObject = TMVCActiveRecord.CurrentConnection);
end;

procedure TTestARNeutralConnectionAPI.TestConnectionDefRegistry;
const
  DEF_NAME = 'dmvc_adapter_test_def';
var
  lParams: TStringList;
  lConn: TCustomConnection;
  lCalls: Integer;
begin
  lParams := TStringList.Create;
  try
    lParams.Add('Database=:memory:');
    FDManager.AddConnectionDef(DEF_NAME, 'SQLite', lParams);
  finally
    lParams.Free;
  end;
  try
    // no definition of another library: the name is a FireDAC connection definition, as in 3.4
    Assert.IsFalse(IsARConnectionDef(DEF_NAME));
    ActiveRecordConnectionsRegistry.AddConnection('fromdef', DEF_NAME);
    try
      Assert.AreEqual(DEF_NAME, ActiveRecordConnectionsRegistry.GetByName('fromdef').ConnectionDefName);
    finally
      ActiveRecordConnectionsRegistry.RemoveConnection('fromdef');
      ActiveRecordConnectionsRegistry.SetDefault;
    end;
    // a definition of another library wins over the FireDAC one with the same name
    lCalls := 0;
    RegisterARConnectionDef(UpperCase(DEF_NAME), 'test',
      function: TCustomConnection
      begin
        Inc(lCalls);
        Result := NewMemoryDB(3);
      end);
    try
      Assert.IsTrue(IsARConnectionDef(DEF_NAME), 'names are case-insensitive');
      lConn := ActiveRecordConnectionsRegistry.CreateConnection(DEF_NAME);
      try
        Assert.AreEqual(1, lCalls);
        Assert.AreEqual(3, Integer(TFDConnection(lConn).ExecSQLScalar('select count(*) from t')), 'the factory built it');
      finally
        lConn.Free;
      end;
      Assert.Contains(RaisedMessage(
        procedure
        begin
          RegisterARConnectionDef(DEF_NAME, 'other', nil);
        end, EMVCActiveRecordAdapter), '(test)', 'names the library that holds it');
    finally
      UnregisterARConnectionDef(DEF_NAME);
    end;
    lConn := ActiveRecordConnectionsRegistry.CreateConnection(DEF_NAME);
    try
      Assert.AreEqual(DEF_NAME, TFDConnection(lConn).ConnectionDefName, 'back to FireDAC');
    finally
      lConn.Free;
    end;
    RaisedMessage(
      procedure
      begin
        RegisterARConnectionDef(' ', 'test', nil);
      end, EMVCActiveRecordAdapter);
    RaisedMessage(
      procedure
      begin
        CreateARConnectionFromDef('no_such_def');
      end, EMVCActiveRecordAdapter);
  finally
    FDManager.DeleteConnectionDef(DEF_NAME);
  end;
end;

procedure TTestARNeutralConnectionAPI.TestRepositoryOperationsUseTheCurrentConnection;
var
  lConn: TFDConnection;
  lRepo: TAdapterTestRepository;
  lEntity: TAdapterTestEntity;
begin
  // as in 3.4: the repository's connection is what GetConnection returns, operations use the current one
  lRepo := TAdapterTestRepository.Create(fOther);
  try
    Assert.AreEqual(Int64(1), lRepo.Count);
    lEntity := TAdapterTestEntity.Create;
    try
      lEntity.ID := 10;
      fConnection.StartTransaction;
      lRepo.Insert(lEntity);
      fConnection.Rollback;
    finally
      lEntity.Free;
    end;
    Assert.AreEqual(1, Integer(fConnection.ExecSQLScalar('select count(*) from t')), 'part of the current transaction');
    Assert.AreEqual(2, Integer(fOther.ExecSQLScalar('select count(*) from t')), 'never written');
  finally
    lRepo.Free;
  end;
  // an entity loaded by a repository outlives the connection the repository owns
  lConn := NewMemoryDB(1);
  lRepo := TAdapterTestRepository.Create(lConn, True);
  try
    lEntity := lRepo.GetByPK(1);
  finally
    lRepo.Free;
  end;
  try
    lEntity.Descr := 'changed';
    lEntity.Update;
  finally
    lEntity.Free;
  end;
  Assert.AreEqual('changed', string(fConnection.ExecSQLScalar('select descr from t where id = 1')));
end;

procedure TTestARNeutralConnectionAPI.TestEntityConstructorCallingInheritedCreateWithConnection;
var
  lEntity: TAdapterTestBoundEntity;
  lDefaults: TAdapterTestDefaultsEntity;
begin
  // a 3.4 entity bound to a connection by its own constructor (Create(Connection) must not call it back)
  TAdapterTestBoundEntity.BoundTo := fOther;
  lEntity := TAdapterTestBoundEntity.Create;
  try
    Assert.AreEqual(1, lEntity.Runs);
    Assert.IsTrue(lEntity.LoadByPK(2), 'bound to its connection');
  finally
    lEntity.Free;
  end;
  // as in 3.4: Create(Connection) does not run the parameterless constructor of the entity
  lDefaults := TAdapterTestDefaultsEntity.Create(fConnection);
  try
    Assert.AreEqual('', lDefaults.Descr);
  finally
    lDefaults.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestNullTextColumnIntoAGuidField;
var
  lEntity: TAdapterTestGuidEntity;
begin
  fConnection.ExecSQL('CREATE TABLE g (id INTEGER PRIMARY KEY, gid TEXT)');
  fConnection.ExecSQL('INSERT INTO g (id, gid) VALUES (1, NULL), (2, ''''), (3, ''{8F0E5F4E-6B3A-4C2D-9E1F-0A1B2C3D4E5F}'')');
  lEntity := TMVCActiveRecord.GetByPK<TAdapterTestGuidEntity>(1);
  try
    Assert.IsTrue(lEntity.GID.IsEmpty, 'NULL is the empty GUID');
  finally
    lEntity.Free;
  end;
  lEntity := TMVCActiveRecord.GetByPK<TAdapterTestGuidEntity>(2);
  try
    Assert.IsTrue(lEntity.GID.IsEmpty, 'an empty string is the empty GUID');
  finally
    lEntity.Free;
  end;
  lEntity := TMVCActiveRecord.GetByPK<TAdapterTestGuidEntity>(3);
  try
    Assert.AreEqual('{8F0E5F4E-6B3A-4C2D-9E1F-0A1B2C3D4E5F}', lEntity.GID.ToString);
  finally
    lEntity.Free;
  end;
end;

procedure TTestARNeutralConnectionAPI.TestRepositoryWithConnection;
var
  lRepo: TAdapterTestRepository;
begin
  lRepo := TAdapterTestRepository.Create(fOther);
  try
    Assert.IsTrue(lRepo.Connection = fOther);
  finally
    lRepo.Free;
  end;
  lRepo := TAdapterTestRepository.Create(nil);
  try
    Assert.IsNull(lRepo.Connection);
  finally
    lRepo.Free;
  end;
  lRepo := TAdapterTestRepository.Create(TCustomConnection(fOther));
  try
    Assert.IsTrue(lRepo.Connection = fOther, 'the twin, with a FireDAC connection');
  finally
    lRepo.Free;
  end;
  Assert.IsTrue(fOther.Connected, 'not owned: not freed');
end;

procedure TTestFireDACConnectionAdapter.Setup;
begin
  fConnection := TFDConnection.Create(nil);
  fConnection.DriverName := 'SQLite';
  fConnection.Params.Values['Database'] := ':memory:';
  fConnection.LoginPrompt := False;
  fConnection.Open;
  fConnection.ExecSQL('CREATE TABLE t (id INTEGER PRIMARY KEY, descr TEXT)');
end;

procedure TTestFireDACConnectionAdapter.Teardown;
begin
  fConnection.Free;
end;

procedure TTestFireDACConnectionAdapter.TestFireDACAdapterBackEnd;
begin
  Assert.AreEqual(TMVCActiveRecordBackEnd.SQLite, MVCFireDACConnection(fConnection).GetBackEnd);
end;

procedure TTestFireDACConnectionAdapter.TestFireDACAdapterAsFireDAC;
var
  lConn: IMVCActiveRecordConnection;
begin
  lConn := MVCFireDACConnection(fConnection);
  Assert.IsTrue(AsFireDACConnection(lConn) = fConnection);
  Assert.IsTrue(lConn.ConnectionObject = fConnection);
  lConn := nil;
  Assert.IsTrue(fConnection.Connected, 'the adapter must not own nor close the connection');
end;

procedure TTestFireDACConnectionAdapter.TestFireDACCommandExecuteAndRowsAffected;
var
  lCmd: IMVCActiveRecordCommand;
begin
  lCmd := MVCFireDACConnection(fConnection).CreateCommand('INSERT INTO t (id, descr) VALUES (:id, :descr)', []);
  lCmd.FindParam('id').AsInteger := 1;
  lCmd.FindParam('descr').AsString := 'one';
  lCmd.Execute;
  Assert.AreEqual(Int64(1), lCmd.RowsAffected);
  lCmd := MVCFireDACConnection(fConnection).CreateCommand('UPDATE t SET descr = :descr', []);
  lCmd.FindParam('descr').AsString := 'changed';
  lCmd.Execute;
  Assert.AreEqual(Int64(1), lCmd.RowsAffected);
end;

procedure TTestFireDACConnectionAdapter.TestFireDACCommandDetachDataSet;
var
  lCmd: IMVCActiveRecordCommand;
  lDS: TDataSet;
begin
  fConnection.ExecSQL('INSERT INTO t (id, descr) VALUES (1, ''one''), (2, ''two'')');
  lCmd := MVCFireDACConnection(fConnection).CreateCommand('SELECT id, descr FROM t ORDER BY id', []);
  lCmd.Open;
  lDS := lCmd.DetachDataSet;
  lCmd := nil; // releasing the command must not free the detached dataset
  try
    Assert.IsTrue(lDS is TFDQuery, 'on FireDAC the dataset is a TFDQuery, as before');
    Assert.AreEqual(1, lDS.FieldByName('id').AsInteger);
    lDS.Next;
    Assert.AreEqual('two', lDS.FieldByName('descr').AsString);
  finally
    lDS.Free;
  end;
end;

procedure TTestFireDACConnectionAdapter.TestFireDACCommandOptions;
var
  lCmd: IMVCActiveRecordCommand;
  lQry: TFDQuery;
begin
  lCmd := MVCFireDACConnection(fConnection).CreateCommand('SELECT id FROM t', [coUnidirectional]);
  lQry := lCmd.Open as TFDQuery;
  Assert.IsTrue(lQry.FetchOptions.Mode = fmOnDemand);
  Assert.IsTrue(lQry.FetchOptions.Unidirectional);
  Assert.IsTrue(lQry.UpdateOptions.ReadOnly);
  Assert.IsFalse(lQry.UpdateOptions.RequestLive);
  Assert.IsFalse(lQry.ResourceOptions.DirectExecute);

  lCmd := MVCFireDACConnection(fConnection).CreateCommand('SELECT id FROM t', [coDirectExecute]);
  lQry := lCmd.Open as TFDQuery;
  Assert.IsTrue(lQry.FetchOptions.Mode = fmAll);
  Assert.IsFalse(lQry.FetchOptions.Unidirectional);
  Assert.IsTrue(lQry.ResourceOptions.DirectExecute);
end;

procedure TTestFireDACConnectionAdapter.TestFireDACStartTransactionKeepsIsolation;
var
  lConn: IMVCActiveRecordConnection;
begin
  fConnection.TxOptions.Isolation := xiSnapshot;
  lConn := MVCFireDACConnection(fConnection);
  lConn.StartTransaction;
  try
    Assert.IsTrue(lConn.InTransaction);
    Assert.IsTrue(fConnection.TxOptions.Isolation = xiSnapshot, 'StartTransaction must not change the isolation');
  finally
    lConn.Rollback;
  end;
  Assert.IsFalse(lConn.InTransaction);
end;

initialization

TDUnitX.RegisterTestFixture(TTestFireDACConnectionAdapter);
TDUnitX.RegisterTestFixture(TTestARNeutralConnectionAPI);

end.
