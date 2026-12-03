unit ConnectionConfigU;

// The database connections of the ActiveRecord samples: FireDAC connection definitions named
// CON_DEF_NAME. activerecord_showcase_unidac.dpr defines CON_DEF_NAME for UniDAC instead
// (ConnectionConfigUniDACU), and the same AddDefaultConnection(CON_DEF_NAME) opens a TUniConnection.

interface

type
  TRDBMSEngine = (PostgreSQL, Firebird, Interbase, MSSQLServer, MySQL, MariaDB, SQLite, Oracle);

const
  CON_DEF_NAME = 'MyConnX';
  {
    docker run --name mariadb --detach --env MARIADB_USER=root --env MARIADB_PASSWORD=root --env MARIADB_ROOT_PASSWORD=root -p 3306:3306 mariadb:latest
    docker run --name mysql -p 3306:3306 -e MYSQL_ROOT_PASSWORD=root -d mysql:oraclelinux9 --default-authentication-plugin=mysql_native_password
  }
  MYSQL_SERVER = 'localhost';
  MYSQL_DATABASE = 'activerecorddb';
  MYSQL_USER = 'root';
  MYSQL_PASSWORD = 'root';
  {
    docker run -e "ACCEPT_EULA=Y" -e "SA_PASSWORD=!SA_password!" -p 1433:1433 -d mcr.microsoft.com/mssql/server:2019-latest
  }
  MSSQL_SERVER = 'localhost';
  MSSQL_DATABASE = 'activerecorddb';
  MSSQL_USER = 'sa';
  MSSQL_PASSWORD = '8v0lant3';
  PG_SERVER = 'localhost';
  PG_DATABASE = 'activerecorddb';
  PG_USER = 'postgres';
  PG_PASSWORD = 'postgres';
  FB_SERVER = 'localhost';
  FB_USER = 'sysdba';
  FB_PASSWORD = 'masterkey';

type
  TDefineConnection = procedure(const aEngine: TRDBMSEngine);

var
  /// <summary>Set by a unit that defines CON_DEF_NAME with another library; nil: FireDAC.</summary>
  gDefineConnection: TDefineConnection = nil;

function FirebirdDatabase: string;
function InterbaseDatabase: string;
function SQLiteDatabase: string;

/// <summary>Registers the default ActiveRecord connection of the main thread.</summary>
procedure SetupConnection(const aEngine: TRDBMSEngine);
/// <summary>Registers the default ActiveRecord connection of the calling (worker) thread.</summary>
procedure AddDefaultConnectionForThisThread;
/// <summary>Registers a second connection to the same database under aName.</summary>
procedure AddNamedConnection(const aName: string);

// FireDAC connection definitions (CON_DEF_NAME), also used by other samples
procedure CreateFirebirdPrivateConnDef(AIsPooled: boolean);
procedure CreateInterbasePrivateConnDef(AIsPooled: boolean);
procedure CreateMySQLPrivateConnDef(AIsPooled: boolean);
procedure CreateMSSQLServerPrivateConnDef(AIsPooled: boolean);
procedure CreatePostgresqlPrivateConnDef(AIsPooled: boolean);
procedure CreateSqlitePrivateConnDef(AIsPooled: boolean);
procedure CreateOraclePrivateConnDef(AIsPooled: boolean);

implementation

uses
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  FireDAC.Comp.Client,
  FireDAC.Moni.Base,
  FireDAC.Moni.FlatFile,
  FireDAC.Stan.Intf,
  MVCFramework.ActiveRecord;

function FirebirdDatabase: string;
begin
  Result := TPath.GetFullPath(TPath.Combine('..\..', 'data\ACTIVERECORDDB.FDB'));
end;

function InterbaseDatabase: string;
begin
  Result := TPath.GetFullPath(TPath.Combine('..\..', 'data\ACTIVERECORDDB.IB'));
end;

function SQLiteDatabase: string;
begin
  Result := TPath.Combine(TPath.GetDirectoryName(ParamStr(0)), '..\..\data\activerecorddb.db');
end;

var
  gFlatFileMonitor: TFDMoniFlatFileClientLink = nil;

procedure CreateMySQLPrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + MYSQL_DATABASE);
    LParams.Add('Protocol=TCPIP');
    LParams.Add('Server=' + MYSQL_SERVER);
    LParams.Add('User_Name=' + MYSQL_USER);
    LParams.Add('Password=' + MYSQL_PASSWORD);
    LParams.Add('TinyIntFormat=Boolean'); { it's the default }
    LParams.Add('CharacterSet=utf8mb4'); // not utf8!!
    LParams.Add('MonitorBy=FlatFile');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'MySQL', LParams);
  finally
    LParams.Free;
  end;
end;

procedure CreateMSSQLServerPrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  // [ACTIVERECORDB_SQLSERVER]
  // Database=activerecorddb
  // OSAuthent=Yes
  // Server=DANIELETETI\SQLEXPRESS
  // DriverID=MSSQL
  //

  LParams := TStringList.Create;
  try
    LParams.Add('Server=' + MSSQL_SERVER);
    LParams.Add('Database=' + MSSQL_DATABASE);
    LParams.Add('User_Name=' + MSSQL_USER);
    LParams.Add('Password=' + MSSQL_PASSWORD);
    LParams.Add('MetaDefSchema=dbo');
    LParams.Add('ExtendedMetadata=True');
    LParams.Add('OSAuthent=No');
    // "ODBC Driver 18 for SQL Server" defaults to Encrypt=Yes with strict
    // certificate validation. A typical dev/container SQL Server uses a
    // self-signed cert that is not in the Windows trust store, which makes
    // the handshake fail with:
    //   "Provider SSL: Catena di certificati emessa da una Autorità ... "
    // Passing TrustServerCertificate=yes through ODBCAdvanced keeps the
    // connection encrypted but skips cert-chain validation. Remove this
    // line if you target a server with a CA-signed certificate.
    LParams.Add('ODBCAdvanced=TrustServerCertificate=yes');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'MSSQL', LParams);
  finally
    LParams.Free;
  end;
end;

procedure CreateOraclePrivateConnDef(AIsPooled: boolean);
begin
  raise Exception.Create('Demo still not implemented for Oracle');
end;

procedure CreateFirebirdPrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + FirebirdDatabase);
    LParams.Add('Protocol=TCPIP');
    LParams.Add('Server=' + FB_SERVER);
    LParams.Add('User_Name=' + FB_USER);
    LParams.Add('Password=' + FB_PASSWORD);
    LParams.Add('CharacterSet=UTF8');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'FB', LParams);
  finally
    LParams.Free;
  end;
end;

procedure CreateInterbasePrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + InterbaseDatabase);
    LParams.Add('Protocol=TCPIP');
    LParams.Add('Server=' + FB_SERVER);
    LParams.Add('User_Name=' + FB_USER);
    LParams.Add('Password=' + FB_PASSWORD);
    LParams.Add('CharacterSet=UTF8');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'IB', LParams);
  finally
    LParams.Free;
  end;
end;

procedure CreatePostgresqlPrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + PG_DATABASE);
    LParams.Add('Protocol=TCPIP');
    LParams.Add('Server=' + PG_SERVER);
    LParams.Add('User_Name=' + PG_USER);
    LParams.Add('Password=' + PG_PASSWORD);
    LParams.Add('MonitorBy=FlatFile');

    // https://quality.embarcadero.com/browse/RSP-19755?jql=text%20~%20%22firedac%20guid%22
    LParams.Add('GUIDEndian=Big');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'PG', LParams);
  finally
    LParams.Free;
  end;
end;

procedure CreateSqlitePrivateConnDef(AIsPooled: boolean);
var
  LParams: TStringList;
begin
  LParams := TStringList.Create;
  try
    LParams.Add('Database=' + SQLiteDatabase);
    LParams.Add('StringFormat=Unicode');
    if AIsPooled then
    begin
      LParams.Add('Pooled=True');
      LParams.Add('POOL_MaximumItems=100');
    end
    else
    begin
      LParams.Add('Pooled=False');
    end;
    FDManager.AddConnectionDef(CON_DEF_NAME, 'SQLite', LParams);
  finally
    LParams.Free;
  end;
end;

procedure SetupConnection(const aEngine: TRDBMSEngine);
begin
  if Assigned(gDefineConnection) then
    gDefineConnection(aEngine)
  else
  begin
    case aEngine of
      TRDBMSEngine.PostgreSQL:
        CreatePostgresqlPrivateConnDef(True);
      TRDBMSEngine.Firebird:
        CreateFirebirdPrivateConnDef(True);
      TRDBMSEngine.Interbase:
        CreateInterbasePrivateConnDef(True);
      TRDBMSEngine.MySQL, TRDBMSEngine.MariaDB:
        CreateMySQLPrivateConnDef(True);
      TRDBMSEngine.SQLite:
        CreateSqlitePrivateConnDef(True);
      TRDBMSEngine.MSSQLServer:
        CreateMSSQLServerPrivateConnDef(True);
      TRDBMSEngine.Oracle:
        CreateOraclePrivateConnDef(True);
    else
      raise Exception.Create('Unknown RDBMS');
    end;
  end;
  AddDefaultConnectionForThisThread;
end;

procedure AddDefaultConnectionForThisThread;
begin
  ActiveRecordConnectionsRegistry.AddDefaultConnection(CON_DEF_NAME);
end;

procedure AddNamedConnection(const aName: string);
begin
  ActiveRecordConnectionsRegistry.AddConnection(aName, CON_DEF_NAME);
end;

initialization

gFlatFileMonitor := TFDMoniFlatFileClientLink.Create(nil);
gFlatFileMonitor.FileColumns := [tiRefNo, tiTime, tiThreadID, tiClassName, tiObjID, tiMsgText];
gFlatFileMonitor.EventKinds := [
    ekVendor, ekConnConnect, ekLiveCycle, ekError, ekConnTransact,
    ekCmdPrepare, ekCmdExecute, ekCmdDataIn, ekCmdDataOut];
gFlatFileMonitor.ShowTraces := False;
gFlatFileMonitor.FileAppend := False;
gFlatFileMonitor.FileName := TPath.ChangeExtension(ParamStr(0), '.trace.log');
gFlatFileMonitor.Tracing := True;

finalization

gFlatFileMonitor.Free;

end.
