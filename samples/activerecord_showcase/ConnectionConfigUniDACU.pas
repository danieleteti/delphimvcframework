unit ConnectionConfigUniDACU;

// The connections of activerecord_showcase_unidac: UniDAC connection definitions named CON_DEF_NAME,
// so the AddDefaultConnection(CON_DEF_NAME) of ConnectionConfigU opens a TUniConnection.
// Native UniDAC configuration: a connect string and specific options, as the UniDAC documentation
// describes them. ActiveRecord sets nothing of its own: a property not written here keeps the UniDAC
// default. The same definition can come from a .env file, loaded by AddUniDACConnectionDefsFromDotEnv:
//
//   unidac.MyConnX.ConnectString=Provider Name=PostgreSQL;Server=localhost;Database=activerecorddb;User ID=postgres;Password=postgres
//   unidac.MyConnX.SpecificOptions.UseUnicode=True

interface

implementation

uses
  System.SysUtils,
  MVCFramework.ActiveRecord.Connection,
  MVCFramework.ActiveRecord.UniDAC,
  ConnectionConfigU;

const
  // no login dialog; a pool, as the FireDAC definitions of ConnectionConfigU
  COMMON = ';Login Prompt=False;Pooling=True;Max Pool Size=100';

procedure DefineUniDACConnection(const aEngine: TRDBMSEngine);
var
  lDatabase: string;
begin
  UnregisterARConnectionDef(CON_DEF_NAME); // the engine can be chosen again
  // UseUnicode: the text is not converted to the ANSI code page of Windows
  case aEngine of
    TRDBMSEngine.PostgreSQL:
      AddUniDACConnectionDef(CON_DEF_NAME,
        Format('Provider Name=PostgreSQL;Server=%s;Database=%s;User ID=%s;Password=%s',
        [PG_SERVER, PG_DATABASE, PG_USER, PG_PASSWORD]) + COMMON,
        ['UseUnicode=True']);
    TRDBMSEngine.Firebird, TRDBMSEngine.Interbase:
      begin
        if aEngine = TRDBMSEngine.Firebird then
          lDatabase := FirebirdDatabase
        else
          lDatabase := InterbaseDatabase;
        // EnableMemos: BLOB SUB_TYPE TEXT columns are text, as ActiveRecord expects
        AddUniDACConnectionDef(CON_DEF_NAME,
          Format('Provider Name=InterBase;Server=%s;Database=%s;User ID=%s;Password=%s',
          [FB_SERVER, lDatabase, FB_USER, FB_PASSWORD]) + COMMON,
          ['Charset=UTF8', 'UseUnicode=True', 'EnableMemos=True']);
      end;
    TRDBMSEngine.MySQL, TRDBMSEngine.MariaDB:
      AddUniDACConnectionDef(CON_DEF_NAME,
        Format('Provider Name=MySQL;Server=%s;Database=%s;User ID=%s;Password=%s',
        [MYSQL_SERVER, MYSQL_DATABASE, MYSQL_USER, MYSQL_PASSWORD]) + COMMON,
        ['Charset=utf8mb4', 'UseUnicode=True']);
    TRDBMSEngine.SQLite:
      // Direct: the SQLite engine linked in the executable, no sqlite3.dll. LockingMode=lmNormal: the
      // default lmExclusive keeps the file locked by the first connection, and every other one (a thread,
      // a pool, an explicit connection) gets "database is locked"; BusyTimeout: wait up to 10 s for a lock
      AddUniDACConnectionDef(CON_DEF_NAME, 'Provider Name=SQLite;Database=' + SQLiteDatabase + COMMON,
        ['Direct=True', 'UseUnicode=True', 'LockingMode=lmNormal', 'BusyTimeout=10000']);
    TRDBMSEngine.MSSQLServer:
      // prDirect: no OLE DB or ODBC driver; TrustServerCertificate: a self-signed development certificate
      AddUniDACConnectionDef(CON_DEF_NAME,
        Format('Provider Name=SQL Server;Server=%s;Database=%s;User ID=%s;Password=%s',
        [MSSQL_SERVER, MSSQL_DATABASE, MSSQL_USER, MSSQL_PASSWORD]) + COMMON,
        ['Provider=prDirect', 'TrustServerCertificate=True']);
  else
    raise Exception.Create('Demo still not implemented on UniDAC for this RDBMS');
  end;
end;

initialization

gDefineConnection := DefineUniDACConnection;

end.
