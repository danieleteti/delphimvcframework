program activerecord_showcase_unidac;

// The same showcase on Devart UniDAC: same units, same connection name (CON_DEF_NAME).
// What changes is this file: the UniDAC units and ConnectionConfigUniDACU, which defines
// CON_DEF_NAME as a UniDAC connection.

uses
  Vcl.Forms,
  MainFormU in 'MainFormU.pas' {MainForm},
  EntitiesU in 'EntitiesU.pas',
  ConnectionConfigU in 'ConnectionConfigU.pas',
  ConnectionConfigUniDACU in 'ConnectionConfigUniDACU.pas',
  MVCFramework.RQL.AST2FirebirdSQL in '..\..\sources\MVCFramework.RQL.AST2FirebirdSQL.pas',
  MVCFramework.SQLGenerators.MySQL in '..\..\sources\MVCFramework.SQLGenerators.MySQL.pas',
  MVCFramework.SQLGenerators.Firebird in '..\..\sources\MVCFramework.SQLGenerators.Firebird.pas',
  MVCFramework.RQL.AST2MySQL in '..\..\sources\MVCFramework.RQL.AST2MySQL.pas',
  MVCFramework.RQL.AST2InterbaseSQL in '..\..\sources\MVCFramework.RQL.AST2InterbaseSQL.pas',
  MVCFramework.RQL.AST2PostgreSQL in '..\..\sources\MVCFramework.RQL.AST2PostgreSQL.pas',
  MVCFramework.SQLGenerators.PostgreSQL in '..\..\sources\MVCFramework.SQLGenerators.PostgreSQL.pas',
  MVCFramework.RQL.AST2MSSQL in '..\..\sources\MVCFramework.RQL.AST2MSSQL.pas',
  MVCFramework.RQL.Parser in '..\..\sources\MVCFramework.RQL.Parser.pas',
  MVCFramework.SQLGenerators.Sqlite in '..\..\sources\MVCFramework.SQLGenerators.Sqlite.pas',
  MVCFramework.RQL.AST2SQLite in '..\..\sources\MVCFramework.RQL.AST2SQLite.pas',
  MVCFramework.SQLGenerators.MSSQL in '..\..\sources\MVCFramework.SQLGenerators.MSSQL.pas',
  EngineChoiceFormU in 'EngineChoiceFormU.pas' {EngineChoiceForm},
  MVCFramework.SQLGenerators.Interbase in '..\..\sources\MVCFramework.SQLGenerators.Interbase.pas',
  MVCFramework.ActiveRecord in '..\..\sources\MVCFramework.ActiveRecord.pas',
  MVCFramework.Nullables in '..\..\sources\MVCFramework.Nullables.pas',
  MVCFramework.Serializer.JsonDataObjects in '..\..\sources\MVCFramework.Serializer.JsonDataObjects.pas',
  MVCFramework.ActiveRecord.UniDAC in '..\..\sources\MVCFramework.ActiveRecord.UniDAC.pas',
  PostgreSQLUniProvider,
  InterBaseUniProvider,
  MySQLUniProvider,
  SQLiteUniProvider,
  SQLServerUniProvider;

{$R *.res}


begin
  ReportMemoryLeaksOnShutdown := True;
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TMainForm, MainForm);
  Application.Run;

end.
