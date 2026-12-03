# MVCActiveRecord: migrating from 3.4 to 3.5

This vademecum lists what happens to code that uses `TMVCActiveRecord` when it moves from
DMVCFramework **3.4.3-aluminium** (tag `v3.4.3-aluminium`) to **3.5.0-silicon** (state of
`3.5.0-silicon-rc11`; the line numbers of `MVCFramework.ActiveRecord.pas` are those of rc10, commit
`9da0b677`). It covers `MVCFramework.ActiveRecord`, `MVCFramework.ActiveRecordController`,
`MVCFramework.Repository`, `MVCFramework.Middleware.ActiveRecord`, `MVCFramework.Filters.ActiveRecord`,
the SQL generators and the RQL compiler.

For the rest of the framework (JSON defaults, filters, hosts, HTTPS) read the `[3.5.0-silicon]`
section of [changelog.md](changelog.md).

Every item says how it was established:

- **compiled**: 3.4-style code compiled against the 3.5 sources with `dcc32` (Delphi 13, Win32);
  the compiler message is quoted.
- **run**: a console program on SQLite in memory, run once against the 3.5 sources and once against
  the 3.4.3 sources (the 3.4.3 copy needed the #917 compile fix to build on Delphi 13, see
  [For free](#3-what-you-get-for-free)).
- **samples**: `python -m invoke build-samples` (Win32, Debug, Delphi 13), plus a rebuild of the 37
  samples that use ActiveRecord to read their warnings.
- **read**: deduced from the source or the changelog, not executed.

Contents:

1. [What you must change](#1-what-you-must-change)
2. [What you should check](#2-what-you-should-check)
3. [What you get for free](#3-what-you-get-for-free)
4. [New, opt-in](#4-new-opt-in)
5. [UniDAC (3.5.0-silicon-rc11)](#5-unidac-350-silicon-rc11)
6. [What the samples say](#6-what-the-samples-say)
7. [Checklist](#7-checklist)

---

## 1. What you must change

### 1.1 `IMVCEntityProcessor`: `id` is a `string`

`GetEntity`, `UpdateEntity` and `DeleteEntity` take `const id: string` instead of
`const id: Integer`. The id is the raw `($id)` URL segment, so that string, GUID and composite keys
can be addressed.

Evidence: `sources/MVCFramework.ActiveRecord.pas:154-167`; commit `108ec96e` ("BREAKING CHANGE:
IMVCEntityProcessor.GetEntity/UpdateEntity/DeleteEntity take `id: string`"); commit `d6a2ca96`;
`samples/activerecord_restful_crud/EntitiesProcessors.pas` was updated in the same way.
**compiled**, a 3.4 processor gives:

```
E2291 Missing implementation of interface method MVCFramework.ActiveRecord.IMVCEntityProcessor.GetEntity
E2291 Missing implementation of interface method MVCFramework.ActiveRecord.IMVCEntityProcessor.UpdateEntity
E2291 Missing implementation of interface method MVCFramework.ActiveRecord.IMVCEntityProcessor.DeleteEntity
```

Before (3.4):

```pascal
procedure TArticleProcessor.GetEntity(const Context: TWebContext;
  const Renderer: TMVCRenderer; const entityname: string; const id: Integer;
  var Handled: Boolean);
var
  lArticle: TArticle;
begin
  lArticle := TMVCActiveRecord.GetByPK<TArticle>(id);
  ...
end;
```

After (3.5):

```pascal
procedure TArticleProcessor.GetEntity(const Context: TWebContext;
  const Renderer: TMVCRenderer; const entityname: string; const id: string;
  var Handled: Boolean);
var
  lArticle: TArticle;
begin
  lArticle := TMVCActiveRecord.GetByPK<TArticle>(StrToInt64(id)); // integer key
  ...
end;
```

Convert the string for an integer key: `GetByPK<T>(const aValue: string)` binds the value as
`ftString` (`sources/MVCFramework.ActiveRecord.pas:873`, **read**).
For a single-column key the segment is the value as it is in the URL. For a composite key it is a
JSON array of typed values, for example `[1,"ACME"]` (`MVCFramework.ActiveRecordController.pas:150-196`).

### 1.2 `TMVCActiveRecordController` descendants: `id` is a `string`

The virtual methods `GetEntity`, `UpdateEntity` and `DeleteEntity` of `TMVCActiveRecordController`
take `const id: string` (`sources/MVCFramework.ActiveRecordController.pas:92`, `:110`, `:118`;
commit `108ec96e`). **compiled**, a 3.4 override gives:

```
E2037 Declaration of 'GetEntity' differs from previous declaration
```

Before (3.4):

```pascal
type
  TMyEntitiesController = class(TMVCActiveRecordController)
  public
    procedure GetEntity(const entityname: string; const id: Integer); override;
  end;
```

After (3.5):

```pascal
type
  TMyEntitiesController = class(TMVCActiveRecordController)
  public
    procedure GetEntity(const entityname: string; const id: string); override;
  end;
```

These are the framework's own `procedure` actions, so the override keeps their shape.

### 1.3 Overrides of `Refresh`: it is a function

`procedure Refresh; virtual;` became
`function Refresh(const RaiseExceptionIfNotFound: Boolean = True): Boolean; virtual;`
(`sources/MVCFramework.ActiveRecord.pas:654`; commit `d6a2ca96`). A call written as a statement,
`lCustomer.Refresh;`, still compiles. An override does not. **compiled**:

```
E2037 Declaration of 'Refresh' differs from previous declaration
E2008 Incompatible types        (at the "inherited;" inside the old override)
```

Before (3.4):

```pascal
  public
    procedure Refresh; override;
...
procedure TCustomer.Refresh;
begin
  inherited;
  fFullName := fFirstName + ' ' + fLastName;
end;
```

After (3.5):

```pascal
  public
    function Refresh(const RaiseExceptionIfNotFound: Boolean = True): Boolean; override;
...
function TCustomer.Refresh(const RaiseExceptionIfNotFound: Boolean): Boolean;
begin
  Result := inherited Refresh(RaiseExceptionIfNotFound);
  if Result then
    fFullName := fFirstName + ' ' + fLastName;
end;
```

`OnAfterLoad` runs at the end of every load from a dataset, `Refresh` included
(`sources/MVCFramework.ActiveRecord.pas:4214`): often it is the better place for code like this.

### 1.4 `Refresh` raises when no row matches

In 3.4 `Refresh` reloaded the row if the primary key was not empty, and did nothing when no row
matched: the instance kept its in-memory values and the caller was not told. In 3.5 `Refresh` is
`Load(RaiseExceptionIfNotFound)` and raises `EMVCActiveRecordNotFound` when no row matches
(`sources/MVCFramework.ActiveRecord.pas:4673-4691`; commit `d6a2ca96`, "fail-loud Load/Refresh").
This includes a new instance whose integer key is still `0`.

**run** (same program, both versions):

| Case | 3.4.3 | 3.5 |
|---|---|---|
| `Refresh` on a new instance (`ID = 0`) | no exception | `EMVCActiveRecordNotFound: No data found for key [Entity: TCustomer][PK: 0]` |
| `Refresh` after another connection deleted the row | no exception | `EMVCActiveRecordNotFound: No data found for key [Entity: TCustomer][PK: 1]` |
| `Refresh(False)` on the deleted row | n/a | returns `False`, no exception |

Where a missing row is an expected outcome, ask for the result:

Before (3.4):

```pascal
lCustomer.Refresh; // stale values if the row is gone
```

After (3.5):

```pascal
if not lCustomer.Refresh(False) then
  raise EMVCException.Create(HTTP_STATUS.NotFound, 'Customer not found');
```

In a controller, letting the exception go is often enough: `EMVCActiveRecordNotFound` descends
from `EMVCException` and carries status 404 (`sources/MVCFramework.ActiveRecord.pas:62`, `:6572`).

```pascal
function TCustomersController.GetCustomer(const ID: Integer): TCustomer;
begin
  Result := TCustomer.Create;
  try
    Result.ID := ID;
    Result.Refresh; // no row: EMVCActiveRecordNotFound
  except
    Result.Free;
    raise;
  end;
end;
```

`TMVCActiveRecord.GetByPK<T>(ID)` does the same in one line and is the usual choice.

### 1.5 `Assign` copies the mapped fields

In 3.4 `TMVCActiveRecord.Assign` was empty (`//do nothing`). In 3.5 it copies every field decorated
with `MVCTableField`, primary key included, whatever its options (`foReadOnly`, `foDoNotUpdate`,
`foVersion` too), nullable fields as they are, `TStream` fields by content
(`sources/MVCFramework.ActiveRecord.pas:609-640`, `:5653`; commit `0f621c98`). **run**:

| Case | 3.4.3 | 3.5 |
|---|---|---|
| `lTarget.Assign(lSource)` with `lSource.ID = 7`, `Name = 'source'` | `ID=0 Name=` | `ID=7 Name=source` |

What to look at:

- An override of `Assign` that calls `inherited` and then copies a chosen subset of fields: the
  `inherited` call now also copies the fields the override left out on purpose, the key among them.
  Either drop the `inherited` call or set those fields back after it.
- An update from a request body: the key comes from the body too. Set it back from the URL before
  `Update`, or the body decides which row is written.

```pascal
function TCustomersController.UpdateCustomer(const ID: Integer;
  [MVCFromBody] const Customer: TCustomer): IMVCResponse;
var
  lExisting: TCustomer;
begin
  lExisting := ToFree<TCustomer>(TMVCActiveRecord.GetByPK<TCustomer>(ID));
  lExisting.Assign(Customer);
  lExisting.ID := ID; // the URL, not the body, picks the row
  lExisting.Update;
  Result := OKResponse;
end;
```

---

## 2. What you should check

### 2.1 Deprecated: `TMVCActiveRecordMiddleware` and `UseDatabaseSessionMiddleware`

Both still work, with a `W1000` at each use. Replacements: `ActiveRecordHTTPFilter` and
`DatabaseSessionHTTPFilter`, unit `MVCFramework.Filters.ActiveRecord` (changelog, `### Deprecated`,
table "Classic middleware that have an HTTP filter"; `sources/MVCFramework.Middleware.ActiveRecord.pas:85`).
**compiled** and **samples**:

```
W1000 Symbol 'TMVCActiveRecordMiddleware' is deprecated: 'Use the ActiveRecordHTTPFilter HTTP filter (MVCFramework.Filters.ActiveRecord): AEngine.Use(ActiveRecordHTTPFilter(...))'
W1000 Symbol 'Create' is deprecated
```

Before (3.4):

```pascal
uses MVCFramework.Middleware.ActiveRecord;
...
FMVC.AddMiddleware(TMVCActiveRecordMiddleware.Create('activerecorddb'));
```

After (3.5):

```pascal
uses MVCFramework.Filters.ActiveRecord;
...
FMVC.Use(ActiveRecordHTTPFilter('activerecorddb'));
```

The overloads match the middleware constructors: `ActiveRecordHTTPFilter(name)` and
`ActiveRecordHTTPFilter(name, 'FDConnectionDefs.ini')` read the same file the middleware read by
default; the third overload takes the additional connection names and definitions
(`sources/MVCFramework.Filters.ActiveRecord.pas:78-83`). An empty file name skips the file, as
`TMVCActiveRecordMiddleware.Create(name, '')` did. `DatabaseSessionHTTPFilter` needs
`ActiveRecordHTTPFilter` registered before it. For a Minimal API route group there is
`ActiveRecordEndpointFilter(name)`.

The middleware will be removed in 4.0 (changelog, `### Deprecated`).

### 2.2 `W1010` on an entity method named `OnValidate`

`TMVCActiveRecord` descends from `TMVCValidatable` (`sources/MVCFramework.ActiveRecord.pas:424`),
which declares `procedure OnValidate(const AErrors: PMVCValidationErrors); virtual;`. An entity that
already had a method with that name, any signature, now hides it. **compiled**:

```
W1010 Method 'OnValidate' hides virtual method of base type 'TMVCValidatable'
```

Rename the method, or turn it into an override of the new hook if it is a validation rule. The
existing 3.4 hook `OnValidation(const EntityAction: TMVCEntityAction)` is unchanged.

### 2.3 JSON of entities: `TGUID` and zero dates

Two framework-wide defaults change the JSON of any entity you render, and of every response of
`TMVCActiveRecordController` (changelog, BREAKING CHANGES 1 and 2; **read**):

- a `TGUID` field, a GUID primary key included, is written without braces
  (`550e8400-...`, not `{550E8400-...}`); `MVCGuidSerializationTypeDefault := gstBraces` restores it;
- a `TDate`/`TDateTime`/`TTime` field with value `0` is written as `1899-12-30...`, not as `null`.
  A column that can be empty belongs in a `NullableTDateTime`.

### 2.4 New log warnings

Nothing breaks, but the log gets new `LogW` lines (**read**):

- `TMVCActiveRecordController has no authorization function: ...`, once per process, when the
  controller is built without an authorization function: every registered entity is readable and
  writable by anonymous callers, as in 3.4 (`sources/MVCFramework.ActiveRecordController.pas:381`;
  changelog, `### Security`).
- `RQL accepted the undeclared field "..."`, once, the first time an RQL query names a field that
  the entity does not map and the query still goes through
  (`sources/MVCFramework.RQL.Parser.pas:1356`). See 2.5.
- `ActiveRecord: entity [...] PK field [...] declares both foAutoGenerated and foRefresh; ...`
  (`sources/MVCFramework.ActiveRecord.pas:2460`). `foRefresh` is new in 3.5, so a 3.4 entity cannot
  trigger it; it appears only after you add the option to an auto-generated key.

### 2.5 RQL

- `TRQLCompiler.AllowUnmappedRQLFields` (class var, default `True`): a field name that the mapping
  does not know is passed to the SQL as in 3.4. `False` refuses it with `ERQLException`. The
  default will flip in 4.0, and the soft-delete filter of 3.5 uses a column the entity may not map,
  so setting it to `False` turns soft delete off (`sources/MVCFramework.RQL.Parser.pas:100-117`;
  changelog, `### Security`).
- `limit(0,-1)` no longer returns every row on SQLite: the count is clamped to
  `max_entities_record_count` (changelog, `### Security`, "RQL `limit()`").
- `TMVCActiveRecordController` answers **400** instead of 500 to an RQL error caused by the request:
  bad syntax, or an unmapped field with `AllowUnmappedRQLFields = False` (changelog, `### Fixed`).
- MySQL/MariaDB: a backslash in an RQL string value is escaped before quoting (commit `a69e3ceb`).
  A query that relied on the backslash being an escape character gets the literal backslash
  (**read**).

### 2.6 SQL Server

- An auto-generated integer key that is not an `IDENTITY` raises on `Insert`
  (`SCOPE_IDENTITY() is NULL ...`) instead of leaving the in-memory key at `0`. **The row is
  inserted before the error** (changelog, `### Changed`; commit `b6eb078f`). Look for keys marked
  `foAutoGenerated` whose column is not an `IDENTITY`.
- `foRefresh` and the generated key are read back by selecting the row again by key, in the same
  batch: one primary-key lookup more per `Insert`/`Update` that reads something back (changelog,
  `### Changed`).
- Framework statements end with `SELECT @@ROWCOUNT` (`TMVCSQLGenerator.GetRowsAffectedSQL`), so the
  row count is the statement's, not a trigger's (changelog, `### Fixed`).

### 2.7 `TMVCActiveRecordController` URLs

The `($id)` segment reaches the action as a string and is converted by the type of each key column
(`ExtractPKValues`, `MVCFramework.ActiveRecordController.pas:150-196`, then `LoadByPKs`). For an
integer key `GET /entities/customers/12` behaves as in 3.4. **Not verified**: what a non-numeric
segment on an integer key answers. In 3.4 the router converted it to `Integer` before the action ran;
in 3.5 the conversion happens when FireDAC binds the parameter, so the status code may differ.

### 2.8 Regenerated entities

The entity generator now writes `[MVCDoNotDeserialize]` on an auto-generated primary key, so the
id in a request body is ignored. Code that passes deserialized lists to `TMVCActiveRecord.Merge`,
which matches rows by key, needs the attribute removed from those entities (changelog, `### Security`,
"Entity generator"). Entities you wrote by hand are not touched.

### 2.9 `PrimaryKeyIsAutogenerated`

The property now carries `[MVCDoNotDeserialize]` as well as `[MVCDoNotSerialize]`, so a JSON body
can no longer set it, and its setter changes what `Insert` does. In 3.4 the setter changed
`fPrimaryKeyOptions` only, while the `INSERT` column list was decided by `fPrimaryKeyInInsert`
(3.4.3 source, lines 1729, 1735 and 3555; **read**). Commits `39de885c`, `5eb18e28`;
`sources/MVCFramework.ActiveRecord.pas:749`. The setter edits the table map, which is
shared by every instance of the class: code that sets it at run time now changes the `INSERT` of all
instances of that class.

### 2.10 Custom SQL generators

If you wrote a descendant of `TMVCSQLGenerator` (or of a shipped generator):

- `CreateSelectSQL`, `CreateSelectByPKSQL` and `CreateUpdateSQL` are now overloaded; each has a new
  overload that takes the `TMVCTableMap` (`sources/MVCFramework.ActiveRecord.pas:1307-1330`). An
  override of the 3.4 signature compiles without messages (**compiled**).
- The framework calls the new overloads in some paths: `GenerateSelectSQL` calls
  `CreateSelectSQL(fTableMap)` (`:2864`, in 3.4 the four-argument version), and `LoadByPKs`,
  `GetByPKs`, the composite-key `Load`/`Refresh` and `TMVCActiveRecordController.GetEntity` go
  through `CreateSelectByPKSQL(fTableMap)` (`:4250`). `LoadByPK` still calls the four-argument
  `CreateSelectByPKSQL` (`:4227`). Up to rc10 an override of the 3.4 overload was therefore not
  called on those paths. **Fixed in rc11:** for a table with no or one
  primary key the `TMVCTableMap` overloads call the four-argument ones, so a 3.4 override runs
  again (test `TTestActiveRecordSQLite.TestCustomGeneratorLegacyOverridesAreCalled`). Override the
  `TMVCTableMap` overloads only to support composite keys.
- New virtual methods with a default implementation: `HandlesRefreshNatively`,
  `UsesReturningIntoParams`, `GetRowsAffectedSQL`, `BuildReturningColumnList`, the
  `BuildSoftDelete*` family. Nothing to do unless your engine needs a different answer.

### 2.11 Other signatures that changed

- `IMVCActiveRecordConnections` has seven new methods (rc11, UniDAC support). Using the registry does
  not change; a class of yours that implements the interface gets `E2291` until it adds them (**read**,
  from the language rule).
- `TMVCActiveRecord.ExecNonQuery` (protected) has a third parameter `RefreshFields: Boolean = false`:
  existing calls compile unchanged.
- `TMVCUnitOfWork<T>.DoItemApplyAction` (protected) takes `const Obj: T` instead of
  `const Obj: TMVCActiveRecord` (commit `5313aeb7`, the #917 fix).
- `IMVCRepository<T>` has two new methods, `GetByPKs` and an `Exists(array of const)` overload
  (`sources/MVCFramework.Repository.pas`). `TMVCRepository<T>` implements them; a class of yours
  that implements `IMVCRepository<T>` directly gets `E2291` until it does too (**read**, from the
  language rule).
- `TMVCActiveRecordFieldOption` has a new last member, `foRefresh`. A `case` over the enumeration
  without `else` does not see it.

---

## 3. What you get for free

These change behaviour only where 3.4 was wrong. No code change.

- **A NULL or empty text column into a `TGUID` field** is the empty GUID; in 3.4 it raised.
- **`InvalidateConnection` no longer frees a connection it does not own** (changelog, `### Fixed`,
  `TMVCActiveRecord.InvalidateConnection`, fixed in rc11).
  In 3.4 it called `FreeAndNil` on the registry's connection. **run**: after `LoadByPK` +
  `InvalidateConnection`, 3.4.3 ended with `EInvalidPointer: Invalid pointer operation`; 3.5 keeps
  using the registry connection (`Count<TCustomer>` = 1). The entity also forgets the backend and the
  SQL generator, so moving it to a connection of another engine uses that engine's SQL.
- **Delphi 13.2**: 3.4.3 `MVCFramework.ActiveRecord.pas` does not compile
  (`E2010 Incompatible types: 'T' and 'TMVCActiveRecord'`, three times; #917, commit `5313aeb7`).
  **run**: reproduced with the Delphi 13 installed here.
- **Nullable fields are really cleared** when the column is `NULL`: in 3.4 the old value survived a
  `Refresh` or reload (#909, commit `b03a291f`).
- **Int64 keys**: an auto-generated `bigint` key above 2^31 was truncated on the read-back, and
  `GetByPK<T>(Int64)` overflowed on PostgreSQL (commit `d0ddcd6c`). `TMVCUnitOfWork.RegisterUpdate`
  matched deletes on a truncated key (commit `a69e3ceb`).
- **A `TGUID` auto-generated key** is filled after `Insert`, on every engine (changelog, `### Fixed`).
- **SQL Server**: `Insert`/`Update` on a table with enabled triggers no longer fail when something
  is read back; optimistic locking (`foVersion`) is detected behind a trigger without
  `SET NOCOUNT ON`; table and column names are quoted in `Insert`; RQL `limit(n,0)` returns an empty
  list (changelog, `### Changed` and `### Fixed`; commit `b6eb078f`).
- **MySQL/MariaDB**: the `LAST_INSERT_ID()` alias is quoted, so a key column whose name needs quotes
  works (commit `25c3e200`).
- **Oracle**: `NUMBER(p,0)` keys read into `Integer`/`Int64` fields, and `Insert` with an
  auto-generated key works (commit `d7115cb2`).

---

## 4. New, opt-in

Nothing below changes a 3.4 entity until you use it. Guide:
[guides/activerecord_quickwins_guide.md](guides/activerecord_quickwins_guide.md). Sample:
`samples/activerecord_showcase` (`EntitiesU.pas`, from line 844).

- **Change tracking**: `[MVCChangeTracking]` on the class; `Update` writes only changed columns;
  `IsChanged`, `GetChangedFields`, `UpdateIfChanged`. Guide, "Change Tracking".
- **`foRefresh`**: re-read a column set by the database (default, trigger, computed) after
  `Insert`/`Update`. Guide, "`foRefresh` field option".
- **Soft delete**: `[MVCSoftDeleted]` on a `TDateTime`/`NullableTDateTime` or `Boolean` field;
  `Delete` marks the row, selects skip it; `HardDelete`, `Restore`, `IsDeleted`, `HardDeleteRQL<T>`,
  `RestoreRQL<T>`, `IncludeSoftDeleted`. Guide, "Soft Delete".
- **Validation**: validator attributes (`MVCFramework.Validators`) on entity fields, checked by
  `Insert`/`Update`, plus `OnStorageValidate`; errors raise `EMVCStorageValidationException`.
  Guide, "Validation Attributes"; sample `samples/validation_vs_storage_demo`.
- **Audit columns**: `[MVCAuditCreatedAt]`, `[MVCAuditUpdatedAt]`, `[MVCAuditCreatedBy]`,
  `[MVCAuditUpdatedBy]`; the user comes from `TMVCActiveRecord.SetCurrentUser` (per thread). Guide,
  "Audit Columns".
- **`IsNew` / `IsPersisted`**: is the key still unset. Guide, "`IsNew` / `IsPersisted`".
- **Composite primary keys**: more than one `foPrimaryKey` field (3.4 raised
  `Only one PK field is allowed`); `LoadByPKs`, `GetByPKs<T>`, `GetPKs`, `SetPKs`, `HasCompositePK`;
  the single-key methods (`GetPK`, `SetPK`, `LoadByPK`, `Store`, `IsNew`) raise on a composite key
  (commits `108ec96e`, `d6a2ca96`, `431d46c2`). Sample: `samples/activerecord_showcase`.
- **`Load(RaiseExceptionIfNotFound)`**: populate an instance from the key already set on its fields
  (commit `d6a2ca96`).
- **`SelectUnidirectionalDataSet`**: a forward-only dataset for one-pass reads. Sample:
  `samples/streamed_array_writer`.
- **Oracle and MariaDB SQL generators**: units `MVCFramework.SQLGenerators.Oracle` and
  `MVCFramework.SQLGenerators.MariaDB`; MariaDB is used when the connection is registered with the
  backend `'mariadb'`. `MVCFramework.SQLGenerators` registers the shipped generators with one `uses`
  entry; up to rc10 it did not list the MariaDB unit, so a MariaDB backend needed
  `MVCFramework.SQLGenerators.MariaDB` in the `uses` as well (fixed in rc11).
- **Filters**: `ActiveRecordHTTPFilter`, `ActiveRecordEndpointFilter`, `DatabaseSessionHTTPFilter`,
  `DatabaseSessionEndpointFilter` (`MVCFramework.Filters.ActiveRecord`). Changelog, `### Added`,
  "Sessions, ActiveRecord and the rate limit with options as HTTP filters".
- **Repository**: `IMVCRepository<T>.GetByPKs`, `Exists(array of const)`.

---

## 5. UniDAC (3.5.0-silicon-rc11)

Code that uses FireDAC does not change: the internal refactor that makes room for UniDAC keeps every
FireDAC signature and behaviour (full test matrix green, 6 host/platform combinations; A/B benchmark
within 1% on insert, select and GetByPK, `unittests/perf/arbench`).

UniDAC is configured the UniDAC way, not through FireDAC definitions: a connect string and specific
options, with the names of the UniDAC documentation. ActiveRecord sets nothing of its own, so a
property you do not set keeps the UniDAC default. Switching from FireDAC to UniDAC (package
`dmvcframeworkUniDAC`) takes three steps:

1. add `MVCFramework.ActiveRecord.UniDAC` and the UniDAC provider units of your databases to the
   uses clause;
2. define each connection for UniDAC, with the name the code already uses, in the `.env` file
   (`AddUniDACConnectionDefsFromDotEnv` at startup) or from code (`AddUniDACConnectionDef`);
3. keep `AddConnection(name, defname)`, `AddDefaultConnection(defname)` and
   `ActiveRecordHTTPFilter('mydb')`: a name defined for UniDAC builds a `TUniConnection`.

```ini
# .env
unidac.mydb.ConnectString=Provider Name=PostgreSQL;Server=localhost;Database=mydb;User ID=app;Password=secret;Pooling=True
unidac.mydb.SpecificOptions.UseUnicode=True
```

```pascal
uses MVCFramework.ActiveRecord.UniDAC, PostgreSQLUniProvider;
...
AddUniDACConnectionDefsFromDotEnv;
lEngine.Use(ActiveRecordHTTPFilter('mydb')); // unchanged
```

A FireDAC parameter has no automatic UniDAC equivalent: choose the UniDAC option yourself (pooling,
login prompt, character set, Unicode, Direct mode). A `unidac.*` key that is neither
`unidac.<name>.ConnectString` nor `unidac.<name>.SpecificOptions.<option>`, a connect string UniDAC
rejects and a name defined twice raise at startup. When every name of an ActiveRecord filter is
UniDAC's, the filter does not read `FDConnectionDefs.ini`. A `TUniConnection` you build yourself is
registered with `AddDefaultUniDACConnection(lUniConnection)`.

Code that passes a connection or runs raw SQL:

- every method that takes a `TFDConnection` has a `TCustomConnection` twin, so a `TUniConnection`
  goes in the same place: `TMyEntity.Create(lConn)`, `AddDefaultConnection(lConn, True)`,
  `Select`/`Where(..., lConn)`, `TMVCRepositoryWithConnection<T>.Create(lConn)`. With
  `lConn: TCustomConnection := ActiveRecordConnectionsRegistry.CreateConnection(defname)` the same
  code runs on either library. A `TUniConnection` without `MVCFramework.ActiveRecord.UniDAC` in the
  uses clause raises `EMVCActiveRecordAdapter`, naming the unit to add;
- `CurrentConnection.ExecSQL(...)` becomes `TMVCActiveRecord.ExecSQL(SQL, Params)`, which returns
  the rows affected on any library;
- `CurrentConnection`, `GetConnectionByName`, `ActiveRecordConnectionsRegistry.GetCurrent` /
  `GetByName` and `TMVCRepository<T>.GetConnection` return a `TFDConnection` and raise
  `EMVCActiveRecord` on UniDAC: use `TMVCActiveRecord.CurrentARConnection`,
  `ActiveRecordConnectionsRegistry.GetCurrentConnection` / `GetConnectionByName` or the entity's
  `GetARConnection`, which return an `IMVCActiveRecordConnection` (`ConnectionObject` is the
  `TUniConnection`).

What else is different on a UniDAC connection:

- the dataset returned by `SelectDataSet` is a `TUniQuery`; the unidirectional overloads, and the
  loads that fill entities, set `UniDirectional` (only the current row in memory) on
  InterBase/Firebird, SQLite and PostgreSQL. On MySQL, SQL Server and Oracle they fetch all at open:
  a UniDirectional cursor on MySQL runs on another session and does not see the rows of the current
  transaction;
- on Firebird/InterBase, do not start a transaction while a forward-only dataset is still open:
  UniDAC raises "Can't perform operation on active transaction";
- `MapTValueToParam` / `MapObjectToParams` bind FireDAC parameters: an entity that overrides them
  works on FireDAC only, and raises `EMVCActiveRecord` on UniDAC.

Options ActiveRecord needs: Firebird/InterBase `EnableMemos=True`, Oracle `UseUnicode=True` (a
warning is logged when they are missing). Without `UseUnicode=True` UniDAC converts the text to the
ANSI code page on every provider. SQLite with more connections to the file needs
`LockingMode=lmNormal` and a `BusyTimeout`.

Changed since rc11: `UseDataAccessLibrary`, `UniDACConnectionFromFireDACDef`,
`UniDACActiveRecordHTTPFilter` (unit `MVCFramework.Filters.ActiveRecord.UniDAC`) and
`IMVCActiveRecordConnection.AsFireDAC` are gone; use a UniDAC definition with
`ActiveRecordHTTPFilter(name)`, and `AsFireDACConnection(lConn)`.

Verified with the whole ActiveRecord suite running on UniDAC: Firebird, PostgreSQL, MariaDB,
SQL Server and Oracle, plus SQLite (`python -m invoke tests-unidac`).

---

## 6. What the samples say

`python -m invoke build-samples` on 2026-11-28 (Win32, Debug, Delphi 13), with the sources of
rc10 plus the changes for rc11 made up to that day:

- 161 projects, 160 built, 1 failed: `samples/middleware_ratelimit_redis/RateLimitRedisSample.dproj`,
  `F2613 Unit 'Redis.Client' not found` (the Redis client library is not installed on the build
  machine; not related to ActiveRecord).
- No sample failed because of an ActiveRecord change. The samples were already updated for 1.1
  (`samples/activerecord_restful_crud/EntitiesProcessors.pas`).

The 37 samples that use ActiveRecord were built again to read their warnings (the task hides the
output of a build that succeeds). All 37 built. The only warning that comes from ActiveRecord is
the deprecation of `TMVCActiveRecordMiddleware` (2.1), two `W1000` per use, in 14 samples:

`activerecord_restful_crud`, `articles_crud_server`, `avoid_mid_air_collisions_sample`,
`instant_search_with_htmx_and_templatepro` (BooksSearch), `master_details`,
`middleware_activerecord`, `middleware_oidc_docker`, `services_injection`,
`simple_api_using_mvcactiverecord`, `simple_api_using_mvcactiverecord_with_injection`,
`simple_api_using_mvcactiverecord_with_version`, `simple_api_using_repository_with_injection`,
`streamed_array_writer`, `validation_vs_storage_demo`.

No warning or hint comes from the units `MVCFramework.ActiveRecord*`, `MVCFramework.Repository`,
`MVCFramework.Filters.ActiveRecord`, `MVCFramework.SQLGenerators.*` or `MVCFramework.RQL.*`
themselves.

---

## 7. Checklist

1. Classes implementing `IMVCEntityProcessor`: `id: Integer` becomes `id: string` in `GetEntity`,
   `UpdateEntity`, `DeleteEntity` (1.1).
2. Descendants of `TMVCActiveRecordController` that override those three: same change (1.2).
3. Overrides of `Refresh`: `function Refresh(const RaiseExceptionIfNotFound: Boolean = True): Boolean; override;` (1.3).
4. Every `Refresh` call where the row may be missing or the key unset: use `Refresh(False)` and test
   the result, or let `EMVCActiveRecordNotFound` go (1.4).
5. Overrides and calls of `Assign`: it now copies the key and every mapped field (1.5).
6. `TMVCActiveRecordMiddleware` and `UseDatabaseSessionMiddleware`: move to `ActiveRecordHTTPFilter`
   and `DatabaseSessionHTTPFilter` (2.1).
7. Rebuild and read the warnings: `W1000` (2.1), `W1010` on `OnValidate` (2.2).
8. Clients of your JSON: GUIDs without braces, zero dates not `null` (2.3).
9. SQL Server tables with a non-`IDENTITY` key marked `foAutoGenerated` (2.6).
10. Custom SQL generators: nothing to do for single-column keys; override the `TMVCTableMap`
    overloads only to support composite keys (2.10).
11. Read the log after the first run: authorization warning of the ActiveRecord controller, RQL on
    unmapped fields (2.4).
