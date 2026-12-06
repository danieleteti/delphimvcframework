// ***************************************************************************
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

unit OpenAPI3FormBodyTestsU;

// The native OpenAPI 3.1 emitter: form fields and uploads as a form requestBody
// (urlencoded / multipart), not as JSON bodies or query parameters; the MVCSwag*
// attributes of controller actions; operationId unique in the document.

interface

uses
  DUnitX.TestFramework,
  JsonDataObjects,
  MVCFramework,
  MVCFramework.Commons,
  MVCFramework.MinimalAPI,
  MVCFramework.Swagger.Commons,
  System.Generics.Collections;

type
  TOAFormRecord = record
    [MVCFromContentField('name')]
    Name: string;
    [MVCFromContentField('tag')]
    Tags: TArray<string>;
  end;

  TOAFormWithFileRecord = record
    [MVCFromContentField('title')]
    Title: string;
    [MVCFromFile('attachment')]
    Doc: TMVCFormFile;
  end;

  [MVCPath('/ctrl')]
  TOAFormController = class(TMVCController)
  public
    [MVCPath('/form')]
    [MVCHTTPMethod([httpPOST])]
    function Save(const [MVCFromContentField('firstName')] FirstName: string;
      const [MVCFromContentField('lastName')] LastName: string): string;
  end;

  TOAModel = class
  private
    fName: string;
  public
    property Name: string read fName write fName;
  end;

  TOAModels = TObjectList<TOAModel>;

  [MVCPath('/swag')]
  [MVCSWAGDefaultModel(TOAModel, 'Item', 'Items')]
  TOASwagController = class(TMVCController)
  public
    // two overloads: same default operationId
    [MVCPath('/find/($Name)')]
    [MVCHTTPMethod([httpGET])]
    function Find(const Name: string): TOAModels; overload;
    [MVCPath('/find')]
    [MVCHTTPMethod([httpGET])]
    function Find(const [MVCFromQueryString('n')] N: Integer): TOAModels; overload;

    [MVCPath('/item/($ID)')]
    [MVCHTTPMethod([httpGET])]
    [MVCSwagSummary('Items,Admin', 'Get one {singularmodel}', 'getItem', True)]
    [MVCSwagParam(plPath, 'ID', 'The {singularmodel} id', ptInteger)]
    [MVCSwagResponses(200, 'The {singularmodel}', SWAGUseDefaultControllerModel)]
    function GetItem(const ID: Integer): IMVCResponse;

    [MVCPath('/items')]
    [MVCHTTPMethod([httpPOST])]
    [MVCSwagSummary('Items', 'Import', 'dupId')]
    [MVCSwagParam(plBody, 'body', 'The {pluralmodel} to import', SWAGUseDefaultControllerModel, ptArray)]
    function ImportItems: IMVCResponse;

    [MVCPath('/items2')]
    [MVCHTTPMethod([httpPOST])]
    [MVCSwagSummary('Items', 'Import again', 'dupId')]
    function ImportItems2(const [MVCFromBody] AItems: TOAModels): IMVCResponse;
  end;

  // a generic controller, like TMVCActiveRecordController: default tags/model attributes on the
  // actions, none on the controller
  [MVCPath('/generic')]
  TOAGenericController = class(TMVCController)
  public
    [MVCPath('/things')]
    [MVCHTTPMethod([httpGET])]
    [MVCSwagSummary(TSwaggerConst.USE_DEFAULT_SUMMARY_TAGS, 'List of {pluralmodel}', 'Get{pluralmodel}')]
    [MVCSwagResponses(200, 'List of {singularmodel}', SWAGUseDefaultControllerModel, True)]
    function GetThings: IMVCResponse;

    // a malformed JSON schema and a JSON array: no schema, the document is still built
    [MVCPath('/things')]
    [MVCHTTPMethod([httpPOST])]
    [MVCSwagParam(plBody, 'body', 'Bad schema', ptString, True, '', '', '{not json')]
    function PostThing: IMVCResponse;
    [MVCPath('/things')]
    [MVCHTTPMethod([httpPUT])]
    [MVCSwagParam(plBody, 'body', 'Array schema', ptString, True, '', '', '[1, 2]')]
    function PutThing: IMVCResponse;
  end;

  [TestFixture]
  TTestOpenAPI3FormBody = class
  private
    fDoc: TJsonObject;
    function RequestBody(const APath: string): TJsonObject;
  public
    [SetupFixture]
    procedure SetupFixture;
    [TearDownFixture]
    procedure TearDownFixture;
    [Test]
    procedure TestFormFileArgument_IsMultipart;
    [Test]
    procedure TestRecordContentFields_AreUrlEncodedBody;
    [Test]
    procedure TestRecordWithFileField_IsMultipart;
    [Test]
    procedure TestControllerContentFields_AreUrlEncodedBody;
    [Test]
    procedure TestOperationIds_AreUnique;
    [Test]
    procedure TestSwagSummary_TagsSummaryIdDeprecated;
    [Test]
    procedure TestSwagParam_DescribesSignatureParam;
    [Test]
    procedure TestDefaultControllerModel_IsResolved;
    [Test]
    procedure TestGenericList_IsArray;
    [Test]
    procedure TestControllerWithoutDefaults_DoesNotFailTheDocument;
  end;

implementation

uses
  System.SysUtils,
  MVCFramework.OpenAPI3,
  MVCFramework.Filters.OpenAPI;

function TOAFormController.Save(const FirstName, LastName: string): string;
begin
  Result := FirstName + ' ' + LastName;
end;

function TOAGenericController.GetThings: IMVCResponse;
begin
  Result := nil;
end;

function TOAGenericController.PostThing: IMVCResponse;
begin
  Result := nil;
end;

function TOAGenericController.PutThing: IMVCResponse;
begin
  Result := nil;
end;

function TOASwagController.Find(const Name: string): TOAModels;
begin
  Result := nil;
end;

function TOASwagController.Find(const N: Integer): TOAModels;
begin
  Result := nil;
end;

function TOASwagController.GetItem(const ID: Integer): IMVCResponse;
begin
  Result := nil;
end;

function TOASwagController.ImportItems: IMVCResponse;
begin
  Result := nil;
end;

function TOASwagController.ImportItems2(const AItems: TOAModels): IMVCResponse;
begin
  Result := nil;
end;

procedure TTestOpenAPI3FormBody.SetupFixture;
var
  lEngine: TMVCEngine;
  lInfo: TMVCOpenAPIInfo;
begin
  lEngine := TMVCEngine.Create;
  try
    lEngine.AddController(TOAFormController);
    lEngine.AddController(TOASwagController);
    lEngine.AddController(TOAGenericController);
    lEngine.Root.MapPost<TMVCFormFile>('/upload',
      function(F: TMVCFormFile): IMVCResponse
      begin
        Result := nil;
      end);
    lEngine.Root.MapPost<TOAFormRecord>('/form',
      function(R: TOAFormRecord): IMVCResponse
      begin
        Result := nil;
      end);
    lEngine.Root.MapPost<TOAFormWithFileRecord>('/form-file',
      function(R: TOAFormWithFileRecord): IMVCResponse
      begin
        Result := nil;
      end);
    lInfo := Default(TMVCOpenAPIInfo);
    lInfo.Title := 'test';
    lInfo.Version := '1';
    fDoc := TJsonObject.Parse(OpenAPIDocumentJSON(lEngine, lInfo, [])) as TJsonObject;
  finally
    lEngine.Free;
  end;
end;

procedure TTestOpenAPI3FormBody.TearDownFixture;
begin
  fDoc.Free;
end;

function TTestOpenAPI3FormBody.RequestBody(const APath: string): TJsonObject;
begin
  Result := fDoc.O['paths'].O[APath].O['post'].O['requestBody'];
end;

procedure TTestOpenAPI3FormBody.TestFormFileArgument_IsMultipart;
var
  lContent, lFile: TJsonObject;
begin
  lContent := RequestBody('/upload').O['content'];
  Assert.IsFalse(lContent.Contains('application/json'));
  lFile := lContent.O['multipart/form-data'].O['schema'].O['properties'].O['file'];
  Assert.AreEqual('string', lFile.S['type']);
  Assert.AreEqual('binary', lFile.S['format']);
end;

procedure TTestOpenAPI3FormBody.TestRecordContentFields_AreUrlEncodedBody;
var
  lProps: TJsonObject;
begin
  Assert.AreEqual(0, fDoc.O['paths'].O['/form'].O['post'].A['parameters'].Count,
    'form fields must not be published as query parameters');
  lProps := RequestBody('/form').O['content'].O['application/x-www-form-urlencoded']
    .O['schema'].O['properties'];
  Assert.AreEqual('string', lProps.O['name'].S['type']);
  Assert.AreEqual('array', lProps.O['tag'].S['type']);
end;

procedure TTestOpenAPI3FormBody.TestRecordWithFileField_IsMultipart;
var
  lContent, lProps: TJsonObject;
begin
  lContent := RequestBody('/form-file').O['content'];
  Assert.IsFalse(lContent.Contains('application/x-www-form-urlencoded'));
  lProps := lContent.O['multipart/form-data'].O['schema'].O['properties'];
  Assert.AreEqual('string', lProps.O['title'].S['type']);
  Assert.AreEqual('binary', lProps.O['attachment'].S['format']);
end;

procedure TTestOpenAPI3FormBody.TestControllerContentFields_AreUrlEncodedBody;
var
  lProps: TJsonObject;
begin
  Assert.AreEqual(0, fDoc.O['paths'].O['/ctrl/form'].O['post'].A['parameters'].Count,
    'form fields must not be published as query parameters');
  lProps := RequestBody('/ctrl/form').O['content'].O['application/x-www-form-urlencoded']
    .O['schema'].O['properties'];
  Assert.AreEqual('string', lProps.O['firstName'].S['type']);
  Assert.AreEqual('string', lProps.O['lastName'].S['type']);
end;

procedure TTestOpenAPI3FormBody.TestOperationIds_AreUnique;
var
  lIds: TList<string>;
  I, J: Integer;
  lPathItem: TJsonObject;
begin
  lIds := TList<string>.Create;
  try
    for I := 0 to fDoc.O['paths'].Count - 1 do
    begin
      lPathItem := fDoc.O['paths'].Items[I].ObjectValue;
      for J := 0 to lPathItem.Count - 1 do
      begin
        Assert.IsFalse(lIds.Contains(lPathItem.Items[J].ObjectValue.S['operationId']),
          'duplicate operationId ' + lPathItem.Items[J].ObjectValue.S['operationId']);
        lIds.Add(lPathItem.Items[J].ObjectValue.S['operationId']);
      end;
    end;
    // the explicit id shared by two actions: the first keeps it, the second gets a suffix
    Assert.IsTrue(lIds.Contains('dupId'));
    Assert.IsTrue(lIds.Contains('dupId_2'));
  finally
    lIds.Free;
  end;
end;

procedure TTestOpenAPI3FormBody.TestSwagSummary_TagsSummaryIdDeprecated;
var
  lOp: TJsonObject;
begin
  lOp := fDoc.O['paths'].O['/swag/item/{ID}'].O['get'];
  Assert.AreEqual('getItem', lOp.S['operationId']);
  Assert.AreEqual('Get one Item', lOp.S['summary']);
  Assert.AreEqual(2, lOp.A['tags'].Count);
  Assert.AreEqual('Items', lOp.A['tags'].S[0]);
  Assert.IsTrue(lOp.B['deprecated']);
end;

procedure TTestOpenAPI3FormBody.TestSwagParam_DescribesSignatureParam;
var
  lParams: TJsonArray;
begin
  lParams := fDoc.O['paths'].O['/swag/item/{ID}'].O['get'].A['parameters'];
  Assert.AreEqual(1, lParams.Count, 'the MVCSwagParam must not duplicate the signature parameter');
  Assert.AreEqual('The Item id', lParams.O[0].S['description']);
end;

procedure TTestOpenAPI3FormBody.TestDefaultControllerModel_IsResolved;
var
  lBody: TJsonObject;
begin
  Assert.IsFalse(fDoc.O['components'].O['schemas'].Contains('SWAGUseDefaultControllerModel'));
  Assert.AreEqual('#/components/schemas/TOAModel', fDoc.O['paths'].O['/swag/item/{ID}'].O['get']
    .O['responses'].O['200'].O['content'].O['application/json'].O['schema'].S['$ref']);
  lBody := RequestBody('/swag/items');
  Assert.AreEqual('The Items to import', lBody.S['description']);
  Assert.AreEqual('array', lBody.O['content'].O['application/json'].O['schema'].S['type']);
  Assert.AreEqual('#/components/schemas/TOAModel',
    lBody.O['content'].O['application/json'].O['schema'].O['items'].S['$ref']);
end;

procedure TTestOpenAPI3FormBody.TestControllerWithoutDefaults_DoesNotFailTheDocument;
var
  lOp: TJsonObject;
begin
  // SetupFixture built the document without raising; the operation is still there
  lOp := fDoc.O['paths'].O['/generic/things'].O['get'];
  Assert.IsFalse(lOp.Contains('tags'), 'no MVCSWAGDefaultSummaryTags: no tags');
  Assert.AreEqual('TOAGenericController_GetThings_get', lOp.S['operationId'],
    'a {pluralmodel} id with no MVCSWAGDefaultModel keeps the automatic id');
  Assert.IsFalse(lOp.Contains('summary'));
  Assert.IsTrue(lOp.O['responses'].Contains('200'));
  Assert.IsTrue(fDoc.O['paths'].O['/generic/things'].Contains('post'), 'bad JSON schema: operation still documented');
  Assert.IsTrue(fDoc.O['paths'].O['/generic/things'].Contains('put'), 'JSON array schema: operation still documented');
end;

procedure TTestOpenAPI3FormBody.TestGenericList_IsArray;
var
  lSchema: TJsonObject;
begin
  lSchema := fDoc.O['paths'].O['/swag/find'].O['get'].O['responses'].O['200']
    .O['content'].O['application/json'].O['schema'];
  Assert.AreEqual('array', lSchema.S['type']);
  Assert.AreEqual('#/components/schemas/TOAModel', lSchema.O['items'].S['$ref']);
  Assert.AreEqual('array', RequestBody('/swag/items2').O['content'].O['application/json'].O['schema'].S['type']);
end;

initialization
  TDUnitX.RegisterTestFixture(TTestOpenAPI3FormBody);

end.
