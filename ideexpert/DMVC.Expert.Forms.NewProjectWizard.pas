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
//
// This IDE expert is based off of the one included with the DUnitX
// project.  Original source by Robert Love.  Adapted by Nick Hodges and Daniele Teti.
//
// The DUnitX project is run by Vincent Parrett and can be found at:
//
// https://github.com/VSoftTechnologies/DUnitX
// ***************************************************************************

unit DMVC.Expert.Forms.NewProjectWizard;

{$I ..\sources\dmvcframework.inc}
// An IDE wizard is Windows-only: TTaskDialog / TFileOpenDialog are fine here
{$WARN SYMBOL_PLATFORM OFF}

interface

uses
  WinAPI.Windows,
  WinAPI.Messages,
  WinAPI.ShellAPI,
  System.SysUtils,
  System.Variants,
  System.Classes,
  VCL.Graphics,
  VCL.Controls,
  VCL.Forms,
  VCL.Dialogs,
  VCL.StdCtrls,
  VCL.Imaging.pngimage,
  VCL.ExtCtrls,
  VCL.ComCtrls,
  System.Actions,
  Vcl.ActnList,
  Vcl.AppEvnts,
  JsonDataObjects,
  DMVC.Expert.ExeWatchSDK;

type
  TfrmDMVCNewProject = class(TForm)
    Shape1: TShape;
    Image1: TImage;
    lblFrameworkVersion: TLabel;
    lblBook: TLabel;
    lblCopyRight: TLabel;
    Shape2: TShape;
    Image2: TImage;
    lblPATREON: TLabel;
    lblPageTitle: TLabel;
    lblPageHint: TLabel;
    pcWizard: TPageControl;
    tsAppType: TTabSheet;
    tsServer: TTabSheet;
    tsFeatures: TTabSheet;
    tsLogging: TTabSheet;
    tsOptions: TTabSheet;
    // tsLogging controls
    lblLoggingProfile: TLabel;
    rgLoggingProfile: TRadioGroup;
    gbLoggingAppenders: TGroupBox;
    lblAppenderHint: TLabel;
    chkLogConsole: TCheckBox;
    chkLogFile: TCheckBox;
    chkLogJSONL: TCheckBox;
    chkLogHTML: TCheckBox;
    chkLogODBG: TCheckBox;
    chkLogEventLog: TCheckBox;
    chkLogSyslog: TCheckBox;
    gbLoggingExeWatch: TGroupBox;
    chkLogExeWatch: TCheckBox;
    lblExeWatchHint: TLabel;
    llExeWatchSetup: TLinkLabel;
    // tsAppType controls
    rgApplicationType: TRadioGroup;
    lblAppTypeDescription: TLabel;
    gbApiStyle: TGroupBox;
    chkMinimalAPI: TCheckBox;
    lblApiStyleDescription: TLabel;
    // tsServer controls
    rgServerProtocol: TRadioGroup;
    lblServerPort: TLabel;
    edtServerPort: TEdit;
    btnTestPort: TButton;
    lblProtocolDescription: TLabel;
    lblServerEngine: TLabel;
    cbServerEngine: TComboBox;
    lblProjectName: TLabel;
    edtProjectName: TEdit;
    lblProjectFolder: TLabel;
    edtProjectFolder: TEdit;
    btnBrowseFolder: TButton;
    // tsFeatures controls
    gbControllerUnitOptions: TGroupBox;
    chkCreateIndexMethod: TCheckBox;
    chkCreateActionFiltersMethods: TCheckBox;
    chkProfileActions: TCheckBox;
    gbAdditionalFeatures: TGroupBox;
    lblSSV: TLabel;
    lblSessionType: TLabel;
    lblJSONRPCClassName: TLabel;
    cbSSV: TComboBox;
    cbSessionType: TComboBox;
    chkJSONRPC: TCheckBox;
    EdtJSONRPCClassName: TEdit;
    chkWebSocketServer: TCheckBox;
    chkServicesContainer: TCheckBox;
    GroupBox1: TGroupBox;
    Label4: TLabel;
    Bevel1: TBevel;
    Label5: TLabel;
    chkCompression: TCheckBox;
    chkAnalyticsMiddleware: TCheckBox;
    chkStaticFiles: TCheckBox;
    chkCORS: TCheckBox;
    chkTrace: TCheckBox;
    chkETAG: TCheckBox;
    chkRateLimit: TCheckBox;
    chkAPIGuard: TCheckBox;
    chkOpenAPI: TCheckBox;
    chkActiveRecord: TCheckBox;
    EdtFDConnDefFileName: TEdit;
    EdtConnDefName: TEdit;
    // tsOptions controls
    lblNameCase: TLabel;
    lblClassName: TLabel;
    lblWbModule: TLabel;
    cbNameCase: TComboBox;
    edtControllerClassName: TEdit;
    edtWebModuleName: TEdit;
    chkSqids: TCheckBox;
    chkAISkills: TCheckBox;
    chkMCP: TCheckBox;
    chkMCPStdio: TCheckBox;
    chkMCPBridge: TCheckBox;
    lblMCPDependency: TLabel;
    chkHtmx: TCheckBox;
    chkCustomConfigDotEnv: TCheckBox;
    rgJWTAlgorithm: TRadioGroup;
    lblJWTAsymmetricWarning: TLabel;
    chkCreateSubfolder: TCheckBox;
    memSummary: TMemo;
    // Buttons
    btnBack: TButton;
    btnNext: TButton;
    btnFinish: TButton;
    btnCancel: TButton;
    ApplicationEvents: TApplicationEvents;
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure Image1Click(Sender: TObject);
    procedure lblBookClick(Sender: TObject);
    procedure lblBookMouseEnter(Sender: TObject);
    procedure lblBookMouseLeave(Sender: TObject);
    procedure lblFrameworkVersionClick(Sender: TObject);
    procedure lblFrameworkVersionMouseEnter(Sender: TObject);
    procedure lblFrameworkVersionMouseLeave(Sender: TObject);
    procedure lblPATREONClick(Sender: TObject);
    procedure lblPATREONMouseEnter(Sender: TObject);
    procedure lblPATREONMouseLeave(Sender: TObject);
    procedure ApplicationEventsIdle(Sender: TObject; var Done: Boolean);
    procedure btnFinishClick(Sender: TObject);
    procedure btnBackClick(Sender: TObject);
    procedure btnNextClick(Sender: TObject);
    procedure btnBrowseFolderClick(Sender: TObject);
    procedure rgApplicationTypeClick(Sender: TObject);
    procedure rgServerProtocolClick(Sender: TObject);
    procedure btnTestPortClick(Sender: TObject);
    procedure chkCreateSubfolderClick(Sender: TObject);
    procedure rgLoggingProfileClick(Sender: TObject);
    procedure chkLogExeWatchClick(Sender: TObject);
    procedure llExeWatchSetupLinkClick(Sender: TObject; const Link: string; LinkType: TSysLinkType);
    procedure chkMinimalAPIClick(Sender: TObject);
  private
    fModel: TJsonObject;
    fCurrentPage: Integer;
    fIsCustomPreset: Boolean;
    fIsMinimalAPIPreset: Boolean;
    fIsMCPServerPreset: Boolean;
    fEngineChoice: Integer; // engine picked by the user, restored when ISAPI/Apache/FastCGI release the combo
    fMCPLibraryProbe: TFunc<string>;
    fMCPLibraryNote: string;
    fMCPLibraryMissing: Boolean;
    fMCPLibraryNoteReady: Boolean;
    fExeWatchSDKProbe: TFunc<TExeWatchSDK>;
    fExeWatchCheck: IExeWatchLatestCheck; // is there a newer SDK? asked once, in a thread, when the box is ticked
    fExeWatchTimer: TTimer;               // reads the answer of the thread: the thread never touches the form
    fPresetCaption: string;
    fSteps: TArray<TShape>;
    fStepLabel: TLabel;
    procedure ApplyLook;
    procedure UpdateStepIndicator;
    function MCPLibraryNote: string;
    procedure UpdateSummary;
    procedure ShowNextStepsDialog(const AProjectName: string;
      const AHints: TArray<string>);
    function GetControllerClassName: string;
    function GetWebModuleClassName: string;
    function GetServerPort: Integer;
    function GetCreateJSONRPCInterface: boolean;
    function GetJSONRPCClassName: String;
    function GetBaseFolder: string;
    function GetProjectName: string;
    function GetProjectFolder: string;
    procedure UpdateProjectNameHint;
    procedure UpdateWebModuleVisibility;
    procedure UpdateMCPControls;
    procedure UpdateExeWatchHint;
    procedure ShowExeWatchSetupLink(const AText, AURL: string);
    procedure ExeWatchTimerTick(Sender: TObject);
    function HasEngineConfig: Boolean;
    procedure NavigateToPage(APageIndex: Integer);
    function GetPageCount: Integer;
    function MapPageIndex(AVisualIndex: Integer): Integer;
    function ValidateCurrentPage: Boolean;
  public
    property ControllerClassName: string read GetControllerClassName;
    property WebModuleClassName: string read GetWebModuleClassName;
    property ProjectName: string read GetProjectName;
    property ProjectFolder: string read GetProjectFolder;
    procedure SetCustomMode(AIsCustom: Boolean);
    procedure SetMinimalAPIMode(AEnabled: Boolean);
    /// The "MCP Server" preset: the MCP server is the typology (locked on) and
    /// the program has no controller
    procedure SetMCPServerMode(AEnabled: Boolean);
    /// Tells whether mcp-server-delphi is where the IDE will find it: '' when it is,
    /// otherwise what to tell the user. Not set (the standalone test): the notice
    /// states the requirement without checking it.
    property MCPLibraryProbe: TFunc<string> read fMCPLibraryProbe write fMCPLibraryProbe;
    /// Where the ExeWatch SDK is for the IDE (Location eslNotFound when it will not
    /// find it). Not set (the standalone test): the hint states the requirement
    /// without checking it.
    property ExeWatchSDKProbe: TFunc<TExeWatchSDK> read fExeWatchSDKProbe write fExeWatchSDKProbe;
    procedure SetApiStyleVisible(AVisible: Boolean);
    procedure SetPresetCaption(const ACaption: string);
    procedure InitWizardPages;
    function GetConfigModel: TJSONObject;
  end;

implementation

uses
  MVCFramework.Commons,
  MVCFramework.Serializer.Commons,
  System.StrUtils,
  System.IOUtils,
  DMVC.Expert.Commons,
  DMVC.Expert.MCPLibrary,
  System.TypInfo,
  Winapi.Winsock2;

{$R *.dfm}

const
  PAGE_APP_TYPE = 0;
  PAGE_SERVER   = 1;
  PAGE_FEATURES = 2;
  PAGE_LOGGING  = 3;
  PAGE_OPTIONS  = 4;

  PAGE_TITLES: array[0..4] of string = (
    'Application Type',
    'Server && Project',
    'Features',
    'Logging',
    'Project Options'
  );

  PAGE_HINTS: array[0..4] of string = (
    'Select the type of application to be created',
    'Configure the server protocol, port, and project location',
    'Select controller options, middleware, and features',
    'Choose how LoggerPro is wired and which appenders are enabled',
    'Configure naming, class names, and additional options'
  );

function IsValidDelphiIdentifier(const AName: string): Boolean;
var
  I: Integer;
  C: Char;
begin
  Result := False;
  if AName.IsEmpty then
    Exit;
  C := AName[1];
  if not CharInSet(C, ['A'..'Z', 'a'..'z', '_']) then
    Exit;
  for I := 2 to Length(AName) do
  begin
    C := AName[I];
    if not CharInSet(C, ['A'..'Z', 'a'..'z', '0'..'9', '_']) then
      Exit;
  end;
  Result := True;
end;

{ Navigation }

function TfrmDMVCNewProject.GetPageCount: Integer;
begin
  if fIsCustomPreset then
    Result := 5
  else
    Result := 4;
end;

function TfrmDMVCNewProject.MapPageIndex(AVisualIndex: Integer): Integer;
begin
  if fIsCustomPreset then
    Result := AVisualIndex
  else
  begin
    case AVisualIndex of
      0: Result := PAGE_APP_TYPE;
      1: Result := PAGE_SERVER;
      2: Result := PAGE_LOGGING;
    else
      Result := PAGE_OPTIONS;
    end;
  end;
end;

procedure TfrmDMVCNewProject.NavigateToPage(APageIndex: Integer);
var
  LActualPage: Integer;
  LIsLast, LIsFirst: Boolean;
  LPages: array[0..4] of TTabSheet;
begin
  LPages[0] := tsAppType;
  LPages[1] := tsServer;
  LPages[2] := tsFeatures;
  LPages[3] := tsLogging;
  LPages[4] := tsOptions;

  fCurrentPage := APageIndex;
  LActualPage := MapPageIndex(APageIndex);
  LIsFirst := (APageIndex = 0);
  LIsLast := (APageIndex = GetPageCount - 1);

  pcWizard.ActivePage := LPages[LActualPage];

  lblPageTitle.Caption := PAGE_TITLES[LActualPage];
  lblPageHint.Caption := PAGE_HINTS[LActualPage];

  if fPresetCaption <> '' then
    Caption := Format('DMVCFramework :: %s (%d of %d)',
      [fPresetCaption, APageIndex + 1, GetPageCount])
  else
    Caption := Format('DMVCFramework :: New Project Wizard (%d of %d)',
      [APageIndex + 1, GetPageCount]);

  // Update summary on the last page
  if LIsLast then
    UpdateSummary;

  UpdateStepIndicator;
  btnBack.Enabled := not LIsFirst;
  btnNext.Enabled := not LIsLast;
  btnFinish.Enabled := LIsLast;
  if LIsLast then
    btnFinish.Default := True
  else
    btnNext.Default := True;
end;

function TfrmDMVCNewProject.ValidateCurrentPage: Boolean;
var
  LActualPage: Integer;
  lProjectName: string;
  lPort: Integer;
  lPortText: string;
  lHasAppender: Boolean;
begin
  Result := True;
  LActualPage := MapPageIndex(fCurrentPage);

  case LActualPage of
    PAGE_SERVER:
    begin
      // Validate port
      lPortText := Trim(edtServerPort.Text);
      if lPortText.IsEmpty or not TryStrToInt(lPortText, lPort) or (lPort < 1) or (lPort > 65534) then
      begin
        ShowMessage('Please enter a valid port number (1-65534).');
        edtServerPort.SetFocus;
        Result := False;
        Exit;
      end;

      // Validate project name
      lProjectName := Trim(edtProjectName.Text);
      if lProjectName.IsEmpty then
        lProjectName := 'MyDMVCProject';
      if not IsValidDelphiIdentifier(lProjectName) then
      begin
        ShowMessage('Project name must be a valid Delphi identifier:' + sLineBreak +
          '- Start with a letter or underscore' + sLineBreak +
          '- Contain only letters, digits, and underscores' + sLineBreak +
          '- No spaces or special characters');
        edtProjectName.SetFocus;
        Result := False;
      end;
    end;

    PAGE_LOGGING:
    begin
      // Disabled profile doesn't need appenders. Fluent and JSON profiles need
      // at least one: LoggerPro.Build raises ELoggerPro otherwise. ExeWatch is
      // itself an appender (wired via WithExeWatch), so it counts toward the
      // minimum on its own.
      if rgLoggingProfile.ItemIndex <> 2 then
      begin
        lHasAppender := chkLogConsole.Checked or chkLogFile.Checked or
          chkLogJSONL.Checked or chkLogHTML.Checked or chkLogODBG.Checked or
          chkLogEventLog.Checked or chkLogSyslog.Checked or
          chkLogExeWatch.Checked;
        if not lHasAppender then
        begin
          ShowMessage('Select at least one appender (ExeWatch counts), or ' +
            'switch the profile to "Disabled" if you want the generated ' +
            'project to produce no log output.');
          Result := False;
        end;
      end;
    end;
  end;
end;

procedure TfrmDMVCNewProject.btnBackClick(Sender: TObject);
begin
  if fCurrentPage > 0 then
    NavigateToPage(fCurrentPage - 1);
end;

procedure TfrmDMVCNewProject.btnNextClick(Sender: TObject);
begin
  if ValidateCurrentPage then
    if fCurrentPage < GetPageCount - 1 then
      NavigateToPage(fCurrentPage + 1);
end;

procedure TfrmDMVCNewProject.SetCustomMode(AIsCustom: Boolean);
begin
  fIsCustomPreset := AIsCustom;
end;

procedure TfrmDMVCNewProject.SetApiStyleVisible(AVisible: Boolean);
begin
  // Toggle the entire "API Style" group box (caption + descriptive label +
  // chkMinimalAPI checkbox). Hiding only chkMinimalAPI leaves an empty
  // labelled group on the page — call this from preset Apply procs instead.
  gbApiStyle.Visible := AVisible;
  chkMinimalAPI.Visible := AVisible;
end;

procedure TfrmDMVCNewProject.SetMinimalAPIMode(AEnabled: Boolean);
begin
  fIsMinimalAPIPreset := AEnabled;
  if AEnabled then
  begin
    // Lock the routing model: Minimal API is the typology (Routes.RootU.pas).
    chkMinimalAPI.Checked := True;
    chkMinimalAPI.Enabled := False;
    // Hide controls with no meaning when no controller class is generated —
    // each edit together with its caption label.
    edtControllerClassName.Visible := False;
    lblClassName.Visible := False;
    chkCreateIndexMethod.Visible := False;
    chkCreateActionFiltersMethods.Visible := False;
    chkProfileActions.Visible := False;
    chkJSONRPC.Visible := False;
    EdtJSONRPCClassName.Visible := False;
    lblJSONRPCClassName.Visible := False;
  end
  else
  begin
    chkMinimalAPI.Enabled := True;
    edtControllerClassName.Visible := True;
    lblClassName.Visible := True;
    chkCreateIndexMethod.Visible := True;
    chkCreateActionFiltersMethods.Visible := True;
    chkProfileActions.Visible := True;
    chkJSONRPC.Visible := True;
    EdtJSONRPCClassName.Visible := True;
    lblJSONRPCClassName.Visible := True;
  end;
  UpdateWebModuleVisibility;
end;

procedure TfrmDMVCNewProject.SetMCPServerMode(AEnabled: Boolean);
begin
  fIsMCPServerPreset := AEnabled;
  if AEnabled then
  begin
    chkMCP.Checked := True;
    // no controller class is generated
    edtControllerClassName.Visible := False;
    lblClassName.Visible := False;
    // ISAPI and Apache modules have no EngineConfigU: nothing MCP to generate
    // (the two last items; the indexes of the others do not change)
    rgApplicationType.Items.Delete(3);
    rgApplicationType.Items.Delete(2);
    rgApplicationType.Height := MulDiv(rgApplicationType.Height, 5, 8);
  end;
end;

// EngineConfigU exists in the console programs (not FastCGI) and in the
// Indy Direct and HTTP.sys Windows services
function TfrmDMVCNewProject.HasEngineConfig: Boolean;
begin
  Result :=
    ((rgApplicationType.ItemIndex = 0) and (rgServerProtocol.ItemIndex <> 2)) or
    ((rgApplicationType.ItemIndex = 1) and (cbServerEngine.ItemIndex in [1, 2]));
end;

function TfrmDMVCNewProject.MCPLibraryNote: string;
var
  lWarning: string;
begin
  // the library path does not change while the wizard is open, and this runs on every idle
  if not fMCPLibraryNoteReady then
  begin
    lWarning := '';
    if Assigned(fMCPLibraryProbe) then
      lWarning := fMCPLibraryProbe();
    fMCPLibraryMissing := lWarning <> '';
    if lWarning <> '' then
      fMCPLibraryNote := 'mcp-server-delphi ' + MCP_LIBRARY_MIN_VERSION + ' or later is not in the IDE library ' +
        'path: the project will not compile until it is installed. ' + MCP_LIBRARY_URL
    else if Assigned(fMCPLibraryProbe) then
      fMCPLibraryNote := 'Uses mcp-server-delphi (found in the IDE library path): ' + MCP_LIBRARY_URL
    else
      fMCPLibraryNote := 'Needs mcp-server-delphi ' + MCP_LIBRARY_MIN_VERSION +
        ' or later in the IDE library path: ' + MCP_LIBRARY_URL;
    fMCPLibraryNoteReady := True;
  end;
  Result := fMCPLibraryNote;
end;

procedure TfrmDMVCNewProject.UpdateMCPControls;
const
  HINT_MCP = 'Publishes an MCP endpoint on /mcp (bearer token in .env; the JWT bearer middleware when the ' +
    'project has it) and generates Tools.SampleU with a sample ' +
    'tool. The project needs mcp-server-delphi 0.11.0 or later in the library path: ' +
    'https://github.com/danieleteti/mcp-server-delphi';
  HINT_MCP_OFF = 'Not available for this application type: the MCP endpoint is published in EngineConfigU, ' +
    'which ISAPI, Apache, FastCGI and WebBroker Windows service projects do not have.';
  HINT_MCP_OTHER_TYPE = 'Not available here: an MCP server is the "MCP Server" project type (or Custom Project). ' +
    'A REST, web or real-time server keeps its console and its API for its own job.';
  HINT_STDIO_OTHER_TYPE = 'Only in the "MCP Server" project type: stdio takes over the console of the program, ' +
    'which a server with an API uses for its own output.';
var
  lHasEngineConfig, lOn, lMCPAllowed: Boolean;
begin
  lHasEngineConfig := HasEngineConfig;
  // MCP belongs to the "MCP Server" type; Custom Project, where every option is visible, may add /mcp over HTTP
  lMCPAllowed := fIsMCPServerPreset or fIsCustomPreset;
  chkMCP.Enabled := lHasEngineConfig and lMCPAllowed and not fIsMCPServerPreset;
  if not lMCPAllowed then
    chkMCP.Hint := HINT_MCP_OTHER_TYPE
  else if lHasEngineConfig then
    chkMCP.Hint := HINT_MCP
  else
    chkMCP.Hint := HINT_MCP_OFF;
  lOn := chkMCP.Checked and lHasEngineConfig;

  chkMCPStdio.Enabled := lOn and fIsMCPServerPreset and (rgApplicationType.ItemIndex = 0);
  if not fIsMCPServerPreset then
  begin
    chkMCPStdio.Checked := False;
    chkMCPStdio.Hint := HINT_STDIO_OTHER_TYPE;
  end
  else if (rgApplicationType.ItemIndex = 0) or not lOn then
    chkMCPStdio.Hint := 'The same executable started with "--transport stdio" talks MCP on stdin/stdout, ' +
      'the way Claude Code and Claude Desktop launch a local server. Generates bin\.mcp.json and ' +
      'bin\opencode.json: develop from the project folder, use the server from a client started in bin\. ' +
      'In this mode no HTTP server runs and ConfigureEngine is not called.'
  else
    chkMCPStdio.Hint := 'Not available: a Windows service has no stdin/stdout.';

  // every MCP option generates code that uses mcp-server-delphi: say so as soon as one is on
  lblMCPDependency.Visible := (lOn or (fIsMCPServerPreset and lHasEngineConfig));
  if lblMCPDependency.Visible then
  begin
    lblMCPDependency.Caption := MCPLibraryNote;
    if fMCPLibraryMissing then
      lblMCPDependency.Font.Color := clMaroon
    else
      lblMCPDependency.Font.Color := clGrayText;
  end;

  chkMCPBridge.Enabled := lOn and not fIsMCPServerPreset and not chkMinimalAPI.Checked and
    (rgServerProtocol.ItemIndex = 0);
  if fIsMCPServerPreset then
    chkMCPBridge.Hint := 'Not available: this project has no REST controllers.'
  else if chkMinimalAPI.Checked then
    chkMCPBridge.Hint := 'Not available: the bridge reads controllers, not Minimal API routes.'
  else if rgServerProtocol.ItemIndex <> 0 then
    chkMCPBridge.Hint := 'Not available with HTTPS: the bridge calls the API over plain HTTP on localhost.'
  else
    chkMCPBridge.Hint := 'Each REST action (DELETE excluded) becomes an MCP tool that calls this server over ' +
      'HTTP. For trying an API out, not for production. Not available over the stdio transport.';
end;

procedure TfrmDMVCNewProject.UpdateWebModuleVisibility;
var
  lShow: Boolean;
begin
  // WebModule class name only matters for WebBroker-based projects
  // (cbServerEngine.ItemIndex = 0). Indy Direct (1) and HTTP.sys (2)
  // do not generate a TWebModule. Hidden in Minimal-API mode regardless.
  lShow := (not fIsMinimalAPIPreset) and (cbServerEngine.ItemIndex = 0);
  edtWebModuleName.Visible := lShow;
  lblWbModule.Visible := lShow;
end;

const
  // brand amber and the neutral greys of the generated web apps' style.css
  CLR_ACCENT = TColor($0024BFFB);
  CLR_INK    = TColor($00372A1F);
  CLR_RULE   = TColor($00EBE7E5);
  CLR_IDLE   = TColor($00DBD5D1);

procedure TfrmDMVCNewProject.ApplyLook;
var
  lAccent, lRule: TShape;
begin
  // header: white band, then an amber rule that separates it from the page
  lAccent := TShape.Create(Self);
  lAccent.Parent := Self;
  lAccent.SetBounds(0, Shape1.Height, ClientWidth, 3);
  lAccent.Anchors := [akLeft, akTop, akRight];
  lAccent.Brush.Color := CLR_ACCENT;
  lAccent.Pen.Style := psClear;
  Shape2.Pen.Color := CLR_IDLE;
  lblPageTitle.Font.Color := CLR_INK;

  // footer: a hairline above the buttons
  lRule := TShape.Create(Self);
  lRule.Parent := Self;
  lRule.SetBounds(0, btnBack.Top - 11, ClientWidth, 1);
  lRule.Anchors := [akLeft, akRight, akBottom];
  lRule.Brush.Color := CLR_RULE;
  lRule.Pen.Style := psClear;

  // "Step n of m" with one pill per page, right-aligned on the title line
  fStepLabel := TLabel.Create(Self);
  fStepLabel.Parent := Self;
  fStepLabel.Alignment := taRightJustify;
  fStepLabel.AutoSize := False;
  fStepLabel.SetBounds(ClientWidth - 24 - 160, lblPageTitle.Top + 2, 160, 16);
  fStepLabel.Anchors := [akTop, akRight];
  fStepLabel.Font.Color := lblPageHint.Font.Color;

  btnNext.Font.Style := [fsBold];
  btnFinish.Font.Style := [fsBold];
  Shape1.SendToBack;
end;

procedure TfrmDMVCNewProject.UpdateStepIndicator;
const
  PILL_W = 26;
  PILL_H = 5;
  PILL_GAP = 4;
var
  lCount, I, lLeft: Integer;
begin
  lCount := GetPageCount;
  if Length(fSteps) <> lCount then
  begin
    for I := 0 to High(fSteps) do
      fSteps[I].Free;
    SetLength(fSteps, lCount);
    lLeft := ClientWidth - 24 - lCount * PILL_W - (lCount - 1) * PILL_GAP;
    for I := 0 to lCount - 1 do
    begin
      fSteps[I] := TShape.Create(Self);
      fSteps[I].Parent := Self;
      fSteps[I].Shape := stRoundRect;
      fSteps[I].Pen.Style := psClear;
      fSteps[I].Anchors := [akTop, akRight];
      fSteps[I].SetBounds(lLeft + I * (PILL_W + PILL_GAP), lblPageTitle.Top + 24, PILL_W, PILL_H);
    end;
  end;
  for I := 0 to lCount - 1 do
    if I < fCurrentPage then
      fSteps[I].Brush.Color := CLR_INK
    else if I = fCurrentPage then
      fSteps[I].Brush.Color := CLR_ACCENT
    else
      fSteps[I].Brush.Color := CLR_IDLE;
  fStepLabel.Caption := Format('Step %d of %d', [fCurrentPage + 1, lCount]);
end;

procedure TfrmDMVCNewProject.InitWizardPages;
begin
  UpdateExeWatchHint; // the probe is set after the form is created
  NavigateToPage(0);
end;

{ Form events }

procedure TfrmDMVCNewProject.FormCreate(Sender: TObject);
var
  lDefaultProjectsFolder: string;
begin
  edtControllerClassName.TextHint := TDefaultValues.sDefaultControllerName;
  edtWebModuleName.TextHint := TDefaultValues.sDefaultWebModuleName;
  edtServerPort.TextHint := TDefaultValues.sDefaultServerPort;
  cbServerEngine.ItemIndex := 1; // Indy Direct, whatever the DFM streaming order left
  fEngineChoice := 1;
  lblFrameworkVersion.Caption := 'dmvcframework-' + DMVCFRAMEWORK_VERSION;
  chkJSONRPC.Checked := False;
  EdtJSONRPCClassName.TextHint := 'TMyJSONRPCService';
  chkWebSocketServer.Checked := False;
  lblCopyRight.Caption := TMVCConstants.COPYRIGHT;
  fModel := TJsonObject.Create;
  fIsCustomPreset := False;
  fIsMinimalAPIPreset := False;

  lDefaultProjectsFolder := TPath.Combine(
    TPath.GetDocumentsPath,
    'Embarcadero\Studio\Projects');
  if not TDirectory.Exists(lDefaultProjectsFolder) then
    lDefaultProjectsFolder := TPath.GetHomePath;
  edtProjectFolder.Text := lDefaultProjectsFolder;
  edtProjectFolder.TextHint := lDefaultProjectsFolder;

  UpdateProjectNameHint;
  UpdateWebModuleVisibility;
  fExeWatchTimer := TTimer.Create(Self);
  fExeWatchTimer.Enabled := False;
  fExeWatchTimer.Interval := 300;
  fExeWatchTimer.OnTimer := ExeWatchTimerTick;
  UpdateExeWatchHint; // the box is off: a text that needs no probe
  ApplyLook;

  {$IF not Defined(FASTCGI)}
  rgServerProtocol.Items.Delete(rgServerProtocol.Items.Count-1);
  rgServerProtocol.ItemIndex := 0;
  {$ENDIF}
end;

procedure TfrmDMVCNewProject.FormDestroy(Sender: TObject);
begin
  fModel.Free;
end;

procedure TfrmDMVCNewProject.ApplicationEventsIdle(Sender: TObject;
  var Done: Boolean);
  procedure SyncServerPort(const aPort: String);
  begin
    if String(edtServerPort.Text).IsEmpty or (edtServerPort.Text = edtServerPort.TextHint) then
    begin
      edtServerPort.Text := aPort;
      edtServerPort.TextHint := aPort;
    end;
  end;
begin
  EdtFDConnDefFileName.Enabled := chkActiveRecord.Checked;
  EdtConnDefName.Enabled := chkActiveRecord.Checked;
  EdtJSONRPCClassName.Enabled := chkJSONRPC.Checked;
  chkProfileActions.Enabled := chkCreateIndexMethod.Checked;
  if not chkProfileActions.Enabled then
    chkProfileActions.Checked := False;
  case rgServerProtocol.ItemIndex of
    0: begin
         lblServerPort.Caption := 'HTTP Server Port';
         SyncServerPort('8080');
       end;
    1: begin
         lblServerPort.Caption := 'HTTPS Server Port';
         SyncServerPort('443');
       end;
    2: begin
         lblServerPort.Caption := 'FastCGI Server Port';
         SyncServerPort('9000');
       end;
  end;

  // ISAPI/Apache: library hosted by IIS or Apache. Force WebBroker, no protocol/port,
  // no listening socket → no WebSocket. Web server fronts everything.
  if (rgApplicationType.ItemIndex = 2) or (rgApplicationType.ItemIndex = 3) then
  begin
    if cbServerEngine.Enabled then
      fEngineChoice := cbServerEngine.ItemIndex;
    cbServerEngine.ItemIndex := 0; // WebBroker
    cbServerEngine.Enabled := False;
    lblServerEngine.Enabled := False;
    rgServerProtocol.Enabled := False;
    edtServerPort.Enabled := False;
    btnTestPort.Enabled := False;
    lblServerPort.Enabled := False;
    chkWebSocketServer.Checked := False;
    chkWebSocketServer.Enabled := False;
    if rgApplicationType.ItemIndex = 2 then
      lblProtocolDescription.Caption :=
        'ISAPI library (.dll) hosted by IIS. Web server handles transport, ' +
        'TLS and connections. WebSocket not supported.'
    else
      lblProtocolDescription.Caption :=
        'Apache 2.4 module (.dll on Windows, .so on Linux) loaded via ' +
        'LoadModule + SetHandler. Apache 2.2 and earlier are NOT supported. ' +
        'Web server handles transport, TLS and connections. WebSocket not supported.';
  end
  // FastCGI requires WebBroker (forces engine + disables combo)
  else if rgServerProtocol.ItemIndex = 2 then
  begin
    if cbServerEngine.Enabled then
      fEngineChoice := cbServerEngine.ItemIndex;
    cbServerEngine.ItemIndex := 0; // WebBroker
    cbServerEngine.Enabled := False;
    lblServerEngine.Enabled := False;
    rgServerProtocol.Enabled := True;
    edtServerPort.Enabled := True;
    btnTestPort.Enabled := True;
    lblServerPort.Enabled := True;
    chkWebSocketServer.Enabled := True;
    lblProtocolDescription.Caption :=
      'FastCGI deployment behind a web server. Requires WebBroker engine.';
  end
  else
  begin
    rgServerProtocol.Enabled := True;
    edtServerPort.Enabled := True;
    btnTestPort.Enabled := True;
    lblServerPort.Enabled := True;
    if not cbServerEngine.Enabled then
      cbServerEngine.ItemIndex := fEngineChoice;
    cbServerEngine.Enabled := True;
    lblServerEngine.Enabled := True;
    case cbServerEngine.ItemIndex of
      1: begin // Indy Direct: HTTPS uses TaurusTLS
           if rgServerProtocol.ItemIndex = 1 then
             lblProtocolDescription.Caption :=
               'Indy Direct. HTTPS requires TaurusTLS with OpenSSL 3.x and certificate files.'
           else
             lblProtocolDescription.Caption :=
               'Indy Direct: standalone Indy server, no WebBroker.';
           chkWebSocketServer.Enabled := True;
         end;
      2: begin // HTTP.sys: no WebSocket, Windows-only; HTTPS via kernel
           chkWebSocketServer.Checked := False;
           chkWebSocketServer.Enabled := False;
           if rgServerProtocol.ItemIndex = 1 then
             lblProtocolDescription.Caption :=
               'HTTP.sys kernel-mode (IOCP). HTTPS handled by Windows kernel via ' +
               'netsh http add sslcert. WebSocket not supported.'
           else
             lblProtocolDescription.Caption :=
               'HTTP.sys: Windows kernel-mode HTTP server (IOCP). WebSocket not supported.';
         end;
    else
      // WebBroker: all features enabled; HTTPS uses TaurusTLS
      chkWebSocketServer.Enabled := True;
      case rgServerProtocol.ItemIndex of
        0: lblProtocolDescription.Caption :=
             'WebBroker (Indy bridge). Standard HTTP server.';
        1: lblProtocolDescription.Caption :=
             'WebBroker (Indy bridge). HTTPS requires TaurusTLS with OpenSSL 3.x ' +
             'and certificate files.';
      end;
    end;
  end;

  // RS256 (asymmetric) requires extra runtime deps — show the warning
  // only when that algorithm is selected.
  lblJWTAsymmetricWarning.Visible := rgJWTAlgorithm.ItemIndex = 2;
  lblJWTAsymmetricWarning.Enabled := rgJWTAlgorithm.ItemIndex = 2;

  UpdateWebModuleVisibility;
  UpdateMCPControls;
end;

procedure TfrmDMVCNewProject.btnFinishClick(Sender: TObject);
var
  lHints: TArray<String>;
  lProjectFolder: string;
  lProjectName: string;
begin
  lProjectName := Trim(edtProjectName.Text);
  if lProjectName.IsEmpty then
    lProjectName := 'MyDMVCProject';

  if not IsValidDelphiIdentifier(lProjectName) then
  begin
    ShowMessage('Project name must be a valid Delphi identifier:' + sLineBreak +
      '- Start with a letter or underscore' + sLineBreak +
      '- Contain only letters, digits, and underscores' + sLineBreak +
      '- No spaces or special characters');
    ModalResult := mrNone;
    edtProjectName.SetFocus;
    Exit;
  end;

  UpdateMCPControls;
  if fIsMCPServerPreset and not HasEngineConfig then
  begin
    ShowMessage('An MCP server needs a console application (not FastCGI), or a Windows service ' +
      'on Indy Direct or HTTP.sys.' + sLineBreak + sLineBreak +
      'Change the application type or the server engine, or pick another project type.');
    ModalResult := mrNone;
    Exit;
  end;

  lProjectFolder := GetProjectFolder;
  if TDirectory.Exists(lProjectFolder) then
  begin
    if (Length(TDirectory.GetFiles(lProjectFolder)) > 0) or
       (Length(TDirectory.GetDirectories(lProjectFolder)) > 0) then
    begin
      if MessageDlg('The project folder already exists and is not empty. Continue?',
        mtConfirmation, [mbYes, mbNo], 0) <> mrYes then
      begin
        ModalResult := mrNone;
        Exit;
      end;
    end;
  end;

  lHints := [];
  if chkActiveRecord.Checked then
    lHints := lHints + ['- Include required FireDAC units in your project'];
  // TaurusTLS only needed for HTTPS with WebBroker or Indy Direct
  // HTTP.sys delegates TLS to the Windows kernel (netsh http add sslcert)
  // ISAPI/Apache: TLS is handled by the front-end web server
  if (rgApplicationType.ItemIndex < 2)
    and (rgServerProtocol.ItemIndex = 1) and (cbServerEngine.ItemIndex <> 2) then
    lHints := lHints + ['- Install TaurusTLS from GetIT or directly from github (https://github.com/TaurusTLS-Developers/TaurusTLS)'];
  if (rgApplicationType.ItemIndex < 2)
    and (rgServerProtocol.ItemIndex = 1) and (cbServerEngine.ItemIndex = 2) then
    lHints := lHints + ['- HTTP.sys HTTPS: bind certificate to port via "netsh http add sslcert ipport=0.0.0.0:PORT certhash=THUMBPRINT appid={GUID}"'];
  if rgApplicationType.ItemIndex = 2 then
    lHints := lHints + [
      '- Deploy the .dll into IIS as an ISAPI extension',
      '- Set Application Pool to "No Managed Code", Enable 32-bit Apps if Win32 build',
      '- Allow ISAPI extension in IIS Handler Mappings'];
  if rgApplicationType.ItemIndex = 3 then
    lHints := lHints + [
      '- Apache 2.4 only (Apache 2.2 and earlier are NOT supported)',
      '- Builds for Windows (.dll) and Linux (.so)',
      '- Copy the binary into Apache modules folder',
      '- Add to httpd.conf:    LoadModule dmvc_module modules/<your.dll/.so>',
      '- Add a <Location ...>  SetHandler mod_dmvc-handler  </Location> block'];
  if Length(lHints) > 0 then
    ShowNextStepsDialog(lProjectName, lHints);
end;

procedure TfrmDMVCNewProject.ShowNextStepsDialog(const AProjectName: string;
  const AHints: TArray<string>);
var
  LDlg: TTaskDialog;
  I: Integer;
  LContent: string;
  LLine: string;
begin
  // Uses VCL's native TTaskDialog: DPI-safe, system-styled, and avoids the
  // layout fragility of a hand-rolled form (label auto-sizing at HiDPI was
  // pushing the title over the subtitle on the custom dialog).
  LDlg := TTaskDialog.Create(nil);
  try
    LDlg.Caption := 'DelphiMVCFramework Wizard';
    LDlg.Title := Format('Project "%s" created', [AProjectName]);
    LDlg.MainIcon := tdiInformation;
    LDlg.CommonButtons := [tcbOk];
    LDlg.DefaultButton := tcbOk;
    LDlg.Flags := [tfAllowDialogCancellation]; // no tfSizeToContent: missing in 10.2 Tokyo

    LContent := 'Before deploying remember to:';
    for I := 0 to High(AHints) do
    begin
      LLine := AHints[I];
      if LLine.StartsWith('- ') then
        LLine := #$2022 + ' ' + LLine.Substring(2);
      LContent := LContent + sLineBreak + sLineBreak + LLine;
    end;
    LDlg.Text := LContent;

    LDlg.Execute;
  finally
    LDlg.Free;
  end;
end;

{ Property getters }

function TfrmDMVCNewProject.GetControllerClassName: string;
begin
  if Trim(edtControllerClassName.Text) = '' then
    Result := TDefaultValues.sDefaultControllerName
  else
    Result := Trim(edtControllerClassName.Text);
end;

function TfrmDMVCNewProject.GetWebModuleClassName: string;
begin
  if Trim(edtWebModuleName.Text) = '' then
    Result := TDefaultValues.sDefaultWebModuleName
  else
    Result := Trim(edtWebModuleName.Text);
end;

function TfrmDMVCNewProject.GetServerPort: Integer;
var
  lServerPort: Integer;
begin
  Result := StrToInt(TDefaultValues.sDefaultServerPort);
  if (Trim(edtServerPort.Text) <> '') and TryStrToInt(edtServerPort.Text, lServerPort) then
    if (lServerPort > 0) and (lServerPort < 65535) then
      Result := lServerPort;
end;

function TfrmDMVCNewProject.GetCreateJSONRPCInterface: boolean;
begin
  Result := chkJSONRPC.Checked;
end;

function TfrmDMVCNewProject.GetJSONRPCClassName: String;
begin
  if GetCreateJSONRPCInterface then
  begin
    Result := EdtJSONRPCClassName.Text;
    if Result.IsEmpty then
      Result := EdtJSONRPCClassName.TextHint;
  end
  else
    Result := '';
end;

function TfrmDMVCNewProject.GetBaseFolder: string;
begin
  Result := Trim(edtProjectFolder.Text);
  if Result.IsEmpty then
  begin
    Result := TPath.Combine(TPath.GetDocumentsPath, 'Embarcadero\Studio\Projects');
    if not TDirectory.Exists(Result) then
      Result := TPath.GetHomePath;
  end;
end;

function TfrmDMVCNewProject.GetProjectName: string;
var
  LBaseFolder: string;
  LCounter: Integer;
begin
  Result := Trim(edtProjectName.Text);
  if Result.IsEmpty then
  begin
    LBaseFolder := GetBaseFolder;
    LCounter := 1;
    repeat
      Result := 'DMVCFrameworkProject' + LCounter.ToString;
      Inc(LCounter);
    until not TDirectory.Exists(TPath.Combine(LBaseFolder, Result));
  end;
end;

function TfrmDMVCNewProject.GetProjectFolder: string;
begin
  if chkCreateSubfolder.Checked then
    Result := TPath.Combine(GetBaseFolder, GetProjectName)
  else
    Result := GetBaseFolder;
end;

procedure TfrmDMVCNewProject.UpdateProjectNameHint;
var
  LBaseFolder: string;
  LCounter: Integer;
  LSuggestedName: string;
begin
  LBaseFolder := GetBaseFolder;
  LCounter := 1;
  repeat
    LSuggestedName := 'DMVCFrameworkProject' + LCounter.ToString;
    Inc(LCounter);
  until not TDirectory.Exists(TPath.Combine(LBaseFolder, LSuggestedName));
  edtProjectName.Text := LSuggestedName;
  edtProjectName.TextHint := LSuggestedName;
end;

procedure TfrmDMVCNewProject.chkCreateSubfolderClick(Sender: TObject);
begin
  if chkCreateSubfolder.Checked then
    lblProjectFolder.Caption := 'Base Folder (project created as subfolder)'
  else
    lblProjectFolder.Caption := 'Project Folder';
end;

procedure TfrmDMVCNewProject.rgLoggingProfileClick(Sender: TObject);
var
  lEnableAppenders: Boolean;
begin
  // Profile index 2 = Disabled (null logger). Disable appender selection to
  // make it obvious that the generated project produces no log output.
  lEnableAppenders := rgLoggingProfile.ItemIndex <> 2;
  gbLoggingAppenders.Enabled := lEnableAppenders;
  chkLogConsole.Enabled := lEnableAppenders;
  chkLogFile.Enabled := lEnableAppenders;
  chkLogJSONL.Enabled := lEnableAppenders;
  chkLogHTML.Enabled := lEnableAppenders;
  chkLogODBG.Enabled := lEnableAppenders;
  chkLogEventLog.Enabled := lEnableAppenders;
  chkLogSyslog.Enabled := lEnableAppenders;
  gbLoggingExeWatch.Enabled := lEnableAppenders;
  chkLogExeWatch.Enabled := lEnableAppenders;
  UpdateExeWatchHint; // where the key goes depends on the profile
end;

procedure TfrmDMVCNewProject.chkMinimalAPIClick(Sender: TObject);
begin
  // Minimal API mode emits a Routes.RootU.pas with lambda routes instead of a
  // controller class, so the controller-class options become irrelevant.
  chkCreateIndexMethod.Enabled := not chkMinimalAPI.Checked;
  chkCreateActionFiltersMethods.Enabled := not chkMinimalAPI.Checked;
  chkProfileActions.Enabled := not chkMinimalAPI.Checked;
  if chkMinimalAPI.Checked then
  begin
    chkCreateIndexMethod.Checked := False;
    chkCreateActionFiltersMethods.Checked := False;
    chkProfileActions.Checked := False;
  end;
end;

procedure TfrmDMVCNewProject.chkLogExeWatchClick(Sender: TObject);
begin
  UpdateExeWatchHint;
end;

// No dialog: the state of the SDK is said in the group itself, where the box is. The link to
// the setup is there only when the SDK is missing or older than the one ExeWatch offers.
procedure TfrmDMVCNewProject.UpdateExeWatchHint;
const
  HINT_OFF = 'Sends the log of the server to ' + EXEWATCH_URL + ', like any other appender. Needs the ExeWatch SDK and an API key.';
  HINT_KEY = 'The API key goes in .env (exewatch.apikey); without it ExeWatch stays off.';
  HINT_KEY_JSON = 'The API key goes in .env (exewatch.apikey), not in loggerpro.json (that file is committed): ' +
    'the appender is added by code after it.';
var
  lSDK: TExeWatchSDK;
  lLatest, lKeyHint: string;
begin
  if rgLoggingProfile.ItemIndex = 1 then
    lKeyHint := HINT_KEY_JSON
  else
    lKeyHint := HINT_KEY;
  lblExeWatchHint.Font.Color := clGrayText;
  llExeWatchSetup.Visible := False;
  if not chkLogExeWatch.Checked then
  begin
    lblExeWatchHint.Caption := HINT_OFF;
    Exit;
  end;
  if not Assigned(fExeWatchSDKProbe) then
  begin
    lblExeWatchHint.Caption := 'Needs the ExeWatch SDK in the IDE library path or in %' + EXEWATCH_SDK_ENV + '%. ' +
      lKeyHint;
    Exit;
  end;
  lSDK := fExeWatchSDKProbe();
  if lSDK.Location = eslNotFound then
  begin
    lblExeWatchHint.Font.Color := clMaroon;
    lblExeWatchHint.Caption := 'The ExeWatch SDK is not in the IDE library path nor in %' + EXEWATCH_SDK_ENV +
      '%: the project will not compile until it is installed. ' + lKeyHint;
    ShowExeWatchSetupLink('Download the ExeWatch setup', EXEWATCH_SETUP_URL);
    Exit;
  end;
  lblExeWatchHint.Caption := DescribeExeWatchSDK(lSDK) + '. ' + lKeyHint;
  if lSDK.Version = '' then
    Exit;
  if fExeWatchCheck = nil then
  begin
    fExeWatchCheck := StartExeWatchLatestCheck;
    fExeWatchTimer.Enabled := True;
  end
  else if fExeWatchCheck.IsDone then
  begin
    lLatest := fExeWatchCheck.Version;
    if ExeWatchVersionIsOlder(lSDK.Version, lLatest) then
    begin
      lblExeWatchHint.Caption := DescribeExeWatchSDK(lSDK) + '; version ' + lLatest + ' is available. ' + lKeyHint;
      if fExeWatchCheck.SetupURL <> '' then
        ShowExeWatchSetupLink('Download the ExeWatch setup ' + lLatest, fExeWatchCheck.SetupURL);
    end;
  end;
end;

procedure TfrmDMVCNewProject.ShowExeWatchSetupLink(const AText, AURL: string);
begin
  // the setup copies a package into the IDE: it does not run while RAD Studio is open
  llExeWatchSetup.Caption := '<a href="' + AURL + '">' + AText + '</a> (run it with RAD Studio closed, then ' +
    'start the wizard again)';
  llExeWatchSetup.Visible := True;
end;

procedure TfrmDMVCNewProject.ExeWatchTimerTick(Sender: TObject);
begin
  if Assigned(fExeWatchCheck) and fExeWatchCheck.IsDone then
  begin
    fExeWatchTimer.Enabled := False;
    UpdateExeWatchHint;
  end;
end;

procedure TfrmDMVCNewProject.llExeWatchSetupLinkClick(Sender: TObject; const Link: string; LinkType: TSysLinkType);
begin
  // only the addresses of ExeWatch itself: the text of the link comes from our code and from its server
  if Link.StartsWith(EXEWATCH_URL + '/') then
    ShellExecute(0, 'open', PChar(Link), nil, nil, SW_SHOWNORMAL);
end;

procedure TfrmDMVCNewProject.btnBrowseFolderClick(Sender: TObject);
var
  LDlg: TFileOpenDialog;
begin
  // TFileOpenDialog, not SelectDirectory: the Vista+ picker has an address bar,
  // so the path can be typed or pasted instead of hunted down in a tree.
  LDlg := TFileOpenDialog.Create(nil);
  try
    LDlg.Title := 'Select Project Folder';
    LDlg.Options := [fdoPickFolders, fdoPathMustExist, fdoForceFileSystem];
    LDlg.DefaultFolder := edtProjectFolder.Text;
    LDlg.FileName := edtProjectFolder.Text;
    if LDlg.Execute then
    begin
      edtProjectFolder.Text := LDlg.FileName;
      UpdateProjectNameHint;
    end;
  finally
    LDlg.Free;
  end;
end;

{ Link handlers }

procedure TfrmDMVCNewProject.Image1Click(Sender: TObject);
begin
  ShellExecute(0, PChar('open'),
    PChar('https://github.com/danieleteti/delphimvcframework'), nil, nil, SW_SHOW);
end;

procedure TfrmDMVCNewProject.lblBookClick(Sender: TObject);
begin
  ShellExecute(0, PChar('open'),
    PChar('https://leanpub.com/delphimvcframework'), nil, nil, SW_SHOW);
end;

procedure TfrmDMVCNewProject.lblBookMouseEnter(Sender: TObject);
begin
  lblBook.Font.Color := clHighlight;
  lblBook.Font.Style := lblBook.Font.Style + [fsUnderline];
end;

procedure TfrmDMVCNewProject.lblBookMouseLeave(Sender: TObject);
begin
  lblBook.Font.Color := Font.Color;
  lblBook.Font.Style := lblBook.Font.Style - [fsUnderline];
end;

procedure TfrmDMVCNewProject.lblFrameworkVersionClick(Sender: TObject);
begin
  ShellExecute(0, PChar('open'),
    PChar('https://github.com/danieleteti/delphimvcframework/releases/latest'), nil, nil, SW_SHOW);
end;

procedure TfrmDMVCNewProject.lblFrameworkVersionMouseEnter(Sender: TObject);
begin
  lblFrameworkVersion.Font.Color := clHighlight;
  lblFrameworkVersion.Font.Style := lblFrameworkVersion.Font.Style + [fsUnderline];
end;

procedure TfrmDMVCNewProject.lblFrameworkVersionMouseLeave(Sender: TObject);
begin
  lblFrameworkVersion.Font.Color := Font.Color;
  lblFrameworkVersion.Font.Style := lblFrameworkVersion.Font.Style - [fsUnderline];
end;

procedure TfrmDMVCNewProject.lblPATREONClick(Sender: TObject);
begin
  ShellExecute(0, PChar('open'),
    PChar('https://www.patreon.com/delphimvcframework'), nil, nil, SW_SHOW);
end;

procedure TfrmDMVCNewProject.lblPATREONMouseEnter(Sender: TObject);
begin
  lblPATREON.Font.Color := clHighlight;
  lblPATREON.Font.Style := lblPATREON.Font.Style + [fsUnderline];
end;

procedure TfrmDMVCNewProject.lblPATREONMouseLeave(Sender: TObject);
begin
  lblPATREON.Font.Color := Font.Color;
  lblPATREON.Font.Style := lblPATREON.Font.Style - [fsUnderline];
end;

procedure TfrmDMVCNewProject.rgApplicationTypeClick(Sender: TObject);
const
  APP_TYPE_DESCRIPTIONS: array[0..3] of string = (
    'Runs in a terminal/console window. Ideal for development, debugging, ' +
    'and Docker/container deployments. Works on both Windows and Linux.',
    'Runs as a background Windows service managed by the Service Control Manager (SCM). ' +
    'Starts automatically with Windows, runs without user login. Ideal for production servers.',
    'ISAPI extension (.dll) hosted by IIS. The web server fronts the application: ' +
    'TLS, connection pooling and lifecycle are handled by IIS. WebSocket and ' +
    'stand-alone listening sockets are not available in this mode.',
    'Apache 2.4 module loaded via LoadModule + SetHandler. Builds as .dll on ' +
    'Windows and .so on Linux. Apache 2.2 and earlier are NOT supported. ' +
    'TLS and connection lifecycle are handled by Apache. WebSocket not supported.'
  );
begin
  if (rgApplicationType.ItemIndex >= 0) and (rgApplicationType.ItemIndex <= High(APP_TYPE_DESCRIPTIONS)) then
    lblAppTypeDescription.Caption := APP_TYPE_DESCRIPTIONS[rgApplicationType.ItemIndex];
end;

procedure TfrmDMVCNewProject.rgServerProtocolClick(Sender: TObject);
const
  PROTOCOL_DESCRIPTIONS: array[0..2] of string = (
    'Standard HTTP server. Best choice for development and reverse-proxy deployments (nginx, Apache, IIS).',
    'HTTPS with TLS encryption. Requires TaurusTLS library. Use for direct client-facing deployments without a reverse proxy.',
    'FastCGI protocol for integration with web servers (nginx, Apache, IIS). The web server handles HTTP/HTTPS and forwards requests.'
  );
begin
  if (rgServerProtocol.ItemIndex >= 0) and (rgServerProtocol.ItemIndex <= High(PROTOCOL_DESCRIPTIONS)) then
    lblProtocolDescription.Caption := PROTOCOL_DESCRIPTIONS[rgServerProtocol.ItemIndex];
end;

procedure TfrmDMVCNewProject.btnTestPortClick(Sender: TObject);
var
  LPort: Integer;
  LWsa: TWSAData;
  LSock: TSocket;
  LAddr: TSockAddrIn;
  LReuse: Integer;
  LErr: Integer;
begin
  if not TryStrToInt(Trim(edtServerPort.Text), LPort) or (LPort < 1) or (LPort > 65534) then
  begin
    ShowMessage('Please enter a valid port number (1-65534).');
    Exit;
  end;

  // Probe via raw Winsock: SO_REUSEADDR + bind on 0.0.0.0:port, then close.
  // Avoids Indy quirks (TIdTCPServer.Active=True requires an OnExecute
  // handler, TIdSimpleServer needs IOHandler wiring) — both produced
  // misleading "NOT available" messages even on free ports.
  if WSAStartup($0202, LWsa) <> 0 then
  begin
    ShowMessage(Format('Cannot test port: WSAStartup failed (%d).', [WSAGetLastError]));
    Exit;
  end;
  try
    LSock := socket(AF_INET, SOCK_STREAM, IPPROTO_TCP);
    if LSock = INVALID_SOCKET then
    begin
      ShowMessage(Format('Cannot test port: socket() failed (WSA %d).', [WSAGetLastError]));
      Exit;
    end;
    try
      LReuse := 1;
      setsockopt(LSock, SOL_SOCKET, SO_REUSEADDR, @LReuse, SizeOf(LReuse));

      FillChar(LAddr, SizeOf(LAddr), 0);
      LAddr.sin_family := AF_INET;
      LAddr.sin_port := htons(LPort);
      LAddr.sin_addr.S_addr := INADDR_ANY;

      if Winapi.Winsock2.bind(LSock, TSockAddr(LAddr), SizeOf(LAddr)) = SOCKET_ERROR then
      begin
        LErr := WSAGetLastError;
        ShowMessage(Format('Port %d is NOT available (WSA error %d).', [LPort, LErr]));
      end
      else
        ShowMessage(Format('Port %d is available.', [LPort]));
    finally
      closesocket(LSock);
    end;
  finally
    WSACleanup;
  end;
end;

procedure TfrmDMVCNewProject.SetPresetCaption(const ACaption: string);
begin
  fPresetCaption := ACaption;
end;

procedure TfrmDMVCNewProject.UpdateSummary;
var
  LSummary: TStringList;
  LMiddlewares: TStringList;
begin
  LSummary := TStringList.Create;
  try
    LMiddlewares := TStringList.Create;
    try
      LSummary.Add('Project summary');

      // Application type
      case rgApplicationType.ItemIndex of
        0: LSummary.Add('Application: Console (' + rgServerProtocol.Items[rgServerProtocol.ItemIndex] + ')');
        1: LSummary.Add('Application: Windows Service');
        2: LSummary.Add('Application: ISAPI module (.dll for IIS)');
        3: LSummary.Add('Application: Apache 2.4 module (.dll Win / .so Linux)');
      end;

      if rgApplicationType.ItemIndex < 2 then
        LSummary.Add('Port: ' + edtServerPort.Text);
      LSummary.Add('Controller: ' + GetControllerClassName);
      LSummary.Add('WebModule: ' + GetWebModuleClassName);

      // Middlewares
      if chkCompression.Checked then LMiddlewares.Add('Compression');
      if chkCORS.Checked then LMiddlewares.Add('CORS');
      if chkStaticFiles.Checked then LMiddlewares.Add('Static Files');
      case rgJWTAlgorithm.ItemIndex of
        1: LMiddlewares.Add('JWT (HS256)');
        2: LMiddlewares.Add('JWT (RS256 - requires TaurusTLS)');
      end;
      if chkActiveRecord.Checked then LMiddlewares.Add('ActiveRecord');
      if chkETAG.Checked then LMiddlewares.Add('ETag');
      if chkRateLimit.Checked then LMiddlewares.Add('Rate Limit');
      if chkAPIGuard.Checked then LMiddlewares.Add('API Guard');
      if chkOpenAPI.Checked then LMiddlewares.Add('OpenAPI 3 + Swagger UI');
      if chkAnalyticsMiddleware.Checked then LMiddlewares.Add('Analytics');
      if chkTrace.Checked then LMiddlewares.Add('Trace');
      if LMiddlewares.Count > 0 then
        LSummary.Add('Middleware: ' + LMiddlewares.DelimitedText)
      else
        LSummary.Add('Middleware: (none)');

      // Features
      if cbSSV.ItemIndex > 0 then
        LSummary.Add('Views: ' + cbSSV.Items[cbSSV.ItemIndex]);
      if cbSessionType.ItemIndex > 0 then
        LSummary.Add('Session: ' + cbSessionType.Items[cbSessionType.ItemIndex]);
      if chkWebSocketServer.Checked then
        LSummary.Add('WebSocket: Yes');
      if chkJSONRPC.Checked then
        LSummary.Add('JSON-RPC: Yes');
      if chkAISkills.Checked then
        LSummary.Add('AI agents: AGENTS.md + skills in .claude\skills');
      if fIsMCPServerPreset and not HasEngineConfig then
        LSummary.Add('MCP: NOT AVAILABLE for this application type / server engine')
      else if chkMCP.Checked and chkMCP.Enabled or fIsMCPServerPreset then
      begin
        if chkMCPStdio.Checked and chkMCPStdio.Enabled then
          LSummary.Add('MCP: /mcp over HTTP + stdio (needs mcp-server-delphi); bin\.mcp.json: use the server from bin\')
        else
          LSummary.Add('MCP: /mcp over HTTP (needs mcp-server-delphi)');
        // same rule as the generator ('mcp.auth.jwt')
        if (rgJWTAlgorithm.ItemIndex > 0) and not chkMinimalAPI.Checked and (cbSSV.ItemIndex <= 0) then
          LSummary.Add('MCP auth: the JWT of /login (Authorization: Bearer)')
        else
          LSummary.Add('MCP auth: bearer token generated in .env (mcp.auth.token)');
      end;
      // same rule as the generator ('program.minimal_api.admin_token')
      if chkMinimalAPI.Checked and (rgJWTAlgorithm.ItemIndex <= 0) and
        not SameText(cbSSV.Items[cbSSV.ItemIndex], 'templatepro') then
        LSummary.Add('Admin routes: bearer token generated in .env (api.admin.token)');

      memSummary.Text := LSummary.Text;
    finally
      LMiddlewares.Free;
    end;
  finally
    LSummary.Free;
  end;
end;

{ Config model }

function TfrmDMVCNewProject.GetConfigModel: TJSONObject;
begin
  fModel.Clear;
  fModel.S[TConfigKey.program_name] := GetProjectName;
  fModel.S[TConfigKey.program_default_server_port] := GetServerPort.ToString;
  // MSHeap option removed in 3.6.x: measured 60-82% regression vs FastMM on
  // HTTP workloads. Keep the config key False so templates still render.
  fModel.B[TConfigKey.program_msheap] := False;
  fModel.B[TConfigKey.program_sqids] := chkSqids.Checked;
  fModel.B[TConfigKey.program_ai_skills] := chkAISkills.Checked;
  // a disabled box does not count: its hint says why it cannot apply
  UpdateMCPControls;
  fModel.B[TConfigKey.mcp_generate] := chkMCP.Checked and HasEngineConfig and
    (chkMCP.Enabled or fIsMCPServerPreset);
  fModel.B[TConfigKey.mcp_stdio] := fModel.B[TConfigKey.mcp_generate] and
    chkMCPStdio.Checked and chkMCPStdio.Enabled;
  fModel.B[TConfigKey.mcp_bridge] := fModel.B[TConfigKey.mcp_generate] and
    chkMCPBridge.Checked and chkMCPBridge.Enabled;
  fModel.B[TConfigKey.mcp_standalone] := fModel.B[TConfigKey.mcp_generate] and fIsMCPServerPreset;
  fModel.B[TConfigKey.program_dotenv] := chkCustomConfigDotEnv.Checked;
  fModel.B[TConfigKey.program_htmx] := chkHtmx.Checked;
  fModel.B[TConfigKey.program_ssv_templatepro] := SameText(cbSSV.Items[cbSSV.ItemIndex], 'templatepro');
  fModel.B[TConfigKey.program_ssv_webstencils] := SameText(cbSSV.Items[cbSSV.ItemIndex], 'webstencils');
  fModel.B[TConfigKey.program_ssv_mustache] := SameText(cbSSV.Items[cbSSV.ItemIndex], 'mustache');
  if fModel.B[TConfigKey.program_ssv_templatepro] or
     fModel.B[TConfigKey.program_ssv_webstencils] or
     fModel.B[TConfigKey.program_ssv_mustache] then
    fModel.S[TConfigKey.default_media_type] := 'TMVCMediaType.TEXT_HTML'
  else
    fModel.S[TConfigKey.default_media_type] := 'TMVCConstants.DEFAULT_CONTENT_TYPE';
  fModel.B[TConfigKey.program_service_container_generate] := chkServicesContainer.Checked;
  fModel.B[TConfigKey.program_minimal_api] := chkMinimalAPI.Checked;
  fModel.S[TConfigKey.program_service_container_unit_name] := 'TBA';
  fModel.S[TConfigKey.controller_unit_name] := 'TBA';
  fModel.S[TConfigKey.controller_classname] := GetControllerClassName;
  fModel.B[TConfigKey.controller_index_methods_generate] := chkCreateIndexMethod.Checked;
  fModel.B[TConfigKey.controller_action_filters_generate] := chkCreateActionFiltersMethods.Checked;
  fModel.B[TConfigKey.controller_actions_profiling_generate] := chkProfileActions.Checked;
  fModel.B[TConfigKey.jsonrpc_generate] := GetCreateJSONRPCInterface;
  fModel.S[TConfigKey.jsonrpc_classname] := GetJSONRPCClassName;
  fModel.S[TConfigKey.jsonrpc_unit_name] := 'TBA';
  fModel.S[TConfigKey.serializer_name_case] := GetEnumName(TypeInfo(TMVCNameCase), cbNameCase.ItemIndex + 1);
  fModel.S[TConfigKey.websocket_unit_name] := 'WebSocketServerU';
  fModel.B[TConfigKey.websocket_generate] := chkWebSocketServer.Checked;

  case rgServerProtocol.ItemIndex of
    0: fModel.S['program.server.protocol'] := 'http';
    1: fModel.S['program.server.protocol'] := 'https';
    2: fModel.S['program.server.protocol'] := 'fastcgi';
  end;

  case cbServerEngine.ItemIndex of
    0: fModel.S[TConfigKey.program_server_engine] := 'webbroker';
    1: fModel.S[TConfigKey.program_server_engine] := 'indydirect';
    2: fModel.S[TConfigKey.program_server_engine] := 'httpsys';
  else
    fModel.S[TConfigKey.program_server_engine] := 'indydirect';
  end;

  case rgApplicationType.ItemIndex of
    0: begin // Console (Win/Linux)
         case cbServerEngine.ItemIndex of
           1: fModel.S[TConfigKey.program_type] := TProgramTypes.INDY_DIRECT;
           2: fModel.S[TConfigKey.program_type] := TProgramTypes.HTTPSYS;
         else
           // WebBroker console: program_type derives from protocol
           case rgServerProtocol.ItemIndex of
             0: fModel.S[TConfigKey.program_type] := TProgramTypes.HTTP_CONSOLE;
             1: fModel.S[TConfigKey.program_type] := TProgramTypes.HTTPS_CONSOLE;
             2: fModel.S[TConfigKey.program_type] := TProgramTypes.FASTCGI_CONSOLE;
           end;
         end;
       end;
    1: fModel.S[TConfigKey.program_type] := TProgramTypes.WINDOWS_SERVICE;
    2: fModel.S[TConfigKey.program_type] := TProgramTypes.ISAPI;
    3: fModel.S[TConfigKey.program_type] := TProgramTypes.APACHE;
  else
    raise Exception.Create('Invalid Application Type');
  end;

  fModel.S[TConfigKey.mustache_helpers_unit_name] := 'TBA';
  fModel.S[TConfigKey.templatepro_helpers_unit_name] := 'TBA';
  fModel.S[TConfigKey.webstencils_helpers_unit_name] := 'TBA';

  fModel.S[TConfigKey.webmodule_unit_name] := 'TBA';
  fModel.S[TConfigKey.webmodule_classname] := GetWebModuleClassName;
  fModel.S[TConfigKey.webmodule_classname_short] := GetWebModuleClassName.Substring(1);
  fModel.B[TConfigKey.webmodule_middleware_analytics] := chkAnalyticsMiddleware.Checked;
  fModel.B[TConfigKey.webmodule_middleware_staticfiles] := chkStaticFiles.Checked;
  fModel.B[TConfigKey.webmodule_middleware_trace] := chkTrace.Checked;
  fModel.B[TConfigKey.webmodule_middleware_compression] := chkCompression.Checked;
  fModel.B[TConfigKey.webmodule_middleware_etag] := chkETAG.Checked;
  fModel.B[TConfigKey.webmodule_middleware_cors] := chkCORS.Checked;
  fModel.B[TConfigKey.webmodule_middleware_ratelimit] := chkRateLimit.Checked;
  fModel.B[TConfigKey.webmodule_middleware_apiguard] := chkAPIGuard.Checked;
  fModel.B[TConfigKey.program_openapi] := chkOpenAPI.Checked;
  // rgJWTAlgorithm: 0=None, 1=HS256, 2=RS256
  fModel.B[TConfigKey.webmodule_middleware_jwt] := rgJWTAlgorithm.ItemIndex > 0;
  fModel.B[TConfigKey.webmodule_middleware_jwt_asymmetric] := rgJWTAlgorithm.ItemIndex = 2;
  fModel.B[TConfigKey.webmodule_middleware_activerecord] := chkActiveRecord.Checked;
  fModel.S[TConfigKey.webmodule_middleware_activerecord_con_def_name] := EdtConnDefName.Text;
  fModel.S[TConfigKey.webmodule_middleware_activerecord_con_def_filename] := EdtFDConnDefFileName.Text;
  fModel.S[TConfigKey.con_def_filename] := ExtractFileName(StringReplace(EdtFDConnDefFileName.Text, '$(AppPath)', '', [rfIgnoreCase]));

  fModel.B[TConfigKey.webmodule_middleware_session_memory] := cbSessionType.ItemIndex = 1;
  fModel.B[TConfigKey.webmodule_middleware_session_file] := cbSessionType.ItemIndex = 2;
  fModel.B[TConfigKey.webmodule_middleware_session_database] := cbSessionType.ItemIndex = 3;
  fModel.I[TConfigKey.webmodule_middleware_session_timeout] := 0;

  // Logging tab
  case rgLoggingProfile.ItemIndex of
    0: fModel.S[TConfigKey.logging_profile] := TLoggingProfiles.FLUENT;
    1: fModel.S[TConfigKey.logging_profile] := TLoggingProfiles.JSON_CONFIG;
    2: fModel.S[TConfigKey.logging_profile] := TLoggingProfiles.DISABLED;
  else
    fModel.S[TConfigKey.logging_profile] := TLoggingProfiles.FLUENT;
  end;
  // When logging is disabled the appender checkboxes are meaningless, force
  // them to False so the generated BootConfigU contains only the null-logger
  // branch and no dead uses of appender units.
  if rgLoggingProfile.ItemIndex = 2 then
  begin
    fModel.B[TConfigKey.logging_appender_console] := False;
    fModel.B[TConfigKey.logging_appender_file] := False;
    fModel.B[TConfigKey.logging_appender_jsonl] := False;
    fModel.B[TConfigKey.logging_appender_html] := False;
    fModel.B[TConfigKey.logging_appender_odbg] := False;
    fModel.B[TConfigKey.logging_appender_eventlog] := False;
    fModel.B[TConfigKey.logging_appender_syslog] := False;
    fModel.B[TConfigKey.logging_exewatch] := False;
  end
  else
  begin
    fModel.B[TConfigKey.logging_appender_console] := chkLogConsole.Checked;
    fModel.B[TConfigKey.logging_appender_file] := chkLogFile.Checked;
    fModel.B[TConfigKey.logging_appender_jsonl] := chkLogJSONL.Checked;
    fModel.B[TConfigKey.logging_appender_html] := chkLogHTML.Checked;
    fModel.B[TConfigKey.logging_appender_odbg] := chkLogODBG.Checked;
    fModel.B[TConfigKey.logging_appender_eventlog] := chkLogEventLog.Checked;
    fModel.B[TConfigKey.logging_appender_syslog] := chkLogSyslog.Checked;
    fModel.B[TConfigKey.logging_exewatch] := chkLogExeWatch.Checked;
  end;

  Result := fModel;
end;

end.
