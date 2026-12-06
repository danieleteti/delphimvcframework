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

unit DMVC.Expert.Commons;

interface

uses
  MVCFramework.Commons,
  System.SysUtils,
  JsonDataObjects;

type
  IGenCommand = interface
    ['{B5F6B048-FB5A-48EA-80F9-D8395B4DE40D}']
    procedure ExecuteInterface(Section: TStringBuilder; Model: TJSONObject);
    procedure ExecuteImplementation(Section: TStringBuilder; Model: TJSONObject);
  end;

  TCustomCommand = class abstract(TInterfacedObject, IGenCommand)
  protected
    procedure CheckFor(const Key: String; Model: TJSONObject);
  public
    procedure ExecuteInterface(Section: TStringBuilder; Model: TJSONObject); virtual; abstract;
    procedure ExecuteImplementation(Section: TStringBuilder; Model: TJSONObject); virtual; abstract;
  end;

  TDefaultValues = class sealed
  public
    const
      sDefaultControllerName = 'THomeController';
    const
      sDefaultWebModuleName = 'TMyWebModule';
    const
      sDefaultServerPort = '8080';
  end;

  TConfigKey = class sealed
  public
    const
      program_name = 'program.name';
      program_default_server_port = 'program.default_server_port';
      program_msheap = 'program.msheap';
      program_sqids = 'program.sqids';
      program_dotenv = 'program.dotenv';
      program_htmx = 'program.htmx';
      program_ssv_templatepro = 'program.ssv.templatepro';
      program_ssv_webstencils = 'program.ssv.webstencils';
      program_ssv_mustache = 'program.ssv.mustache';
      program_type = 'program.type'; //http.console, fastcgi.console, apache, isapi
      program_service_container_generate = 'program.service.container.generate';
      program_service_container_unit_name = 'program.service.container.unit_name';
      // When True, the wizard emits a Routes.RootU.pas with lambda-based routes
      // (Minimal API style) instead of a Controllers.*Controller class.
      // Default False — pre-3.5 controller-based output is unchanged.
      program_minimal_api = 'program.minimal_api';
      // API documentation (OpenAPI 3) + Swagger UI under /swagger.
      // Controller projects: the SwaggerHTTPFilter() HTTP filter with ssvOpenAPI3.
      // Minimal API projects: the native OpenAPIHTTPFilter() HTTP filter.
      program_openapi = 'program.openapi';
      // AGENTS.md / CLAUDE.md / GEMINI.md + delphi-ai-skills in .claude\skills
      // (downloaded when the project is created). Default False.
      program_ai_skills = 'program.ai_skills';
      // MCP server on /mcp (needs the external mcp-server-delphi library, 0.11.0+).
      // All default False. Only projects with an EngineConfigU can have it.
      mcp_generate = 'mcp.generate';
      // --transport stdio in the same executable (console programs only)
      mcp_stdio = 'mcp.stdio';
      // sample resource and prompt providers next to the tool provider
      mcp_resources_prompts = 'mcp.resources_prompts';
      // RegisterFromEngine: the REST controllers as MCP tools (prototyping)
      mcp_bridge = 'mcp.bridge';
      // the "MCP Server" preset: no controller, HTTP bound to localhost
      mcp_standalone = 'mcp.standalone';
      mustache_helpers_unit_name = 'mustache.helpers_unit_name';
      templatepro_helpers_unit_name = 'templatepro.helpers_unit_name';
      webstencils_helpers_unit_name = 'webstencils.helpers_unit_name';
      controller_unit_name = 'controller.unit_name';
      controller_classname = 'controller.classname';
      controller_index_methods_generate = 'controller.index_methods.generate';
      controller_action_filters_generate = 'controller.action_filters.generate';
      controller_crud_methods_generate = 'controller.crud_methods.generate';
      controller_actions_profiling_generate = 'controller.actions.profiling.generate';
      entity_generate = 'entity.generate';
      entity_classname = 'entity.classname';
      entity_unit_name = 'entity.unit_name';
      jsonrpc_generate = 'jsonrpc.generate';
      jsonrpc_classname = 'jsonrpc.classname';
      jsonrpc_unit_name = 'jsonrpc.unit_name';
      authentication_unit_name = 'authentication.unit_name';
      authentication_classname = 'authentication.classname';
      websocket_unit_name = 'websocketserver.unit_name';
      websocket_generate = 'websocketserver.generate';
      serializer_name_case = 'serializer.name_case';
      webmodule_classname = 'webmodule.classname';
      webmodule_unit_name = 'webmodule.unit_name';
      webmodule_middleware_analytics = 'webmodule.middleware.analytics';
      webmodule_middleware_staticfiles = 'webmodule.middleware.staticfiles';
      webmodule_middleware_trace = 'webmodule.middleware.trace';
      webmodule_middleware_compression = 'webmodule.middleware.compression';
      webmodule_middleware_etag = 'webmodule.middleware.etag';
      webmodule_middleware_cors = 'webmodule.middleware.cors';
      webmodule_middleware_ratelimit = 'webmodule.middleware.ratelimit';
      webmodule_middleware_apiguard = 'webmodule.middleware.apiguard';
      webmodule_middleware_jwt = 'webmodule.middleware.jwt';
      webmodule_middleware_jwt_asymmetric = 'webmodule.middleware.jwt.asymmetric';
      webmodule_middleware_activerecord = 'webmodule.middleware.activerecord';
      webmodule_middleware_activerecord_con_def_name = 'webmodule.middleware.activerecord.con_def_name';
      webmodule_middleware_activerecord_con_def_filename = 'webmodule.middleware.activerecord.con_def_filename';
      con_def_filename = 'con_def_filename'; // Just the filename for file generation
      // Session middleware
      webmodule_middleware_session_memory = 'webmodule.middleware.session.memory';
      webmodule_middleware_session_file = 'webmodule.middleware.session.file';
      webmodule_middleware_session_database = 'webmodule.middleware.session.database';
      webmodule_middleware_session_timeout = 'webmodule.middleware.session.timeout'; // timeout in minutes (0 = default)
      // Computed values for templates
      webmodule_classname_short = 'webmodule.classname_short'; // TMyWebModule -> MyWebModule
      default_media_type = 'default_media_type';
      // Server engine type
      program_server_engine = 'program.server_engine';
      program_server_protocol = 'program.server.protocol';
      program_uses_webmodule = 'program.uses_webmodule'; // 'webbroker', 'indydirect', 'httpsys'
      // Logging configuration
      logging_profile = 'logging.profile'; // 'fluent' | 'json'
      logging_appender_console = 'logging.appender.console';
      logging_appender_file = 'logging.appender.file';
      logging_appender_jsonl = 'logging.appender.jsonl';
      logging_appender_html = 'logging.appender.html';
      logging_appender_odbg = 'logging.appender.odbg';
      logging_appender_eventlog = 'logging.appender.eventlog';
      logging_appender_syslog = 'logging.appender.syslog';
      logging_exewatch = 'logging.exewatch';
  end;

  TLoggingProfiles = record
    const
      FLUENT = 'fluent';
      JSON_CONFIG = 'json';
      DISABLED = 'disabled';
  end;

  TProgramTypes = record
    const
      HTTP_CONSOLE = 'http.console';
      HTTPS_CONSOLE = 'https.console';
      FASTCGI_CONSOLE = 'fastcgi.console';
      APACHE = 'apache';
      ISAPI = 'isapi';
      WINDOWS_SERVICE = 'windows.service';
      INDY_DIRECT = 'indy.direct';
      HTTPSYS = 'httpsys';
  end;

implementation

uses
  System.IOUtils;

{ TCustomCommand }

procedure TCustomCommand.CheckFor(const Key: String; Model: TJSONObject);
begin
  if (not Model.Contains(Key)) or Model.S[Key].IsEmpty then begin
    raise Exception.CreateFmt('Required key "%s" not found or empty while processing %s', [Key, ClassName]);
  end;
end;

end.
