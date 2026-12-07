<!-- START doctoc generated TOC please keep comment here to allow auto update -->
<!-- DON'T EDIT THIS SECTION, INSTEAD RE-RUN doctoc TO UPDATE -->
**Table of Contents**

- [DelphiMVCFramework](#delphimvcframework)
  - [🚀 Quick Links](#-quick-links)
  - [🎯 Key Features](#-key-features)
    - [🏗️ **Architecture & Framework**](#-architecture--framework)
    - [🔐 **Security & Authentication**](#-security--authentication)
    - [💾 **Data Access & ORM**](#-data-access--orm)
    - [🌐 **Web & API Features**](#-web--api-features)
    - [📊 **Data Serialization**](#-data-serialization)
    - [🤖 **AI-Ready Projects**](#-ai-ready-projects)
    - [🛠️ **Development & Deployment**](#-development--deployment)
  - [🖥️ **Platform Support**](#-platform-support)
    - [Delphi Versions](#delphi-versions)
    - [Operating Systems](#operating-systems)
    - [Deployment Targets](#deployment-targets)
    - [Supported Databases (MVCActiveRecord)](#supported-databases-mvcactiverecord)
  - [🔒 **Security & TLS 1.3 Support**](#-security--tls-13-support)
  - [🏁 **Quick Start**](#-quick-start)
  - [📚 **Learning Resources**](#-learning-resources)
    - [📖 **Official Guide**](#-official-guide)
    - [📘 **Technical Guides & Papers**](#-technical-guides--papers)
    - [🎓 **Training & Support**](#-training--support)
  - [🤝 **Community & Support**](#-community--support)
    - [💬 **Get Help**](#-get-help)
    - [🎯 **Support the Project**](#-support-the-project)
    - [👥 **Contributors**](#-contributors)
  - [🏆 **Success Stories**](#-success-stories)
  - [🏢 **Sponsors**](#-sponsors)
  - [📄 **License**](#-license)
  - [🔗 **Quick Navigation**](#-quick-navigation)

<!-- END doctoc generated TOC please keep comment here to allow auto update -->

# DelphiMVCFramework
[![GitHub All Releases](https://img.shields.io/github/downloads/danieleteti/delphimvcframework/total?label=Downloads)](https://github.com/danieleteti/delphimvcframework/releases)
[![Ask DeepWiki](https://img.shields.io/badge/Ask-DeepWiki-blue)](https://deepwiki.com/danieleteti/delphimvcframework)
[![Mentioned in Awesome](https://awesome.re/mentioned-badge.svg)](https://github.com/Fr0sT-Brutal/awesome-pascal)

[![stable](https://img.shields.io/badge/stable-dmvcframework--3.5.0--silicon-blue)](https://github.com/danieleteti/delphimvcframework/releases/tag/v3.5.0-silicon)

**The most popular Delphi RESTful framework on GitHub**

DelphiMVCFramework is an open-source framework for building RESTful services, JSON-RPC APIs, web applications and MCP servers with Delphi. It gives you controllers or a Minimal API, a choice of three HTTP servers, an ORM, validation, JWT and OpenID Connect, filters, WebSocket and server-side views, and projects that AI coding agents understand from the first prompt.

**The current stable release is 3.5.0-silicon.** The complete documentation is the book **[DelphiMVCFramework - The Official Guide, Second Edition](https://leanpub.com/delphimvcframework-2nd-edition)**, written against this release: 33 chapters, every example a project that compiles and runs.

## 🚀 Quick Links

- **[📥 Download 3.5.0-silicon](https://github.com/danieleteti/delphimvcframework/releases/tag/v3.5.0-silicon)** - The current stable release
- **[📖 The Official Guide, Second Edition](https://leanpub.com/delphimvcframework-2nd-edition)** - The complete documentation, written against 3.5.0-silicon
- **[🌐 Documentation](https://www.danieleteti.it/delphimvcframework/)** - Overview, news and links
- **[⚡ Quick Start Guide](docs/quickstart_guide.md)** - Get up and running in 5 minutes
- **[📦 Installation](docs/installation_guide.md)** - Step-by-step installation instructions
- **[🎯 Samples](docs/samples_guide.md)** - 40+ examples covering all features
- **[📝 Changelog](docs/changelog.md)** - Version history and release notes

## 🎯 Key Features

### 🏗️ **Architecture & Framework**
- **Three HTTP server backends** behind one `IMVCServer` interface: **Indy direct** (standalone, the default), **HTTP.sys** (Windows kernel-mode HTTP stack, asynchronous dispatch, zero-copy body reads) and **WebBroker** (Apache modules, IIS ISAPI, existing projects). You choose one with `TMVCServerFactory`; the controllers do not change.
- **Functional actions**: an action is a function that returns an object, and the framework serializes and frees it for you
- **Minimal API**: routes declared with anonymous methods (`MapGet`, `MapPost`, ...), typed parameter binding, route constraints such as `:int` and `:guid`, endpoint filters and OpenAPI 3.1
- **Filters**: HTTP filters wrap the whole request, endpoint filters wrap the chosen action, bundles register both halves of a feature, and all of them go in with a single `Use`. The classic middleware still compiles but is deprecated.
- **Faster dispatch**: route tables indexed by HTTP method, computed once per engine
- **RESTful compliant** (Richardson Maturity Model Level 3) with **HATEOAS** support
- **JSON-RPC 2.0** with automatic object remotization
- **Dependency injection** container: Transient, Singleton and SingletonPerRequest lifetimes, constructor injection, `[MVCInject]`
- **Repository pattern**: `IMVCRepository<T>` and `TMVCRepository<T>`, with CRUD, SQL, RQL, named queries and transactions behind an interface you can mock

### 🔐 **Security & Authentication**
- **JWT** with HMAC keys or **asymmetric keys** (RS256, PS256, ES256, EdDSA), **refresh tokens**, token blacklist, and an HttpOnly cookie mode
- **OpenID Connect**: authorization code flow with PKCE and JWKS signature verification (Keycloak, Microsoft Entra ID, Auth0, Google)
- **HTTP Basic**, custom and role-based authentication
- **CSRF protection** for cookie-authenticated web applications
- **APIGuard**: an intrusion guard that blocks clients that scan for pages, hammer the login, flood the server or send injection probes
- **Request guards** that decide who may reach a path before routing
- **Rate limiting** in memory or on Redis
- **Security headers** and **CORS** (one or many origins)
- **Built-in HTTPS** through TaurusTLS (OpenSSL 3.x), TLS 1.3 included
- **PBKDF2** password hashing and CSPRNG helpers
- **Safe defaults**: no internal exception text outside Debug builds, system controllers off, generated projects that refuse to start without a real JWT secret

### 💾 **Data Access & ORM**
- **MVCActiveRecord** on **FireDAC** or **Devart UniDAC**, with full CRUD
- **Composite primary keys**, **change tracking**, **soft delete** and optimistic locking with a version field
- **Multi-database support**: PostgreSQL, MySQL, MariaDB, Firebird, InterBase, SQLite, Microsoft SQL Server, Oracle
- **RQL (Resource Query Language)** for flexible querying
- **Named queries** support for optimized database access
- **Automatic CRUD controller** for registered entities, with an authorization hook
- **Connection pooling** and transaction management
- **Automatic entity generation** from database schema

### 🌐 **Web & API Features**
- **Declarative validation**: more than 50 validators as attributes (`MVCRequired`, `MVCEmail`, `MVCRange`, `MVCIBAN`, ...), cross-field and nested rules; a failure becomes a structured `422`
- **OpenAPI 3** document and **Swagger UI** from one filter
- **The `QUERY` HTTP method**: safe like `GET`, with a body like `POST`
- **WebSocket** server and client, with groups, broadcasting and an inbound rate limit per connection (on by default)
- **Streaming**: Server-Sent Events, JSON Lines, datasets and lazy sequences of objects sent while they are produced
- **HTTP Range requests** for seekable audio/video and resumable downloads
- **Server-side views** with **TemplatePro** (forms library, macros with slots) and Mustache, ready for **HTMX**
- **Static files** and single-page applications with one `Use`
- **File uploads** with safe file names
- **Content negotiation** with multiple MIME types
- **Compression** support (gzip, deflate)
- **REST client**: `TMVCRESTClient`, and `TRESTAdapter<T>` for a typed client declared as an interface

### 📊 **Data Serialization**
- **Streaming JSON serializer**: writes straight to the response stream, faster on large payloads, byte-identical output
- **Flexible JSON serialization/deserialization**
- **Custom serializers** for complex types
- **Nullable types** support
- **Dataset to JSON** conversion
- **Multiple naming conventions** (camelCase, PascalCase, snake_case, etc.)
- **Attribute-based** field mapping

### 🤖 **AI-Ready Projects**
- **Projects that AI coding agents understand**: the IDE wizard writes an `AGENTS.md` and a set of DMVCFramework skills (idioms, ownership rules, security, testing, Minimal API, TemplatePro, HTMX) for Claude Code, Codex, Gemini, OpenCode and Cursor
- **MCP servers**: a wizard preset turns your Delphi code into tools an AI agent can call, over HTTP next to your REST API or over stdio (built on the external [mcp-server-delphi](https://github.com/danieleteti/mcp-server-delphi) library)

### 🛠️ **Development & Deployment**
- **IDE Wizard** with nine project presets and a DMVCFramework menu in the Project Manager (Delphi 12 and 13)
- **Comprehensive logging** with LoggerPro integration, a Gin-style HTTP access log and an ExeWatch appender
- **Built-in profiler**, TTL and LRU caches, object pool
- **Unit testing framework** — 2,200+ tests running against 5 server hosts (Classic / Indy Direct / HTTP.sys / Apache 2.4 / ISAPI). See [docs/unit_tests.md](docs/unit_tests.md) for how to run them and the prerequisites.
- **dotEnv configuration** support, with expressions
- **Multiple deployment options**: Standalone, Windows service, Linux daemon, Apache module, IIS ISAPI, Docker

## 🖥️ **Platform Support**

### Delphi Versions
- **Delphi 13 Florence** ✅
- **Delphi 12.x Athens** ✅
- **Delphi 11.x Alexandria** ✅
- **Delphi 10.4 Sydney** ✅
- **Delphi 10.3 Rio** ✅
- **Delphi 10.2 Tokyo** ✅ (minimum supported)

### Operating Systems
- **Windows** (32-bit and 64-bit)
- **Linux** (64-bit)
- **Android** (experimental support)

### Deployment Targets
- Console Applications
- Windows Services
- Linux Daemons
- Windows VCL Applications
- Windows or Linux FMX Applications
- Apache Modules (Windows/Linux)
- IIS ISAPI Extensions (Windows)

### Supported Databases (MVCActiveRecord)

MVCActiveRecord works with any database supported by FireDAC. The RQL (Resource Query Language) compiler and SQL generator are available for the following databases:

| Database | Minimum Version | Notes |
|----------|----------------|-------|
| **PostgreSQL** | 9.6+ | RETURNING clause, native UUID. Recommended: 13+ |
| **Microsoft SQL Server** | 2012+ | OFFSET/FETCH pagination requires 2012. Recommended: 2019+ |
| **MySQL** | 5.7+ | LAST_INSERT_ID, backtick quoting. MariaDB 10.2+ also supported |
| **Firebird** | 1.5+ | gen_id sequences, ROWS pagination. RETURNING clause requires 2.0+. Recommended: 3.0+ (IDENTITY columns) |
| **InterBase** | XE3+ | No RETURNING clause, uses gen_id sequences for auto-generated keys |
| **SQLite** | 3.8+ | last_insert_rowid, no sequences. Recommended: 3.30+ |
| **Oracle** | 12c (12.1)+ | OFFSET/FETCH pagination, RETURNING clause, sequences via DUAL |

> **Tip:** Include `MVCFramework.SQLGenerators` in your project's uses clause to register all database backends at once. Alternatively, include only the specific generator you need (e.g. `MVCFramework.SQLGenerators.PostgreSQL`).

## 🔒 **Security & TLS 1.3 Support**

DelphiMVCFramework can terminate HTTPS itself, without a reverse proxy in front of it. HTTPS goes through [TaurusTLS](https://taurustls.org), an external OpenSSL library for Indy that works with OpenSSL 3.x, and the framework loads the OpenSSL libraries when the server starts listening. The highest available TLS version is negotiated automatically, TLS 1.3 included:

- **Perfect Forward Secrecy** with modern cipher suites
- **Certificate validation** and custom certificate handling
- **SNI (Server Name Indication)** support for multiple SSL certificates
- **HTTP Strict Transport Security (HSTS)** headers
- **Secure cookie** handling with SameSite attributes
- **CSRF protection** filters

## 🏁 **Quick Start**

Here's a complete DMVCFramework server, with one controller:

```pascal
program HelloWorld;

{$APPTYPE CONSOLE}

uses
  MVCFramework,
  MVCFramework.Commons,
  MVCFramework.Server.Intf,
  MVCFramework.Server.Factory;

type
  TGreeting = class
  private
    FMessage: string;
  public
    property Message: string read FMessage write FMessage;
  end;

  [MVCPath('/api/hello')]
  THelloController = class(TMVCController)
  public
    [MVCPath('/world')]
    [MVCHTTPMethod([httpGET])]
    function HelloWorld: TGreeting;
  end;

function THelloController.HelloWorld: TGreeting;
begin
  Result := TGreeting.Create; // the framework serializes and frees it
  Result.Message := 'Hello World!';
end;

var
  lEngine: TMVCEngine;
  lServer: IMVCServer;
begin
  lEngine := TMVCEngine.Create;
  try
    lEngine.AddController(THelloController);
    lServer := TMVCServerFactory.CreateIndyDirect(lEngine);
    lServer.RunAndWait(8080); // Ctrl+C to stop
    lServer := nil;
  finally
    lEngine.Free;
  end;
end.
```

`GET http://localhost:8080/api/hello/world` answers `{"message":"Hello World!"}`. In practice you start from the IDE wizard (File > New > Other > DelphiMVCFramework), which generates the same skeleton plus configuration, logging and the AI agent files.

**[👉 See full Quick Start Guide](docs/quickstart_guide.md)**

## 📚 **Learning Resources**

### 📖 **Official Guide**
**[DelphiMVCFramework - The Official Guide, Second Edition](https://leanpub.com/delphimvcframework-2nd-edition)** is the complete documentation of 3.5.0-silicon: 33 chapters, from the first controller to filters, security, deployment, MCP servers and AI agents, with every example taken from a project that compiles and runs. An overview with news and links is at [danieleteti.it/delphimvcframework](https://www.danieleteti.it/delphimvcframework/).

The first edition, written for earlier versions of the framework, is still available in three languages:
- [🇬🇧 English](https://leanpub.com/delphimvcframework) (eBook & Hardcover)
- [🇧🇷 Portuguese](https://leanpub.com/delphimvcframework-br)
- [🇪🇸 Spanish](https://leanpub.com/delphimvcframework-es)

### 📘 **Technical Guides & Papers**
Premium guides and video tutorials available at the [DMVCFramework Patreon Shop](https://www.danieleteti.it/patreon-products/):
- **TemplatePro 1.1 - The Definitive Guide** (EN, IT, ES, DE)
- **A Practical Guide to Managing Complex Configurations with .env** (EN, IT)
- **Prompt Engineering - Mastering AI Communication** (EN, IT, ES, DE)
- **Building a Robust Job Queue System with FirebirdSQL** (EN, IT, ES)
- **Practical Guide to API and Webhooks with DelphiMVCFramework** (IT, ES)
- **Understanding JSON-RPC: A Lightweight Remote Procedure Call Protocol** (EN)
- **CRUD Web API with Delphi, DMVCFramework, and PostgreSQL** (EN)
- **MVCActiveRecord Series** - Complete ORM guide in 3 parts (EN, IT)
- **Pagination with RQL in DMVCFramework** (EN)
- **Using Caddy as Reverse Proxy for DMVCFramework Applications** (EN, IT, ES)
- **Localization in DMVCFramework Web Applications** (Video)
- **Sessions in DMVCFramework** (Video)
- **Bag of Words in Delphi** - NLP guide (EN, IT) — Free for Patreon members

### 🎓 **Training & Support**
- **Professional Training**: Available through [bit Time Professionals](https://www.bittimeprofessionals.it) (world wide) and [Delphi Studio ES](https://www.delphistudio.es) (in Spain)
- **Consultancy Services**: Custom development and technical support available through [bit Time Professionals](https://www.bittimeprofessionals.it) (world wide) and [Delphi Studio ES](https://www.delphistudio.es) (in Spain)
- **Community Support**: [Facebook Group](https://www.facebook.com/groups/delphimvcframework) (6000+ members)

## 🤝 **Community & Support**

### 💬 **Get Help**
- [Facebook Group](https://www.facebook.com/groups/delphimvcframework) - Active community with 6000+ members
- [GitHub Issues](https://github.com/danieleteti/delphimvcframework/issues) - Bug reports and feature requests

### 🎯 **Support the Project**
- ⭐ **Star this repository** - Help others discover DMVCFramework
- 🐛 **Report bugs** - Help improve the framework
- 📝 **Contribute documentation** - Share your knowledge
- 💰 **[Become a Patron](https://www.patreon.com/delphimvcframework)** - Access to premium contents, videos, article etc. reserved to supporters

### 👥 **Contributors**
<a href="https://github.com/danieleteti/delphimvcframework/graphs/contributors">
  <img src="https://contrib.rocks/image?repo=danieleteti/delphimvcframework" />
</a>

## 🏆 **Success Stories**

> *"DMVCFramework is a great framework. It's very intuitive, fast, easy to use, actually there is nothing more to ask for."* - Samir

> *"I'm still amazed by the DelphiMVCFramework code and documentation. Thank you very much and I am amazed by your quick feedback."* - [Benjamin Yang](https://www.linkedin.com/in/benjamin-yang-4b0609159/), Director of SQLGate

> *"We started the process of migrating our systems to micro services and are loving the DMVCFramework."* - E. Costa


## 🏢 **Sponsors**

DelphiMVCFramework is proudly sponsored by:

| Gold Sponsors | |
|---|---|
| [bit Time Professionals](https://www.bittimeprofessionals.com) | ![bit Time Professionals](docs/sponsorlogos/bittimeprofessionals.png) |
| [bit Time Software](https://www.bittime.it) | ![bit Time Software](docs/sponsorlogos/bittimesoftware.png) |

| Silver Sponsors | |
|---|---|
| [Centro Software](https://www.centrosoftware.com) | ![Centro Software](docs/sponsorlogos/centrosoftware.png) |
| [Delphi Studio ES](https://www.delphistudio.es) | ![Delphi Studio ES](docs/sponsorlogos/delphistudio.png) |
| [Devart](https://www.devart.com/dac.html) | ![Devart](docs/sponsorlogos/devart_logo.png) |
| [Orion Law](https://orionlaw.com/) | ![Orion Law](docs/sponsorlogos/orionlaw.png) |
| [Vivaticket](https://www.vivaticket.com/) | ![Vivaticket](docs/sponsorlogos/vivaticket.png) |

## 📄 **License**

DelphiMVCFramework is released under the Apache License 2.0. See the [License.txt](License.txt) file for details.

## 🔗 **Quick Navigation**

| Documentation | Community |
|---|---|
| [The Official Guide, 2nd Ed.](https://leanpub.com/delphimvcframework-2nd-edition) | [Documentation page](https://www.danieleteti.it/delphimvcframework/) |
| [Quick Start](docs/quickstart_guide.md) | [Facebook Group](https://www.facebook.com/groups/delphimvcframework) |
| [Installation](docs/installation_guide.md) | [GitHub Issues](https://github.com/danieleteti/delphimvcframework/issues) |
| [Samples](docs/samples_guide.md) | [X](https://x.com/danieleteti) |
| [RQL Guide](docs/rql_guide.md) | [Blog](https://www.danieleteti.it) |
| [dotEnv](docs/dotenv_guide.md) |  |

---

**Made with ❤️ by [Daniele Teti](https://www.danieleteti.it) and the [community](https://github.com/danieleteti/delphimvcframework/graphs/contributors)**
