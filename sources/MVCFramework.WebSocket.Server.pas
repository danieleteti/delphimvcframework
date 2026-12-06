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

unit MVCFramework.WebSocket.Server;

interface

uses
  System.SysUtils,
  System.Classes,
  System.Generics.Collections,
  System.SyncObjs,
  IdContext,
  IdCustomTCPServer,
  IdTCPServer,
  IdIOHandler,
  IdGlobal,
  MVCFramework.WebSocket,
  MVCFramework.WebSocket.RateLimiter;

const
  /// <summary>Default upper bound for a single incoming frame payload (16 MB)</summary>
  DEFAULT_MAX_PAYLOAD_LENGTH: UInt64 = 16 * 1024 * 1024;
  /// <summary>Default read timeout while reading the upgrade handshake (ms)</summary>
  DEFAULT_HANDSHAKE_TIMEOUT_MS = 5000;
  /// <summary>Default maximum number of header lines in the upgrade handshake</summary>
  DEFAULT_MAX_HANDSHAKE_HEADERS = 64;
  /// <summary>Default read timeout while reading a frame that has already started (ms)</summary>
  DEFAULT_FRAME_READ_TIMEOUT_MS = 30000;
  /// <summary>Default inbound rate limit per connection: frames per second (burst 2x)</summary>
  DEFAULT_MAX_MESSAGES_PER_SECOND = 30;
  /// <summary>Default inbound rate limit per connection: payload bytes per second (burst 2x)</summary>
  DEFAULT_MAX_BYTES_PER_SECOND = 102400;

type
  /// <summary>
  /// Exception raised to terminate a WebSocket connection
  /// Can be raised from any event handler (OnMessage, OnClientConnect, etc.)
  /// </summary>
  EMVCWebSocketDisconnect = class(Exception);

  // Forward declarations
  TWebSocketClient = class;
  TMVCWebSocketServer = class;

  /// <summary>
  /// Event types for WebSocket server callbacks
  /// </summary>
  TWebSocketLogEvent = reference to procedure(const AMessage: string);
  TWebSocketMessageEvent = reference to procedure(AClient: TWebSocketClient; const AMessage: string);
  TWebSocketBinaryEvent = reference to procedure(AClient: TWebSocketClient; const AData: TBytes);
  TWebSocketErrorEvent = reference to procedure(AClient: TWebSocketClient; const AError: string);
  /// <summary>
  /// Called when client connects after successful handshake
  /// AClient.Data: Assign your custom object here, will be freed automatically on disconnect
  /// </summary>
  TWebSocketClientConnectEvent = reference to procedure(AClient: TWebSocketClient);
  /// <summary>
  /// Called when client disconnects
  /// AClient.Data is still available here, will be freed after this event
  /// </summary>
  TWebSocketClientDisconnectEvent = reference to procedure(AClient: TWebSocketClient);
  /// <summary>
  /// Called periodically (based on PeriodicMessageInterval) to generate custom messages to send to client
  /// AClient.Data: Your custom object (set in OnClientConnect)
  /// Return empty string to skip sending
  /// </summary>
  TWebSocketPeriodicMessageEvent = reference to procedure(AClient: TWebSocketClient; out AMessage: string);

  /// <summary>
  /// Represents a connected WebSocket client
  /// </summary>
  TWebSocketClient = class
  private
    FContext: TIdContext;
    FClientId: string;
    FUsername: string;
    FGroups: TArray<string>;
    FData: TObject;
    FOwnsData: Boolean;
    FPeriodicInterval: Integer;
    FServer: TMVCWebSocketServer;
    FHandshakeHeaders: TStrings; // owned - HTTP headers of the upgrade request
    FRateLimiter: TMVCConnectionRateLimiter; // owned - inbound rate limit, nil = disabled
    function GetConnectedUsersCount: Integer;
  public
    constructor Create(AContext: TIdContext; const AClientId: string; AServer: TMVCWebSocketServer;
      AOwnsData: Boolean = True; AHandshakeHeaders: TStringList = nil);
    destructor Destroy; override;

    /// <summary>
    /// Send text message to this client
    /// </summary>
    procedure SendText(const AMessage: string);

    /// <summary>
    /// Send binary data to this client
    /// </summary>
    procedure SendBinary(const AData: TBytes);

    /// <summary>
    /// Broadcast text message to all connected clients (including self)
    /// </summary>
    procedure Broadcast(const AMessage: string);

    /// <summary>
    /// Broadcast text message to all connected clients except self
    /// </summary>
    procedure BroadcastToPeers(const AMessage: string);

    /// <summary>
    /// Send text message to a specific user by username
    /// Returns True if user was found and message sent
    /// </summary>
    function SendTo(const AUsername: string; const AMessage: string): Boolean;

    /// <summary>
    /// Send text message to all users in a specific group
    /// Returns number of users who received the message
    /// </summary>
    function SendToGroup(const AGroupName: string; const AMessage: string): Integer;

    /// <summary>
    /// Add this client to a group
    /// </summary>
    procedure JoinGroup(const AGroupName: string);

    /// <summary>
    /// Remove this client from a group
    /// </summary>
    procedure LeaveGroup(const AGroupName: string);

    /// <summary>
    /// Check if this client is in a specific group
    /// </summary>
    function IsInGroup(const AGroupName: string): Boolean;

    /// <summary>
    /// Disconnect this client
    /// Raises EMVCWebSocketDisconnect exception to terminate the connection cleanly
    /// </summary>
    procedure Disconnect(const AReason: string = '');

    /// <summary>
    /// Real client IP. Honours X-Forwarded-For / X-Real-IP only when
    /// MVCTrustProxyForwardedHeaders is True, otherwise returns the peer IP.
    /// </summary>
    function RealClientIP: string;

    property Context: TIdContext read FContext;
    property ClientId: string read FClientId;

    /// <summary>
    /// HTTP request headers of the WebSocket upgrade handshake (read-only).
    /// NameValueSeparator is ':', so HandshakeHeaders.Values['Origin'] works
    /// (the returned value keeps the leading space: Trim it).
    /// </summary>
    property HandshakeHeaders: TStrings read FHandshakeHeaders;

    /// <summary>
    /// Username for this client (can be set in OnClientConnect)
    /// If not set, defaults to ClientId (IP address)
    /// </summary>
    property Username: string read FUsername write FUsername;

    /// <summary>
    /// Groups this client belongs to
    /// </summary>
    property Groups: TArray<string> read FGroups;

    /// <summary>
    /// Total number of connected users
    /// </summary>
    property ConnectedUsersCount: Integer read GetConnectedUsersCount;

    /// <summary>
    /// Custom session data for this client
    /// Set this in OnClientConnect event
    /// If OwnsData is True (default), it will be freed automatically when client disconnects
    /// </summary>
    property Data: TObject read FData write FData;
    property OwnsData: Boolean read FOwnsData write FOwnsData;

    /// <summary>
    /// Periodic message interval in milliseconds for this specific client
    /// 0 = disabled, uses server's default PeriodicMessageInterval if not set
    /// Can be modified in OnClientConnect or OnPeriodicMessage events
    /// </summary>
    property PeriodicInterval: Integer read FPeriodicInterval write FPeriodicInterval;
  end;

  /// <summary>
  /// Unified WebSocket server
  /// Supports both simple Echo and advanced Broadcast patterns
  /// Use BroadcastText/BroadcastBinary methods for chat/notification scenarios
  /// Or simply echo back in OnMessage handler for request/response scenarios
  /// </summary>
  TMVCWebSocketServer = class(TIdTCPServer)
  private
    FClients: TObjectList<TWebSocketClient>;
    FClientsLock: TCriticalSection;
    FOnLog: TWebSocketLogEvent;
    FOnMessage: TWebSocketMessageEvent;
    FOnBinaryData: TWebSocketBinaryEvent;
    FOnError: TWebSocketErrorEvent;
    FOnClientConnect: TWebSocketClientConnectEvent;
    FOnClientDisconnect: TWebSocketClientDisconnectEvent;
    FOnPeriodicMessage: TWebSocketPeriodicMessageEvent;
    FPeriodicMessageInterval: Integer;
    FMaxPayloadLength: UInt64;
    FHandshakeTimeoutMs: Integer;
    FMaxHandshakeHeaders: Integer;
    FFrameReadTimeoutMs: Integer;
    FMaxMessagesPerSecond: Integer;
    FMaxBytesPerSecond: Integer;
    procedure OnExecuteEvent(AContext: TIdContext);
    function PerformHandshake(AContext: TIdContext; out AClientId: string; out AHeaders: TStringList): Boolean;
    procedure ProcessFrames(AClient: TWebSocketClient);
    procedure CloseForRateLimit(AClient: TWebSocketClient);
    function GetClientCount: Integer;
  protected
    procedure DoLog(const AMessage: string); virtual;
    procedure DoMessage(AClient: TWebSocketClient; const AMessage: string); virtual;
    procedure DoBinaryData(AClient: TWebSocketClient; const AData: TBytes); virtual;
    procedure DoError(AClient: TWebSocketClient; const AError: string); virtual;
    procedure DoClientConnect(AClient: TWebSocketClient); virtual;
    procedure DoClientDisconnect(AClient: TWebSocketClient); virtual;
    /// <summary>
    /// Override this to handle incoming text messages
    /// Default: does nothing (use OnMessage event instead)
    /// </summary>
    procedure HandleTextMessage(AClient: TWebSocketClient; const AMessage: string); virtual;
    /// <summary>
    /// Override this to handle incoming binary data
    /// Default: does nothing (use OnBinaryData event instead)
    /// </summary>
    procedure HandleBinaryData(AClient: TWebSocketClient; const AData: TBytes); virtual;
  public
    constructor Create(APort: Integer = 9091); reintroduce;
    destructor Destroy; override;

    /// <summary>
    /// Default interval in milliseconds for periodic messages (0 = disabled, default = 0)
    /// Set to > 0 to enable periodic message sending (e.g., 5000 for every 5 seconds)
    /// This is the default for all clients, but can be customized per-client in OnClientConnect
    /// </summary>
    property PeriodicMessageInterval: Integer read FPeriodicMessageInterval write FPeriodicMessageInterval;

    /// <summary>
    /// Maximum accepted payload length of a single incoming frame in bytes
    /// (default DEFAULT_MAX_PAYLOAD_LENGTH = 16 MB, 0 = unlimited).
    /// The declared length is checked before any buffer is allocated, so a client
    /// cannot make the server allocate an arbitrary amount of memory with one frame header.
    /// </summary>
    property MaxPayloadLength: UInt64 read FMaxPayloadLength write FMaxPayloadLength;

    /// <summary>
    /// Read timeout in milliseconds while the HTTP upgrade handshake is being read
    /// (default DEFAULT_HANDSHAKE_TIMEOUT_MS = 5000, 0 = no timeout).
    /// Without it a client that opens the socket and never finishes the request
    /// keeps a server thread blocked in ReadLn forever ("slowloris" on the handshake).
    /// </summary>
    property HandshakeTimeoutMs: Integer read FHandshakeTimeoutMs write FHandshakeTimeoutMs;

    /// <summary>
    /// Maximum number of header lines accepted in the upgrade handshake
    /// (default DEFAULT_MAX_HANDSHAKE_HEADERS = 64). The handshake fails when exceeded.
    /// </summary>
    property MaxHandshakeHeaders: Integer read FMaxHandshakeHeaders write FMaxHandshakeHeaders;

    /// <summary>
    /// Read timeout in milliseconds applied AFTER the handshake, i.e. while a frame that
    /// has already started is being read (default DEFAULT_FRAME_READ_TIMEOUT_MS = 30000,
    /// 0 = Indy default, no timeout). Idle connections are not affected: ProcessFrames only
    /// calls ParseFrame after Readable() reported data, so this bounds a client that sends a
    /// partial frame header and then goes silent, which would otherwise pin the thread
    /// inside ReadUInt16/ReadUInt64/ReadBytes indefinitely.
    /// </summary>
    property FrameReadTimeoutMs: Integer read FFrameReadTimeoutMs write FFrameReadTimeoutMs;

    /// <summary>
    /// Inbound rate limit per connection: frames per second the client may send
    /// (default DEFAULT_MAX_MESSAGES_PER_SECOND = 30, bursts up to 2x). Every frame
    /// counts except Close (Ping and Pong count too). A client over the limit is closed
    /// with 1008 Policy Violation. 0 here or in MaxBytesPerSecond disables the limit.
    /// Read when a client connects: a change applies to connections opened afterwards.
    /// </summary>
    property MaxMessagesPerSecond: Integer read FMaxMessagesPerSecond write FMaxMessagesPerSecond;

    /// <summary>
    /// Inbound rate limit per connection: payload bytes per second
    /// (default DEFAULT_MAX_BYTES_PER_SECOND = 100 KB, bursts up to 2x). A single frame
    /// larger than the burst is accepted when the budget is full and leaves a debt, so
    /// the client must then stay quiet until the refill pays it back.
    /// 0 here or in MaxMessagesPerSecond disables the limit.
    /// </summary>
    property MaxBytesPerSecond: Integer read FMaxBytesPerSecond write FMaxBytesPerSecond;

    /// <summary>
    /// Broadcast text message to all connected clients (optionally exclude one)
    /// </summary>
    procedure BroadcastText(const AMessage: string; AExcludeClient: TWebSocketClient = nil);

    /// <summary>
    /// Broadcast binary data to all connected clients (optionally exclude one)
    /// </summary>
    procedure BroadcastBinary(const AData: TBytes; AExcludeClient: TWebSocketClient = nil);

    /// <summary>
    /// Send text message to specific client
    /// </summary>
    procedure SendTextToClient(AClient: TWebSocketClient; const AMessage: string);

    /// <summary>
    /// Send binary data to specific client
    /// </summary>
    procedure SendBinaryToClient(AClient: TWebSocketClient; const AData: TBytes);

    /// <summary>
    /// Find a client by username
    /// Returns nil if not found
    /// </summary>
    function FindClientByUsername(const AUsername: string): TWebSocketClient;

    /// <summary>
    /// Get all clients in a specific group
    /// </summary>
    function GetClientsByGroup(const AGroupName: string): TArray<TWebSocketClient>;

    /// <summary>
    /// Get all connected usernames
    /// </summary>
    function GetConnectedUsernames: TArray<string>;

    property ClientCount: Integer read GetClientCount;
    property OnLog: TWebSocketLogEvent read FOnLog write FOnLog;
    property OnMessage: TWebSocketMessageEvent read FOnMessage write FOnMessage;
    property OnBinaryData: TWebSocketBinaryEvent read FOnBinaryData write FOnBinaryData;
    property OnError: TWebSocketErrorEvent read FOnError write FOnError;
    property OnClientConnect: TWebSocketClientConnectEvent read FOnClientConnect write FOnClientConnect;
    property OnClientDisconnect: TWebSocketClientDisconnectEvent read FOnClientDisconnect write FOnClientDisconnect;
    property OnPeriodicMessage: TWebSocketPeriodicMessageEvent read FOnPeriodicMessage write FOnPeriodicMessage;
  end;

implementation

uses
  System.DateUtils,
  System.Math,
  System.Diagnostics,
  MVCFramework.Commons,
  MVCFramework.Logger;

{ TWebSocketClient }

constructor TWebSocketClient.Create(AContext: TIdContext; const AClientId: string; AServer: TMVCWebSocketServer;
  AOwnsData: Boolean; AHandshakeHeaders: TStringList);
begin
  inherited Create;
  if AHandshakeHeaders <> nil then
    FHandshakeHeaders := AHandshakeHeaders // takes ownership
  else
  begin
    FHandshakeHeaders := TStringList.Create;
    FHandshakeHeaders.NameValueSeparator := ':';
  end;
  FContext := AContext;
  FClientId := AClientId;
  FUsername := AClientId; // Default username is ClientId (IP address)
  FServer := AServer;
  FData := nil;
  FOwnsData := AOwnsData;
  FPeriodicInterval := 0; // Will use server default
  SetLength(FGroups, 0); // Empty groups array
end;

destructor TWebSocketClient.Destroy;
begin
  FHandshakeHeaders.Free;
  FRateLimiter.Free;
  if FOwnsData and Assigned(FData) then
    FData.Free;
  inherited;
end;

function TWebSocketClient.RealClientIP: string;
var
  lPeerIP: string;
begin
  // ClientId can be the Sec-WebSocket-Protocol value (a username), so the peer IP
  // is read from the socket, not from ClientId.
  lPeerIP := '';
  if Assigned(FContext) and Assigned(FContext.Connection) and Assigned(FContext.Connection.Socket) and
    Assigned(FContext.Connection.Socket.Binding) then
    lPeerIP := FContext.Connection.Socket.Binding.PeerIP;
  Result := MVCResolveClientIP(
    Trim(FHandshakeHeaders.Values['X-Forwarded-For']),
    Trim(FHandshakeHeaders.Values['X-Real-IP']),
    lPeerIP,
    MVCTrustProxyForwardedHeaders,
    MVCTrustedProxyCount);
end;

procedure TWebSocketClient.SendText(const AMessage: string);
begin
  if Assigned(FServer) then
    FServer.SendTextToClient(Self, AMessage);
end;

procedure TWebSocketClient.SendBinary(const AData: TBytes);
begin
  if Assigned(FServer) then
    FServer.SendBinaryToClient(Self, AData);
end;

procedure TWebSocketClient.Broadcast(const AMessage: string);
begin
  if Assigned(FServer) then
    FServer.BroadcastText(AMessage);
end;

procedure TWebSocketClient.BroadcastToPeers(const AMessage: string);
begin
  if Assigned(FServer) then
    FServer.BroadcastText(AMessage, Self);
end;

function TWebSocketClient.SendTo(const AUsername: string; const AMessage: string): Boolean;
var
  LTargetClient: TWebSocketClient;
begin
  Result := False;
  if Assigned(FServer) then
  begin
    LTargetClient := FServer.FindClientByUsername(AUsername);
    if Assigned(LTargetClient) then
    begin
      FServer.SendTextToClient(LTargetClient, AMessage);
      Result := True;
    end;
  end;
end;

function TWebSocketClient.SendToGroup(const AGroupName: string; const AMessage: string): Integer;
var
  LClients: TArray<TWebSocketClient>;
  LClient: TWebSocketClient;
begin
  Result := 0;
  if Assigned(FServer) then
  begin
    LClients := FServer.GetClientsByGroup(AGroupName);
    for LClient in LClients do
    begin
      // a member whose socket is gone must not stop the others (as BroadcastText)
      try
        FServer.SendTextToClient(LClient, AMessage);
        Inc(Result);
      except
        on E: Exception do
          FServer.DoLog(Format('Error sending to %s: %s', [LClient.ClientId, E.Message]));
      end;
    end;
  end;
end;

procedure TWebSocketClient.JoinGroup(const AGroupName: string);
var
  I: Integer;
begin
  // Check if already in group
  for I := 0 to Length(FGroups) - 1 do
  begin
    if SameText(FGroups[I], AGroupName) then
      Exit; // Already in group
  end;

  // Add to group
  SetLength(FGroups, Length(FGroups) + 1);
  FGroups[Length(FGroups) - 1] := AGroupName;
end;

procedure TWebSocketClient.LeaveGroup(const AGroupName: string);
var
  I, J: Integer;
begin
  for I := 0 to Length(FGroups) - 1 do
  begin
    if SameText(FGroups[I], AGroupName) then
    begin
      // Remove this group by shifting array
      for J := I to Length(FGroups) - 2 do
        FGroups[J] := FGroups[J + 1];
      SetLength(FGroups, Length(FGroups) - 1);
      Exit;
    end;
  end;
end;

function TWebSocketClient.IsInGroup(const AGroupName: string): Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 0 to Length(FGroups) - 1 do
  begin
    if SameText(FGroups[I], AGroupName) then
    begin
      Result := True;
      Exit;
    end;
  end;
end;

function TWebSocketClient.GetConnectedUsersCount: Integer;
begin
  if Assigned(FServer) then
    Result := FServer.ClientCount
  else
    Result := 0;
end;

procedure TWebSocketClient.Disconnect(const AReason: string);
begin
  if AReason.IsEmpty then
    raise EMVCWebSocketDisconnect.Create('Client disconnected')
  else
    raise EMVCWebSocketDisconnect.Create(AReason);
end;

{ TMVCWebSocketServer }

constructor TMVCWebSocketServer.Create(APort: Integer);
begin
  inherited Create(nil);
  DefaultPort := APort;
  OnExecute := OnExecuteEvent;
  FClients := TObjectList<TWebSocketClient>.Create(True); // Owns objects
  FClientsLock := TCriticalSection.Create;
  FPeriodicMessageInterval := 0; // Disabled by default
  FMaxPayloadLength := DEFAULT_MAX_PAYLOAD_LENGTH;
  FHandshakeTimeoutMs := DEFAULT_HANDSHAKE_TIMEOUT_MS;
  FMaxHandshakeHeaders := DEFAULT_MAX_HANDSHAKE_HEADERS;
  FFrameReadTimeoutMs := DEFAULT_FRAME_READ_TIMEOUT_MS;
  FMaxMessagesPerSecond := DEFAULT_MAX_MESSAGES_PER_SECOND;
  FMaxBytesPerSecond := DEFAULT_MAX_BYTES_PER_SECOND;
end;

destructor TMVCWebSocketServer.Destroy;
begin
  FClientsLock.Free;
  FClients.Free;
  inherited;
end;

procedure TMVCWebSocketServer.DoLog(const AMessage: string);
begin
  if Assigned(FOnLog) then
    FOnLog(AMessage);
end;

procedure TMVCWebSocketServer.DoMessage(AClient: TWebSocketClient; const AMessage: string);
begin
  if Assigned(FOnMessage) then
    FOnMessage(AClient, AMessage);
end;

procedure TMVCWebSocketServer.DoBinaryData(AClient: TWebSocketClient; const AData: TBytes);
begin
  if Assigned(FOnBinaryData) then
    FOnBinaryData(AClient, AData);
end;

procedure TMVCWebSocketServer.DoError(AClient: TWebSocketClient; const AError: string);
begin
  if Assigned(FOnError) then
    FOnError(AClient, AError);
end;

procedure TMVCWebSocketServer.DoClientConnect(AClient: TWebSocketClient);
begin
  if Assigned(FOnClientConnect) then
    FOnClientConnect(AClient);
end;

procedure TMVCWebSocketServer.DoClientDisconnect(AClient: TWebSocketClient);
begin
  if Assigned(FOnClientDisconnect) then
    FOnClientDisconnect(AClient);
end;

procedure TMVCWebSocketServer.HandleTextMessage(AClient: TWebSocketClient; const AMessage: string);
begin
  // Default: do nothing (user should handle in OnMessage event or override this)
end;

procedure TMVCWebSocketServer.HandleBinaryData(AClient: TWebSocketClient; const AData: TBytes);
begin
  // Default: do nothing (user should handle in OnBinaryData event or override this)
end;

function TMVCWebSocketServer.GetClientCount: Integer;
begin
  FClientsLock.Enter;
  try
    Result := FClients.Count;
  finally
    FClientsLock.Leave;
  end;
end;

function TMVCWebSocketServer.PerformHandshake(AContext: TIdContext; out AClientId: string; out AHeaders: TStringList): Boolean;
var
  LRequestLine, LLine: string;
  LHeaders: TStringList;
  LWebSocketKey, LAcceptKey, LProtocol: string;
  LIOHandler: TIdIOHandler;
begin
  Result := False;
  AHeaders := nil;
  LIOHandler := AContext.Connection.IOHandler;
  LHeaders := TStringList.Create;
  LHeaders.NameValueSeparator := ':'; // lets the app do HandshakeHeaders.Values['Origin']
  try
    // Bound the handshake: a peer that never sends a complete request must not
    // hold this thread forever (see HandshakeTimeoutMs)
    if FHandshakeTimeoutMs > 0 then
      LIOHandler.ReadTimeout := FHandshakeTimeoutMs;

    // Read HTTP request
    LRequestLine := LIOHandler.ReadLn(IndyTextEncoding_UTF8);
    if not LRequestLine.StartsWith('GET ') then
      Exit;

    // Read all headers
    while True do
    begin
      LLine := LIOHandler.ReadLn(IndyTextEncoding_UTF8);
      if LLine = '' then
        Break;
      if (FMaxHandshakeHeaders > 0) and (LHeaders.Count >= FMaxHandshakeHeaders) then
        Exit; // too many headers: treat as a failed handshake
      LHeaders.Add(LLine);
    end;

    // Find required headers
    LWebSocketKey := '';
    LProtocol := '';
    for LLine in LHeaders do
    begin
      if LLine.StartsWith('Sec-WebSocket-Key:', True) then
      begin
        LWebSocketKey := LLine.Substring(18).Trim;
      end
      else if LLine.StartsWith('Sec-WebSocket-Protocol:', True) then
      begin
        LProtocol := LLine.Substring(23).Trim;
      end;
    end;

    if LWebSocketKey.IsEmpty then
      Exit;

    // Calculate accept key
    LAcceptKey := TMVCWebSocketHandshake.CalculateAcceptKey(LWebSocketKey);

    // Extract client ID from protocol header (format: "chat-username")
    if not LProtocol.IsEmpty then
    begin
      if LProtocol.StartsWith('chat-') then
        AClientId := LProtocol.Substring(5) // Extract username after "chat-"
      else
        AClientId := LProtocol; // Use protocol as-is if not chat format
    end
    else
    begin
      // Fallback to IP if no protocol specified
      AClientId := AContext.Connection.Socket.Binding.PeerIP;
    end;

    // Send 101 Switching Protocols response
    LIOHandler.WriteLn('HTTP/1.1 101 Switching Protocols');
    LIOHandler.WriteLn('Upgrade: websocket');
    LIOHandler.WriteLn('Connection: Upgrade');
    LIOHandler.WriteLn('Sec-WebSocket-Accept: ' + LAcceptKey);

    // Echo back the protocol if client sent one
    if not LProtocol.IsEmpty then
      LIOHandler.WriteLn('Sec-WebSocket-Protocol: ' + LProtocol);

    LIOHandler.WriteLn(''); // Empty line to end headers

    // CRITICAL: Clear buffer after handshake
    LIOHandler.InputBuffer.Clear;

    // Handshake done: from now on the timeout only bounds a frame that has already
    // started (ProcessFrames waits for idle connections with Readable(), not ReadTimeout)
    if FFrameReadTimeoutMs > 0 then
      LIOHandler.ReadTimeout := FFrameReadTimeoutMs
    else
      LIOHandler.ReadTimeout := IdTimeoutDefault;

    AHeaders := LHeaders; // ownership moves to the caller (the client frees it)
    LHeaders := nil;
    Result := True;
  finally
    LHeaders.Free; // nil-safe: frees only on the failure paths
  end;
end;

procedure TMVCWebSocketServer.ProcessFrames(AClient: TWebSocketClient);
var
  LFrame: TMVCWebSocketFrame;
  LResponseFrame: TMVCWebSocketFrame;
  LIOHandler: TIdIOHandler;
  LMessage: string;
  LLastPeriodicMessageTime: TDateTime;
  LPeriodicMessage: string;
  LReadTimeout: Integer;
  LClientInterval: Integer;
begin
  LIOHandler := AClient.Context.Connection.IOHandler;
  LLastPeriodicMessageTime := Now;

  while AClient.Context.Connection.Connected do
  begin
    try
      // Get current interval for this client (can change during connection)
      // If client has specific interval set, use it, otherwise use server default
      if AClient.PeriodicInterval > 0 then
        LClientInterval := AClient.PeriodicInterval
      else
        LClientInterval := FPeriodicMessageInterval;

      // Update read timeout dynamically
      if LClientInterval > 0 then
        LReadTimeout := Min(100, LClientInterval div 10)
      else
        LReadTimeout := 100;

      // Check if we need to send periodic message
      if (LClientInterval > 0) and Assigned(FOnPeriodicMessage) and
         (MilliSecondsBetween(Now, LLastPeriodicMessageTime) >= LClientInterval) then
      begin
        // Call event with message passed by reference
        LPeriodicMessage := '';
        FOnPeriodicMessage(AClient, LPeriodicMessage);

        // If interval was changed inside the callback, update it
        AClient.PeriodicInterval := LClientInterval;

        if not LPeriodicMessage.IsEmpty then
        begin
          LResponseFrame := TMVCWebSocketFrameParser.CreateTextFrame(LPeriodicMessage, False);
          TMVCWebSocketFrameParser.WriteFrame(LIOHandler, LResponseFrame);
        end;
        LLastPeriodicMessageTime := Now;
      end;

      // Wait for data with dynamic timeout
      if not LIOHandler.InputBufferIsEmpty or LIOHandler.Readable(LReadTimeout) then
      begin
        // Read frame (server side, expecting masked frames from client)
        LFrame := TMVCWebSocketFrameParser.ParseFrame(LIOHandler, True, FMaxPayloadLength);

        // Close does not count: it ends the connection anyway. Ping does, since each one
        // makes the server write a Pong.
        if (LFrame.Opcode <> TMVCWebSocketOpcode.Close) and Assigned(AClient.FRateLimiter) and
          not AClient.FRateLimiter.RecordMessage(Length(LFrame.Payload)) then
        begin
          CloseForRateLimit(AClient);
          Break;
        end;

        case LFrame.Opcode of
          TMVCWebSocketOpcode.Text:
          begin
            // Get text message
            LMessage := TEncoding.UTF8.GetString(LFrame.Payload);
            DoMessage(AClient, LMessage);

            // Handle message
            HandleTextMessage(AClient, LMessage);
          end;

          TMVCWebSocketOpcode.Binary:
          begin
            DoBinaryData(AClient, LFrame.Payload);

            // Handle binary data
            HandleBinaryData(AClient, LFrame.Payload);
          end;

          TMVCWebSocketOpcode.Close:
          begin
            DoLog(Format('Client %s closing connection', [AClient.ClientId]));

            // Echo close frame
            LResponseFrame := TMVCWebSocketFrameParser.CreateCloseFrame(
              TMVCWebSocketCloseCode.NormalClosure, 'Goodbye');
            TMVCWebSocketFrameParser.WriteFrame(LIOHandler, LResponseFrame);
            Break;
          end;

          TMVCWebSocketOpcode.Ping:
          begin
            DoLog(Format('Ping from %s', [AClient.ClientId]));

            // Respond with pong
            LResponseFrame := TMVCWebSocketFrameParser.CreatePongFrame(LFrame.Payload, False);
            TMVCWebSocketFrameParser.WriteFrame(LIOHandler, LResponseFrame);
          end;

          TMVCWebSocketOpcode.Pong:
          begin
            DoLog(Format('Pong from %s', [AClient.ClientId]));
          end;
        end;
      end;

    except
      on E: EMVCWebSocketDisconnect do
      begin
        // Client requested disconnection - terminate cleanly
        DoLog(Format('Client %s disconnected: %s', [AClient.ClientId, E.Message]));
        Break;
      end;
      on E: Exception do
      begin
        DoError(AClient, E.Message);
        Break;
      end;
    end;
  end;
end;

procedure TMVCWebSocketServer.CloseForRateLimit(AClient: TWebSocketClient);
var
  LIOHandler: TIdIOHandler;
  LMessage: string;
  LWait: TStopwatch;
begin
  LMessage := Format('WebSocket client %s exceeded the inbound rate limit: closing with 1008 Policy Violation',
    [AClient.ClientId]);
  DoLog(LMessage);
  LogW(LMessage);
  LIOHandler := AClient.Context.Connection.IOHandler;
  TMVCWebSocketFrameParser.WriteFrame(LIOHandler,
    TMVCWebSocketFrameParser.CreateCloseFrame(TMVCWebSocketCloseCode.PolicyViolation, 'Rate limit exceeded'));
  // Discard input until the client answers the Close by closing its side (2 s at most):
  // a socket closed with unread input sends RST, which can destroy the Close frame
  // before the client reads it, and the client would see a reset instead of 1008.
  LWait := TStopwatch.StartNew;
  try
    while (LWait.ElapsedMilliseconds < 2000) and not LIOHandler.ClosedGracefully do
    begin
      LIOHandler.InputBuffer.Clear;
      LIOHandler.CheckForDataOnSource(100);
    end;
  except
    // the peer is already gone: nothing left to wait for
  end;
end;

procedure TMVCWebSocketServer.OnExecuteEvent(AContext: TIdContext);
var
  LClientId: string;
  LClient: TWebSocketClient;
  LHandshakeHeaders: TStringList;
begin
  LClient := nil;
  try
    // Perform WebSocket handshake
    if PerformHandshake(AContext, LClientId, LHandshakeHeaders) then
    begin
      DoLog(Format('WebSocket handshake successful for %s', [LClientId]));

      // Create client object (takes ownership of the handshake headers)
      try
        LClient := TWebSocketClient.Create(AContext, LClientId, Self, True, LHandshakeHeaders);
      except
        LHandshakeHeaders.Free;
        raise;
      end;

      // Inbound rate limit, read now: a change applies to the connections opened afterwards
      if (FMaxMessagesPerSecond > 0) and (FMaxBytesPerSecond > 0) then
        LClient.FRateLimiter := TMVCConnectionRateLimiter.Create(LClientId, FMaxMessagesPerSecond, FMaxBytesPerSecond);

      // Add to clients list
      FClientsLock.Enter;
      try
        FClients.Add(LClient);
      finally
        FClientsLock.Leave;
      end;


      // Notify client connected
      DoClientConnect(LClient);
      // Process WebSocket frames
      ProcessFrames(LClient);
    end
    else
    begin
      DoLog(Format('Handshake failed for %s', [LClientId]));
    end;

  finally
    if LClient <> nil then
    begin
      DoLog(Format('Client disconnected: %s', [LClient.ClientId]));

      // Notify client disconnected. The handler may write to this client's socket,
      // which is often already closed: an exception here must not skip the Remove
      // below, or a dead client stays in the list and the next send to it is an AV.
      try
        DoClientDisconnect(LClient);
      except
        on E: Exception do
          DoLog(Format('OnClientDisconnect raised for %s: %s', [LClient.ClientId, E.Message]));
      end;

      // Remove from clients list (will be freed automatically)
      FClientsLock.Enter;
      try
        FClients.Remove(LClient);
      finally
        FClientsLock.Leave;
      end;
    end;

    // Close the connection explicitly. Without this Indy calls OnExecute again on the
    // same socket after a failed handshake (timeout, too many headers) or after a
    // protocol error in ProcessFrames (oversized frame): the offending connection would
    // never be closed, it would just re-enter the handshake and burn another timeout.
    try
      if AContext.Connection.Connected then
        AContext.Connection.Disconnect;
    except
      // the peer may already be gone - not an error
    end;
  end;
end;

procedure TMVCWebSocketServer.BroadcastText(const AMessage: string; AExcludeClient: TWebSocketClient);
var
  LClient: TWebSocketClient;
  LFrame: TMVCWebSocketFrame;
begin
  LFrame := TMVCWebSocketFrameParser.CreateTextFrame(AMessage, False);

  FClientsLock.Enter;
  try
    for LClient in FClients do
    begin
      if LClient <> AExcludeClient then
      begin
        try
          TMVCWebSocketFrameParser.WriteFrame(LClient.Context.Connection.IOHandler, LFrame);
        except
          on E: Exception do
            DoLog(Format('Error broadcasting to %s: %s', [LClient.ClientId, E.Message]));
        end;
      end;
    end;
  finally
    FClientsLock.Leave;
  end;
end;

procedure TMVCWebSocketServer.BroadcastBinary(const AData: TBytes; AExcludeClient: TWebSocketClient);
var
  LClient: TWebSocketClient;
  LFrame: TMVCWebSocketFrame;
begin
  LFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(AData, False);

  FClientsLock.Enter;
  try
    for LClient in FClients do
    begin
      if LClient <> AExcludeClient then
      begin
        try
          TMVCWebSocketFrameParser.WriteFrame(LClient.Context.Connection.IOHandler, LFrame);
        except
          on E: Exception do
            DoLog(Format('Error broadcasting to %s: %s', [LClient.ClientId, E.Message]));
        end;
      end;
    end;
  finally
    FClientsLock.Leave;
  end;
end;

procedure TMVCWebSocketServer.SendTextToClient(AClient: TWebSocketClient; const AMessage: string);
var
  LFrame: TMVCWebSocketFrame;
begin
  LFrame := TMVCWebSocketFrameParser.CreateTextFrame(AMessage, False);
  TMVCWebSocketFrameParser.WriteFrame(AClient.Context.Connection.IOHandler, LFrame);
end;

procedure TMVCWebSocketServer.SendBinaryToClient(AClient: TWebSocketClient; const AData: TBytes);
var
  LFrame: TMVCWebSocketFrame;
begin
  LFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(AData, False);
  TMVCWebSocketFrameParser.WriteFrame(AClient.Context.Connection.IOHandler, LFrame);
end;

function TMVCWebSocketServer.FindClientByUsername(const AUsername: string): TWebSocketClient;
var
  LClient: TWebSocketClient;
begin
  Result := nil;
  FClientsLock.Enter;
  try
    for LClient in FClients do
    begin
      if SameText(LClient.Username, AUsername) then
      begin
        Result := LClient;
        Exit;
      end;
    end;
  finally
    FClientsLock.Leave;
  end;
end;

function TMVCWebSocketServer.GetClientsByGroup(const AGroupName: string): TArray<TWebSocketClient>;
var
  LClient: TWebSocketClient;
  LList: TList<TWebSocketClient>;
begin
  LList := TList<TWebSocketClient>.Create;
  try
    FClientsLock.Enter;
    try
      for LClient in FClients do
      begin
        if LClient.IsInGroup(AGroupName) then
          LList.Add(LClient);
      end;
    finally
      FClientsLock.Leave;
    end;
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

function TMVCWebSocketServer.GetConnectedUsernames: TArray<string>;
var
  LClient: TWebSocketClient;
  LList: TList<string>;
begin
  LList := TList<string>.Create;
  try
    FClientsLock.Enter;
    try
      for LClient in FClients do
        LList.Add(LClient.Username);
    finally
      FClientsLock.Leave;
    end;
    Result := LList.ToArray;
  finally
    LList.Free;
  end;
end;

end.
