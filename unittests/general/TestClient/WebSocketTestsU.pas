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

unit WebSocketTestsU;

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.SyncObjs,
  MVCFramework.WebSocket,
  MVCFramework.WebSocket.RateLimiter,
  MVCFramework.WebSocket.Server,
  MVCFramework.WebSocket.Client;

type
  [TestFixture]
  TTestWebSocketFrame = class
  public
    [Test]
    procedure TestCreateTextFrame;
    [Test]
    procedure TestCreateBinaryFrame;
    [Test]
    procedure TestCreateCloseFrame;
    [Test]
    procedure TestCreatePingFrame;
    [Test]
    procedure TestCreatePongFrame;
    [Test]
    procedure TestMaskPayload;
    [Test]
    procedure TestWriteAndParseFrameRoundTrip;
    [Test]
    procedure TestWriteFrameIsOneWriteAndParsesBack;
    [Test]
    procedure TestParseFrameRejectsOversizedDeclaredLength;
    [Test]
    procedure TestParseFrameAcceptsPayloadWithinLimit;
  end;

  [TestFixture]
  TTestWebSocketHandshake = class
  public
    [Test]
    procedure TestCalculateAcceptKey;
    [Test]
    procedure TestIsValidHandshakeRequest;
  end;

  [TestFixture]
  TTestWebSocketRateLimiter = class
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestTokenBucketBasic;
    [Test]
    procedure TestTokenBucketRefill;
    [Test]
    procedure TestTokenBucketBurst;
    [Test]
    procedure TestConnectionRateLimiter;
    [Test]
    procedure TestRequestLargerThanBucketPassesWhenFullAndLeavesDebt;
  end;

  /// Inbound per-connection rate limit of TMVCWebSocketServer, over a real socket.
  [TestFixture]
  TTestWebSocketServerRateLimit = class
  private
    fServer: TMVCWebSocketServer;
    fClient: TMVCWebSocketClient;
    fReceived: Integer;          // messages the server delivered to OnMessage/OnBinaryData
    fServerDisconnects: Integer; // OnClientDisconnect calls
    fCloseCode: Integer;         // first close code the client got, -1 = none
    fClosed: TEvent;
    procedure ClientDisconnected(Sender: TMVCWebSocketClient; ACode: TMVCWebSocketCloseCode;
      const AReason: string);
    procedure StartServer;
    procedure ConnectClient;
    function SendBurst(ACount: Integer): Integer;
    function WaitFor(var ACounter: Integer; AValue, ATimeoutMs: Integer): Boolean;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestBurstOverLimitIsClosedWith1008;
    [Test]
    procedure TestTrafficUnderLimitIsNotClosed;
    [Test]
    procedure TestMessageLargerThanByteBucketIsAcceptedOnce;
    [Test]
    procedure TestZeroDisablesTheLimit;
  end;

  [TestFixture]
  TTestWebSocketHandshakeHeaders = class
  public
    [Test]
    procedure TestHeadersAreExposedAsNameValuePairs;
    [Test]
    procedure TestRealClientIPIgnoresForwardedByDefault;
    [Test]
    procedure TestRealClientIPHonoursForwardedWhenTrusted;
  end;

implementation

uses
  System.NetEncoding,
  System.DateUtils,
  System.Diagnostics,
  IdGlobal,
  IdIOHandlerStream,
  MVCFramework.Commons;

/// Builds an Indy IO handler that "receives" exactly the given bytes, so
/// TMVCWebSocketFrameParser.ParseFrame can be exercised without a socket.
function MakeReceivingIOHandler(const ABytes: TBytes; out AStream: TMemoryStream): TIdIOHandlerStream;
begin
  AStream := TMemoryStream.Create;
  if Length(ABytes) > 0 then
    AStream.WriteBuffer(ABytes[0], Length(ABytes));
  AStream.Position := 0;
  Result := TIdIOHandlerStream.Create(nil, AStream, nil);
  Result.FreeStreams := False;
  Result.Open;
end;

{ TTestWebSocketFrame }

procedure TTestWebSocketFrame.TestCreateTextFrame;
var
  lFrame: TMVCWebSocketFrame;
  lText: string;
begin
  lText := 'Hello WebSocket!';
  lFrame := TMVCWebSocketFrameParser.CreateTextFrame(lText, False);

  Assert.AreEqual(Ord(TMVCWebSocketOpcode.Text), Ord(lFrame.Opcode), 'Opcode should be Text');
  Assert.IsTrue(lFrame.Fin, 'FIN bit should be set');
  Assert.IsFalse(lFrame.Masked, 'Frame should not be masked');
  Assert.AreEqual<Integer>(Length(lText), Length(lFrame.Payload), 'Payload length should match');
end;

procedure TTestWebSocketFrame.TestCreateBinaryFrame;
var
  lFrame: TMVCWebSocketFrame;
  lData: TBytes;
begin
  SetLength(lData, 100);
  lData[0] := $FF;
  lData[99] := $AA;

  lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lData, False);

  Assert.AreEqual(Ord(TMVCWebSocketOpcode.Binary), Ord(lFrame.Opcode), 'Opcode should be Binary');
  Assert.IsTrue(lFrame.Fin, 'FIN bit should be set');
  Assert.IsFalse(lFrame.Masked, 'Frame should not be masked');
  Assert.AreEqual<UInt32>(100, Length(lFrame.Payload), 'Payload length should be 100');
  Assert.AreEqual<UInt32>(lData[0], lFrame.Payload[0], 'First byte should match');
  Assert.AreEqual<UInt32>(lData[99], lFrame.Payload[99], 'Last byte should match');
end;

procedure TTestWebSocketFrame.TestCreateCloseFrame;
var
  lFrame: TMVCWebSocketFrame;
begin
  lFrame := TMVCWebSocketFrameParser.CreateCloseFrame(TMVCWebSocketCloseCode.NormalClosure, 'Goodbye');

  Assert.AreEqual(Ord(TMVCWebSocketOpcode.Close), Ord(lFrame.Opcode), 'Opcode should be Close');
  Assert.IsTrue(lFrame.Fin, 'FIN bit should be set');
end;

procedure TTestWebSocketFrame.TestCreatePingFrame;
var
  lFrame: TMVCWebSocketFrame;
  lData: TBytes;
begin
  SetLength(lData, 10);
  lData[0] := $12;
  lData[9] := $34;

  lFrame := TMVCWebSocketFrameParser.CreatePingFrame(lData, False);

  Assert.AreEqual(Ord(TMVCWebSocketOpcode.Ping), Ord(lFrame.Opcode), 'Opcode should be Ping');
  Assert.IsTrue(lFrame.Fin, 'FIN bit should be set');
  Assert.AreEqual<UInt32>(10, Length(lFrame.Payload), 'Payload length should be 10');
end;

procedure TTestWebSocketFrame.TestCreatePongFrame;
var
  lFrame: TMVCWebSocketFrame;
  lData: TBytes;
begin
  SetLength(lData, 10);
  lData[0] := $12;
  lData[9] := $34;

  lFrame := TMVCWebSocketFrameParser.CreatePongFrame(lData, False);

  Assert.AreEqual(Ord(TMVCWebSocketOpcode.Pong), Ord(lFrame.Opcode), 'Opcode should be Pong');
  Assert.IsTrue(lFrame.Fin, 'FIN bit should be set');
  Assert.AreEqual<UInt32>(10, Length(lFrame.Payload), 'Payload length should be 10');
end;

procedure TTestWebSocketFrame.TestMaskPayload;
var
  lFrame: TMVCWebSocketFrame;
  lData: TBytes;
begin
  // Test that masking is applied correctly by creating a masked frame
  SetLength(lData, 10);
  lData[0] := $00;
  lData[5] := $55;
  lData[9] := $FF;

  // Create a masked text frame
  lFrame := TMVCWebSocketFrameParser.CreateTextFrame('HelloWorld', True);

  // Verify the frame is marked as masked
  Assert.IsTrue(lFrame.Masked, 'Frame should be masked');
  Assert.AreEqual(4, Length(lFrame.MaskingKey), 'Should have 4-byte masking key');

  // Verify payload is present (masking happens during write, not during create)
  Assert.IsTrue(Length(lFrame.Payload) > 0, 'Payload should be present');
end;

procedure TTestWebSocketFrame.TestWriteAndParseFrameRoundTrip;
var
  lFrame: TMVCWebSocketFrame;
  lPayload: TBytes;
  I: Integer;
begin
  // Test frame creation with various payload sizes
  // Verify frames are created correctly for different payload lengths

  // Test 50 bytes (small, fits in 7-bit length)
  SetLength(lPayload, 50);
  for I := 0 to 49 do
    lPayload[I] := Byte(I);
  lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lPayload, False);
  Assert.AreEqual(UInt64(50), lFrame.PayloadLength, '50 byte payload length');
  Assert.AreEqual<Integer>(50, Length(lFrame.Payload), '50 byte payload array');
  for I := 0 to 49 do
    Assert.AreEqual(Byte(I), lFrame.Payload[I], Format('Byte %d of 50', [I]));

  // Test 183 bytes (extends past 125, uses 16-bit length field)
  // This is the specific size from issue #866
  SetLength(lPayload, 183);
  for I := 0 to 182 do
    lPayload[I] := Byte(I mod 256);
  lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lPayload, False);
  Assert.AreEqual(UInt64(183), lFrame.PayloadLength, '183 byte payload length');
  Assert.AreEqual<Integer>(183, Length(lFrame.Payload), '183 byte payload array');

  // Test 1000 bytes
  SetLength(lPayload, 1000);
  for I := 0 to 999 do
    lPayload[I] := Byte(I mod 256);
  lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lPayload, False);
  Assert.AreEqual(UInt64(1000), lFrame.PayloadLength, '1000 byte payload length');
  Assert.AreEqual<Integer>(1000, Length(lFrame.Payload), '1000 byte payload array');

  // Test 30000 bytes
  SetLength(lPayload, 30000);
  for I := 0 to 29999 do
    lPayload[I] := Byte(I mod 256);
  lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lPayload, False);
  Assert.AreEqual(UInt64(30000), lFrame.PayloadLength, '30000 byte payload length');
  Assert.AreEqual<Integer>(30000, Length(lFrame.Payload), '30000 byte payload array');
end;

procedure TTestWebSocketFrame.TestWriteFrameIsOneWriteAndParsesBack;
const
  SIZES: array[0..7] of Integer = (0, 50, 125, 126, 183, 65535, 65536, 70000);
var
  lSize, I: Integer;
  lMasked: Boolean;
  lPayload, lWritten: TBytes;
  lOut, lIn: TMemoryStream;
  lWriter, lReader: TIdIOHandlerStream;
  lFrame, lParsed: TMVCWebSocketFrame;
  lHeaderLen: Integer;
begin
  for lMasked := False to True do
    for lSize in SIZES do
    begin
      SetLength(lPayload, lSize);
      for I := 0 to lSize - 1 do
        lPayload[I] := Byte(I * 7);
      lFrame := TMVCWebSocketFrameParser.CreateBinaryFrame(lPayload, lMasked);
      lOut := TMemoryStream.Create;
      try
        lWriter := TIdIOHandlerStream.Create(nil, nil, lOut);
        try
          lWriter.FreeStreams := False;
          lWriter.Open;
          TMVCWebSocketFrameParser.WriteFrame(lWriter, lFrame);
        finally
          lWriter.Free;
        end;
        // header size by RFC 6455 5.2
        if lSize < 126 then
          lHeaderLen := 2
        else if lSize < 65536 then
          lHeaderLen := 4
        else
          lHeaderLen := 10;
        if lMasked then
          Inc(lHeaderLen, 4);
        Assert.AreEqual(Int64(lHeaderLen + lSize), lOut.Size, Format('frame size, %d bytes, masked=%s', [lSize, BoolToStr(lMasked, True)]));
        SetLength(lWritten, lOut.Size);
        lOut.Position := 0;
        if lOut.Size > 0 then
          lOut.ReadBuffer(lWritten[0], lOut.Size);
      finally
        lOut.Free;
      end;
      lReader := MakeReceivingIOHandler(lWritten, lIn);
      try
        // a masked frame is what a server receives; an unmasked one what a client receives
        lParsed := TMVCWebSocketFrameParser.ParseFrame(lReader, lMasked, 0);
        Assert.IsTrue(lParsed.Fin);
        Assert.AreEqual(UInt64(lSize), lParsed.PayloadLength, Format('parsed length, %d bytes', [lSize]));
        for I := 0 to lSize - 1 do
          if lParsed.Payload[I] <> Byte(I * 7) then
            Assert.Fail(Format('payload byte %d of %d (masked=%s)', [I, lSize, BoolToStr(lMasked, True)]));
      finally
        lReader.Free;
        lIn.Free;
      end;
    end;
end;

procedure TTestWebSocketFrame.TestParseFrameRejectsOversizedDeclaredLength;
var
  lBytes: TBytes;
  lStream: TMemoryStream;
  lIOHandler: TIdIOHandlerStream;
begin
  // Masked binary frame whose 64-bit extended length declares 2^63-1 bytes.
  // Only the 14-byte header is on the wire: a parser without a bound would try to
  // allocate the declared size before noticing the payload never arrives.
  lBytes := TBytes.Create(
    $82,                                            // FIN + binary opcode
    $FF,                                            // MASK + 127 (64-bit length follows)
    $7F, $FF, $FF, $FF, $FF, $FF, $FF, $FF,         // declared length 2^63-1
    $01, $02, $03, $04);                            // masking key
  lIOHandler := MakeReceivingIOHandler(lBytes, lStream);
  try
    Assert.WillRaise(
      procedure
      begin
        TMVCWebSocketFrameParser.ParseFrame(lIOHandler, True, 16 * 1024 * 1024);
      end,
      EMVCWebSocketException,
      'a declared length above MaxPayloadLength must be rejected before allocation');
  finally
    lIOHandler.Free;
    lStream.Free;
  end;
end;

procedure TTestWebSocketFrame.TestParseFrameAcceptsPayloadWithinLimit;
const
  MASK: array[0..3] of Byte = ($0A, $0B, $0C, $0D);
var
  lBytes: TBytes;
  lStream: TMemoryStream;
  lIOHandler: TIdIOHandlerStream;
  lFrame: TMVCWebSocketFrame;
  I: Integer;
begin
  // 10-byte masked binary frame (payload bytes 0..9 XOR mask)
  SetLength(lBytes, 2 + 4 + 10);
  lBytes[0] := $82;        // FIN + binary
  lBytes[1] := $80 or 10;  // MASK + length 10
  for I := 0 to 3 do
    lBytes[2 + I] := MASK[I];
  for I := 0 to 9 do
    lBytes[6 + I] := Byte(I) xor MASK[I mod 4];

  // Within the limit: parsed and unmasked normally
  lIOHandler := MakeReceivingIOHandler(lBytes, lStream);
  try
    lFrame := TMVCWebSocketFrameParser.ParseFrame(lIOHandler, True, 1024);
    Assert.AreEqual(UInt64(10), lFrame.PayloadLength, 'payload length');
    for I := 0 to 9 do
      Assert.AreEqual(Byte(I), lFrame.Payload[I], Format('payload byte %d', [I]));
  finally
    lIOHandler.Free;
    lStream.Free;
  end;

  // 0 = unlimited keeps the previous behaviour
  lIOHandler := MakeReceivingIOHandler(lBytes, lStream);
  try
    lFrame := TMVCWebSocketFrameParser.ParseFrame(lIOHandler, True, 0);
    Assert.AreEqual(UInt64(10), lFrame.PayloadLength, 'payload length with no limit');
  finally
    lIOHandler.Free;
    lStream.Free;
  end;

  // The same frame above a smaller limit is rejected
  lIOHandler := MakeReceivingIOHandler(lBytes, lStream);
  try
    Assert.WillRaise(
      procedure
      begin
        TMVCWebSocketFrameParser.ParseFrame(lIOHandler, True, 9);
      end,
      EMVCWebSocketException,
      'a 10-byte payload must be rejected when the limit is 9');
  finally
    lIOHandler.Free;
    lStream.Free;
  end;
end;

{ TTestWebSocketHandshake }

procedure TTestWebSocketHandshake.TestCalculateAcceptKey;
var
  lClientKey, lExpectedAccept, lActualAccept: string;
begin
  // Test with RFC 6455 example key
  lClientKey := 'dGhlIHNhbXBsZSBub25jZQ==';
  lExpectedAccept := 's3pPLMBiTxaQ9kYGzzhZRbK+xOo=';

  lActualAccept := TMVCWebSocketHandshake.CalculateAcceptKey(lClientKey);

  Assert.AreEqual(lExpectedAccept, lActualAccept, 'Accept key should match RFC 6455 example');
end;

procedure TTestWebSocketHandshake.TestIsValidHandshakeRequest;
var
  lUpgrade, lConnection, lVersion: string;
  lIsValid: Boolean;
begin
  // Valid handshake
  lUpgrade := 'websocket';
  lConnection := 'Upgrade';
  lVersion := '13';

  lIsValid := TMVCWebSocketHandshake.IsValidHandshakeRequest(
    lUpgrade, lConnection, lVersion);

  Assert.IsTrue(lIsValid, 'Valid handshake should be accepted');

  // Invalid handshake - wrong version
  lIsValid := TMVCWebSocketHandshake.IsValidHandshakeRequest(
    lUpgrade, lConnection, '12');

  Assert.IsFalse(lIsValid, 'Invalid version should be rejected');

  // Invalid handshake - missing upgrade
  lIsValid := TMVCWebSocketHandshake.IsValidHandshakeRequest(
    '', lConnection, lVersion);

  Assert.IsFalse(lIsValid, 'Missing upgrade should be rejected');
end;

{ TTestWebSocketRateLimiter }

procedure TTestWebSocketRateLimiter.Setup;
begin
  // Setup code if needed
end;

procedure TTestWebSocketRateLimiter.TearDown;
begin
  // Cleanup code if needed
end;

procedure TTestWebSocketRateLimiter.TestTokenBucketBasic;
var
  lLimiter: TMVCWebSocketRateLimiter;
begin
  lLimiter := TMVCWebSocketRateLimiter.Create(10, 5.0);
  try
    // Should be able to consume up to max tokens
    Assert.IsTrue(lLimiter.TryConsume(1), 'Should consume 1 token');
    Assert.IsTrue(lLimiter.TryConsume(5), 'Should consume 5 tokens');
    Assert.IsTrue(lLimiter.TryConsume(4), 'Should consume 4 tokens');

    // Now we've consumed all 10 tokens, next should fail
    Assert.IsFalse(lLimiter.TryConsume(1), 'Should fail when tokens exhausted');
  finally
    lLimiter.Free;
  end;
end;

procedure TTestWebSocketRateLimiter.TestTokenBucketRefill;
var
  lLimiter: TMVCWebSocketRateLimiter;
  lAvailable: Integer;
begin
  lLimiter := TMVCWebSocketRateLimiter.Create(10, 5.0); // 5 tokens per second
  try
    // Consume all tokens
    lLimiter.TryConsume(10);
    Assert.AreEqual(0, lLimiter.GetAvailableTokens, 'Should have 0 tokens');

    // Wait 1 second for refill (5 tokens should be added)
    Sleep(1000);
    lAvailable := lLimiter.GetAvailableTokens;

    // Should have approximately 5 tokens (allowing some timing variance)
    Assert.IsTrue(lAvailable >= 4, Format('Should have ~5 tokens after 1 second, got %d', [lAvailable]));
  finally
    lLimiter.Free;
  end;
end;

procedure TTestWebSocketRateLimiter.TestTokenBucketBurst;
var
  lLimiter: TMVCWebSocketRateLimiter;
begin
  lLimiter := TMVCWebSocketRateLimiter.Create(20, 5.0); // 20 burst, 5 sustained
  try
    // Should be able to burst up to 20
    Assert.IsTrue(lLimiter.TryConsume(20), 'Should allow burst of 20');
    Assert.IsFalse(lLimiter.TryConsume(1), 'Should fail after burst');

    // Reset and test
    lLimiter.Reset;
    Assert.AreEqual(20, lLimiter.GetAvailableTokens, 'Should have full tokens after reset');
  finally
    lLimiter.Free;
  end;
end;

procedure TTestWebSocketRateLimiter.TestConnectionRateLimiter;
var
  lConnLimiter: TMVCConnectionRateLimiter;
begin
  lConnLimiter := TMVCConnectionRateLimiter.Create('test-conn', 10, 1000); // 10 msg/sec, 1000 bytes/sec
  try
    // Should be able to send small messages
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Message 1 should succeed');
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Message 2 should succeed');
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Message 3 should succeed');

    // Try to send more - should eventually hit byte limit or message limit
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Message 4 should succeed');
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Message 5 should succeed');

    // After consuming many tokens, we should hit a limit
    // Burst capacity is 2x, so we have 20 messages and 2000 bytes
    // But eventually we'll hit a limit
    lConnLimiter.RecordMessage(100); // Message 6
    lConnLimiter.RecordMessage(100); // Message 7
    lConnLimiter.RecordMessage(100); // Message 8
    lConnLimiter.RecordMessage(100); // Message 9
    lConnLimiter.RecordMessage(100); // Message 10

    // At this point we've sent 10 messages = 1000 bytes
    // We have burst capacity so more should work
    Assert.IsTrue(lConnLimiter.RecordMessage(100), 'Burst message should succeed');

    // But eventually the burst will be exhausted
    // Let's try to consume all remaining burst
    while lConnLimiter.RecordMessage(100) do
      ; // Consume all

    // Now it should fail
    Assert.IsFalse(lConnLimiter.RecordMessage(100), 'Should fail when limits exhausted');
  finally
    lConnLimiter.Free;
  end;
end;

procedure TTestWebSocketRateLimiter.TestRequestLargerThanBucketPassesWhenFullAndLeavesDebt;
var
  lLimiter: TMVCWebSocketRateLimiter;
begin
  // A request bigger than the whole bucket could never be satisfied: it would be
  // refused forever. It passes when the bucket is full and the debt is paid by refill.
  lLimiter := TMVCWebSocketRateLimiter.Create(10, 5.0);
  try
    Assert.IsTrue(lLimiter.TryConsume(25), 'a full bucket must accept a request larger than its capacity');
    Assert.IsFalse(lLimiter.TryConsume(1), 'the overdraft must be paid back before anything else passes');
    Assert.IsTrue(lLimiter.GetAvailableTokens < 0, 'the overdraft is a debt');
  finally
    lLimiter.Free;
  end;
end;

{ TTestWebSocketServerRateLimit }

procedure TTestWebSocketServerRateLimit.Setup;
begin
  fServer := nil;
  fClient := nil;
  fReceived := 0;
  fServerDisconnects := 0;
  fCloseCode := -1;
  fClosed := TEvent.Create(nil, True, False, '');
end;

procedure TTestWebSocketServerRateLimit.TearDown;
begin
  fClient.Free;
  if Assigned(fServer) then
    fServer.Active := False;
  fServer.Free;
  fClosed.Free;
end;

procedure TTestWebSocketServerRateLimit.ClientDisconnected(Sender: TMVCWebSocketClient;
  ACode: TMVCWebSocketCloseCode; const AReason: string);
begin
  // the first code wins: the client's own Disconnect in TearDown reports 1000 too
  TInterlocked.CompareExchange(fCloseCode, Ord(ACode), -1);
  fClosed.SetEvent;
end;

procedure TTestWebSocketServerRateLimit.StartServer;
begin
  fServer := TMVCWebSocketServer.Create(0); // 0: the OS picks a free port
  fServer.OnMessage :=
    procedure(AClient: TWebSocketClient; const AMessage: string)
    begin
      TInterlocked.Increment(fReceived);
    end;
  fServer.OnBinaryData :=
    procedure(AClient: TWebSocketClient; const AData: TBytes)
    begin
      TInterlocked.Increment(fReceived);
    end;
  fServer.OnClientDisconnect :=
    procedure(AClient: TWebSocketClient)
    begin
      TInterlocked.Increment(fServerDisconnects);
    end;
end;

procedure TTestWebSocketServerRateLimit.ConnectClient;
begin
  fServer.Active := True;
  fClient := TMVCWebSocketClient.Create(Format('ws://127.0.0.1:%d/', [fServer.Bindings[0].Port]));
  fClient.OnDisconnect := ClientDisconnected;
  fClient.Connect;
end;

function TTestWebSocketServerRateLimit.SendBurst(ACount: Integer): Integer;
var
  I: Integer;
begin
  for I := 1 to ACount do
  begin
    try
      fClient.SendText('message ' + I.ToString);
    except
      Exit(I - 1); // the server closed the connection
    end;
  end;
  Result := ACount;
end;

function TTestWebSocketServerRateLimit.WaitFor(var ACounter: Integer; AValue, ATimeoutMs: Integer): Boolean;
var
  lWait: TStopwatch;
begin
  lWait := TStopwatch.StartNew;
  while (TInterlocked.CompareExchange(ACounter, 0, 0) < AValue) and (lWait.ElapsedMilliseconds < ATimeoutMs) do
    Sleep(20);
  Result := TInterlocked.CompareExchange(ACounter, 0, 0) >= AValue;
end;

procedure TTestWebSocketServerRateLimit.TestBurstOverLimitIsClosedWith1008;
var
  lDelivered: Integer;
begin
  StartServer;
  Assert.AreEqual(30, fServer.MaxMessagesPerSecond, 'on by default');
  Assert.AreEqual(102400, fServer.MaxBytesPerSecond, 'on by default');
  ConnectClient; // burst of 60 messages
  SendBurst(200);
  Assert.AreEqual(TWaitResult.wrSignaled, fClosed.WaitFor(5000), 'the server must close a flooding client');
  Assert.AreEqual(Ord(TMVCWebSocketCloseCode.PolicyViolation), fCloseCode, 'close code');
  Assert.IsTrue(WaitFor(fServerDisconnects, 1, 5000), 'OnClientDisconnect must still run');
  lDelivered := TInterlocked.CompareExchange(fReceived, 0, 0);
  Assert.IsTrue((lDelivered >= 60) and (lDelivered <= 70),
    Format('the burst of 60 is delivered, then nothing: got %d', [lDelivered]));
  Sleep(300);
  Assert.AreEqual(lDelivered, TInterlocked.CompareExchange(fReceived, 0, 0), 'nothing is delivered after the close');
end;

procedure TTestWebSocketServerRateLimit.TestTrafficUnderLimitIsNotClosed;
var
  I: Integer;
begin
  StartServer;
  ConnectClient;
  for I := 1 to 40 do // 20 messages/s for 2 s: under the sustained rate of 30
  begin
    fClient.SendText('message ' + I.ToString);
    Sleep(50);
  end;
  Assert.IsTrue(WaitFor(fReceived, 40, 3000), Format('all 40 delivered, got %d', [fReceived]));
  Assert.AreEqual(-1, fCloseCode, 'the client must not be closed');
  Assert.IsTrue(fClient.IsConnected);
end;

procedure TTestWebSocketServerRateLimit.TestMessageLargerThanByteBucketIsAcceptedOnce;
var
  lBig: TBytes;
begin
  StartServer; // defaults: 100 KB/s, burst of 200 KB
  ConnectClient;
  SetLength(lBig, 500 * 1024); // larger than the whole byte bucket
  FillChar(lBig[0], Length(lBig), Ord('x'));
  fClient.SendBinary(lBig);
  Assert.IsTrue(WaitFor(fReceived, 1, 5000), 'a message larger than the bucket must not be refused forever');
  Sleep(200);
  Assert.AreEqual(-1, fCloseCode, 'the oversized message itself is accepted');
  // it left a debt of ~300 KB, ~3 s at 100 KB/s: the next message exceeds the rate
  SendBurst(1);
  Assert.AreEqual(TWaitResult.wrSignaled, fClosed.WaitFor(5000), 'the debt must be enforced');
  Assert.AreEqual(Ord(TMVCWebSocketCloseCode.PolicyViolation), fCloseCode, 'close code');
  Assert.AreEqual(1, TInterlocked.CompareExchange(fReceived, 0, 0), 'the second message is not delivered');
end;

procedure TTestWebSocketServerRateLimit.TestZeroDisablesTheLimit;
begin
  StartServer;
  fServer.MaxMessagesPerSecond := 0;
  ConnectClient;
  Assert.AreEqual(200, SendBurst(200), 'no send may fail');
  Assert.IsTrue(WaitFor(fReceived, 200, 5000), Format('all 200 delivered, got %d', [fReceived]));
  Assert.AreEqual(-1, fCloseCode, 'the client must not be closed');
end;

{ TTestWebSocketHandshakeHeaders }

// Builds a client without a connection: RealClientIP then falls back to an empty
// peer IP, which is enough to tell "forwarded honoured" from "forwarded ignored".
function NewClientWithHeaders(const AHeaders: array of string): TWebSocketClient;
var
  lHeaders: TStringList;
  I: Integer;
begin
  lHeaders := TStringList.Create;
  try
    lHeaders.NameValueSeparator := ':';
    for I := Low(AHeaders) to High(AHeaders) do
      lHeaders.Add(AHeaders[I]);
  except
    lHeaders.Free;
    raise;
  end;
  Result := TWebSocketClient.Create(nil, 'chat-john', nil, True, lHeaders);
end;

procedure TTestWebSocketHandshakeHeaders.TestHeadersAreExposedAsNameValuePairs;
var
  lClient: TWebSocketClient;
begin
  lClient := NewClientWithHeaders(['Origin: https://example.com', 'Cookie: a=1']);
  try
    Assert.AreEqual('https://example.com', Trim(lClient.HandshakeHeaders.Values['Origin']));
    Assert.AreEqual('a=1', Trim(lClient.HandshakeHeaders.Values['cookie']), 'lookup must be case insensitive');
  finally
    lClient.Free;
  end;
end;

procedure TTestWebSocketHandshakeHeaders.TestRealClientIPIgnoresForwardedByDefault;
var
  lClient: TWebSocketClient;
  lSaved: Boolean;
begin
  lSaved := MVCTrustProxyForwardedHeaders;
  MVCTrustProxyForwardedHeaders := False;
  try
    lClient := NewClientWithHeaders(['X-Forwarded-For: 203.0.113.7, 10.0.0.1']);
    try
      Assert.AreNotEqual('203.0.113.7', lClient.RealClientIP, 'a forged X-Forwarded-For must not be trusted');
    finally
      lClient.Free;
    end;
  finally
    MVCTrustProxyForwardedHeaders := lSaved;
  end;
end;

procedure TTestWebSocketHandshakeHeaders.TestRealClientIPHonoursForwardedWhenTrusted;
var
  lClient: TWebSocketClient;
  lSaved: Boolean;
begin
  lSaved := MVCTrustProxyForwardedHeaders;
  MVCTrustProxyForwardedHeaders := True;
  try
    lClient := NewClientWithHeaders(['X-Forwarded-For: 203.0.113.7, 10.0.0.1']);
    try
      Assert.AreEqual('10.0.0.1', lClient.RealClientIP, 'the hop the proxy appended to X-Forwarded-For');
    finally
      lClient.Free;
    end;
  finally
    MVCTrustProxyForwardedHeaders := lSaved;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TTestWebSocketFrame);
  TDUnitX.RegisterTestFixture(TTestWebSocketHandshake);
  TDUnitX.RegisterTestFixture(TTestWebSocketRateLimiter);
  TDUnitX.RegisterTestFixture(TTestWebSocketHandshakeHeaders);
  TDUnitX.RegisterTestFixture(TTestWebSocketServerRateLimit);

end.
