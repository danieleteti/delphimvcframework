// ***************************************************************************
//
// Delphi MVC Framework
//
// Copyright (c) 2010-2026 Daniele Teti and the DMVCFramework Team
//
// https://github.com/danieleteti/delphimvcframework
//
// Some code in this file is from Thijs van Dien (https://stackoverflow.com/users/1163893/thijs-van-dien)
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
// *************************************************************************** }

unit MVCFramework.Crypt.Utils;

interface

uses
  System.SysUtils, System.Math, IdHMAC, IdHMACSHA1, IdGlobal;

type
  TIdHMACClass = class of TIdHMAC;
  TMVCPBKDF2Hash = (pbhSHA1, pbhSHA256, pbhSHA512);

// PBKDF2 (RFC 8018) over Indy's HMAC. Kept for compatibility with existing code
// and stored hashes. The default PRF (TIdHMACSHA1) is computed by Indy itself;
// TIdHMACSHA256/TIdHMACSHA512 need OpenSSL 1.0.2 (libeay32/ssleay32, end of life
// since 2019) loaded with MVCCryptInit. New code: use the TMVCPBKDF2Hash overload.
// An empty Password gives a different result on every call here: Indy's TIdHMAC replaces an
// empty key with a random one. The TMVCPBKDF2Hash overload follows RFC 2104.
function PBKDF2(const Password: TBytes; const Salt: TBytes; const IterationsCount: Integer;
  const KeyLengthInBytes: Integer; PRFC: TIdHMACClass = nil): TBytes; overload;

// PBKDF2 (RFC 8018) over the RTL's HMAC (System.Hash): no OpenSSL, no MVCCryptInit.
// For SHA-1 the result equals the overload above with TIdHMACSHA1.
//   lKey := PBKDF2(TEncoding.UTF8.GetBytes(lPwd), lSalt, 600000, 32, pbhSHA256);
function PBKDF2(const Password: TBytes; const Salt: TBytes; const IterationsCount: Integer;
  const KeyLengthInBytes: Integer; const AHash: TMVCPBKDF2Hash): TBytes; overload;
// ACount bytes from the operating system's cryptographic generator (BCryptGenRandom on Windows,
// /dev/urandom elsewhere): what a salt, a token or a key needs. System.Random is not one.
//   lSalt := RandomBytes(16);
function RandomBytes(const ACount: Integer): TBytes;
function BytesToHexString(const _B: TIdBytes): string; overload;
function BytesToHexString(const _B: TBytes): string; overload;
procedure MVCCryptInit;

implementation

uses
{$IF Defined(MSWINDOWS)}
  Winapi.Windows,
{$ELSE}
  System.Classes,
{$ENDIF}
  System.Hash, IdSSLOpenSSL, MVCFramework.Commons, MVCFramework.Logger;

{$IF Defined(MSWINDOWS)}
const
  BCRYPT_USE_SYSTEM_PREFERRED_RNG = $00000002;

function BCryptGenRandom(hAlgorithm: Pointer; pbBuffer: PByte; cbBuffer: ULONG;
  dwFlags: ULONG): Integer; stdcall; external 'bcrypt.dll';
{$ENDIF}

function RandomBytes(const ACount: Integer): TBytes;
{$IF not Defined(MSWINDOWS)}
var
  lStream: TFileStream;
{$ENDIF}
begin
  if ACount < 0 then
    raise EArgumentOutOfRangeException.Create('RandomBytes: ACount must not be negative');
  SetLength(Result, ACount);
  if ACount = 0 then
    Exit;
{$IF Defined(MSWINDOWS)}
  if BCryptGenRandom(nil, @Result[0], ULONG(ACount), BCRYPT_USE_SYSTEM_PREFERRED_RNG) <> 0 then
    raise EMVCException.Create('RandomBytes: BCryptGenRandom failed');
{$ELSE}
  lStream := TFileStream.Create('/dev/urandom', fmOpenRead or fmShareDenyNone);
  try
    lStream.ReadBuffer(Result[0], ACount);
  finally
    lStream.Free;
  end;
{$ENDIF}
end;

{
  PBKDF2 algorithm implementation from
  https://stackoverflow.com/a/20134669/6825479
  and then slighly modified. Copyright, if any, is from the original owner.
}
// Modeled after http://www.di-mgt.com.au/cryptoKDFs.html#PKCS5
function PBKDF2(const Password: TBytes; const Salt: TBytes; const IterationsCount: Integer;
  const KeyLengthInBytes: Integer; PRFC: TIdHMACClass = nil): TBytes;
var
  PRF: TIdHMAC;
  D: Integer;
  I: Int32;
  F: TIdBytes;
  U: TIdBytes;
  J: Integer;
  T: TIdBytes;
  lPassword, lSalt: TIdBytes;

  function _ConcatenateBytes(const _B1: TIdBytes; const _B2: TIdBytes): TIdBytes; inline;
  begin
    SetLength(Result, Length(_B1) + Length(_B2));
    if Length(_B1) > 0 then
      Move(_B1[low(_B1)], Result[low(Result)], Length(_B1));
    if Length(_B2) > 0 then
      Move(_B2[low(_B2)], Result[low(Result) + Length(_B1)], Length(_B2));
  end;

  function _INT_32_BE(const _I: Int32): TIdBytes; inline;
  begin
    Result := TIdBytes.Create(_I shr 24, _I shr 16, _I shr 8, _I);
  end;

  procedure _XorBytes(var _B1: TIdBytes; const _B2: TIdBytes); inline;
  var
    _I: Integer;
  begin
    for _I := low(_B1) to high(_B1) do
      _B1[_I] := _B1[_I] xor _B2[_I];
  end;

begin
  if not Assigned(PRFC) then
    PRFC := TIdHMACSHA1;

  try
    PRF := PRFC.Create;
  except
    on E: Exception do
    begin
      // E.Message comes from Indy/OpenSSL: to the log, not to the client
      if E.Message.Contains('is not available') then
        LogE('PBKDF2: ' + E.Message +
          ' [HINT: May be OpenSSL is not been loaded yet. Did you invoked MVCCryptInit?]')
      else
        LogE('PBKDF2: ' + E.Message);
      raise EMVCException.Create(HTTP_STATUS.InternalServerError, 'Cannot initialize the hash function');
    end;
  end;
  try
    {
      Conversion TBytes -> TidBytes as Remy Lebeau says
      https://stackoverflow.com/a/18854367/6825479
    }
    lPassword := TIdBytes(Password);
    lSalt := TIdBytes(Salt);

    D := Ceil(KeyLengthInBytes / PRF.HashSize);
    PRF.Key := lPassword;
    for I := 1 to D do
    begin
      F := PRF.HashValue(_ConcatenateBytes(lSalt, _INT_32_BE(I)));
      U := Copy(F);
      for J := 2 to IterationsCount do
      begin
        U := PRF.HashValue(U);
        _XorBytes(F, U);
      end;
      T := _ConcatenateBytes(T, F);
    end;
    Result := TBytes(Copy(T, low(T), KeyLengthInBytes));
  finally
    PRF.Free;
  end;
end;

function PBKDF2(const Password: TBytes; const Salt: TBytes; const IterationsCount: Integer;
  const KeyLengthInBytes: Integer; const AHash: TMVCPBKDF2Hash): TBytes;
var
  lSha1In, lSha1Out, lSha1: THashSHA1;
  lSha2In, lSha2Out, lSha2: THashSHA2;
  lVersion: THashSHA2.TSHA2Version;
  lKey, lIPad, lOPad, lU, lF: TBytes;
  lBlockSize, I, lBlock, lIter, lDone, lCount: Integer;

  // HMAC(Password, AData) from the two states prepared below: the padded key is hashed once per call,
  // not once per iteration as the RTL's GetHMACAsBytes does
  function PRF(const AData: TBytes): TBytes;
  begin
    if AHash = pbhSHA1 then
    begin
      lSha1 := lSha1In;
      lSha1.Update(AData);
      Result := lSha1.HashAsBytes;
      lSha1 := lSha1Out;
      lSha1.Update(Result);
      Result := lSha1.HashAsBytes;
    end
    else
    begin
      lSha2 := lSha2In;
      lSha2.Update(AData);
      Result := lSha2.HashAsBytes;
      lSha2 := lSha2Out;
      lSha2.Update(Result);
      Result := lSha2.HashAsBytes;
    end;
  end;

begin
  if IterationsCount < 1 then
    raise EMVCException.Create('PBKDF2: IterationsCount must be at least 1');
  if KeyLengthInBytes < 1 then
    raise EMVCException.Create('PBKDF2: KeyLengthInBytes must be at least 1');

  lVersion := THashSHA2.TSHA2Version.SHA256; // read only on the SHA-2 branch; set to keep the compiler quiet
  // RFC 2104: a key longer than the block is hashed first, then both pads are the key padded to a block
  lKey := Password;
  if AHash = pbhSHA1 then
  begin
    lSha1In := THashSHA1.Create;
    lBlockSize := lSha1In.GetBlockSize;
    if Length(lKey) > lBlockSize then
    begin
      lSha1In.Update(lKey);
      lKey := lSha1In.HashAsBytes;
      lSha1In := THashSHA1.Create;
    end;
  end
  else
  begin
    if AHash = pbhSHA256 then
      lVersion := THashSHA2.TSHA2Version.SHA256
    else
      lVersion := THashSHA2.TSHA2Version.SHA512;
    lSha2In := THashSHA2.Create(lVersion);
    lBlockSize := lSha2In.GetBlockSize;
    if Length(lKey) > lBlockSize then
    begin
      lSha2In.Update(lKey);
      lKey := lSha2In.HashAsBytes;
      lSha2In := THashSHA2.Create(lVersion);
    end;
  end;
  SetLength(lIPad, lBlockSize);
  SetLength(lOPad, lBlockSize);
  for I := 0 to lBlockSize - 1 do
  begin
    if I < Length(lKey) then
    begin
      lIPad[I] := lKey[I] xor $36;
      lOPad[I] := lKey[I] xor $5C;
    end
    else
    begin
      lIPad[I] := $36;
      lOPad[I] := $5C;
    end;
  end;
  if AHash = pbhSHA1 then
  begin
    lSha1In.Update(lIPad);
    lSha1Out := THashSHA1.Create;
    lSha1Out.Update(lOPad);
  end
  else
  begin
    lSha2In.Update(lIPad);
    lSha2Out := THashSHA2.Create(lVersion);
    lSha2Out.Update(lOPad);
  end;

  SetLength(Result, KeyLengthInBytes);
  lDone := 0;
  lBlock := 0;
  while lDone < KeyLengthInBytes do
  begin
    Inc(lBlock);
    // U1 = PRF(S || INT_32_BE(i)), Un = PRF(Un-1), F = U1 xor ... xor Uc
    lU := PRF(Salt + TBytes.Create(Byte(lBlock shr 24), Byte(lBlock shr 16), Byte(lBlock shr 8), Byte(lBlock)));
    lF := Copy(lU);
    for lIter := 2 to IterationsCount do
    begin
      lU := PRF(lU);
      for I := 0 to High(lF) do
        lF[I] := lF[I] xor lU[I];
    end;
    lCount := Min(Length(lF), KeyLengthInBytes - lDone);
    Move(lF[0], Result[lDone], lCount);
    Inc(lDone, lCount);
  end;
end;

function BytesToHexString(const _B: TIdBytes): string; overload;
var
  _I: Integer;
begin
  // a string Result is not cleared on entry: in a loop it would keep the previous call's text
  Result := '';
  for _I := low(_B) to high(_B) do
    Result := Result + IntToHex(_B[_I], 2);
end;

function BytesToHexString(const _B: TBytes): string; overload;
begin
  Result := BytesToHexString(TIdBytes(_B));
end;

procedure MVCCryptInit;
begin
  if not LoadOpenSSLLibrary then
  begin
    raise EMVCException.Create('Cannot load OpenSSL');
  end;
end;

end.
