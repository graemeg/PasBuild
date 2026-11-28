{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Crypto.SHA256;

{ SHA-256 hashes as lower-case hex strings, for package checksums.  The
  hashing is the Blaise stdlib's (Security.Crypto); this unit keeps
  PasBuild's names for it.  Incremental hashing uses TSha256Digest. }

interface

uses
  SysUtils, Streams, Security.Crypto;

type
  TSha256Digest = Security.Crypto.TSha256Digest;

{ SHA-256 of AStr (as raw bytes). }
function SHA256String(const AStr: string): string;
{ SHA-256 of everything readable from AStream. }
function SHA256Stream(AStream: TInputStream): string;
{ SHA-256 of the file's contents, read in pieces. }
function SHA256File(const AFileName: string): string;

implementation

function SHA256String(const AStr: string): string;
begin
  Result := Sha256Hex(AStr);
end;

function SHA256Stream(AStream: TInputStream): string;
var
  D: TSha256Digest;
begin
  D := TSha256Digest.Create();
  D.UpdateStream(AStream);
  Result := D.FinishHex();
end;

function SHA256File(const AFileName: string): string;
begin
  Result := Sha256FileHex(AFileName);
end;

end.
