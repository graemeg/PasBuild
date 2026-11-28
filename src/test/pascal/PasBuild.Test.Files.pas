{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Files;

{ File helpers shared by the test units. }

interface

{ Delete ADir and everything below it, if it is there; True when it is gone
  afterwards. }
function RemoveTreeIfExists(const ADir: string): Boolean;

{ APath as PasBuild writes it on this platform: '/' becomes the directory
  separator (so it is APath itself except on Windows). }
function NativePath(const APath: string): string;

{ Write a zip archive holding one stored entry AName with the bytes AData,
  whatever AName is: the zip writer refuses unsafe names ('../x'), which
  the extraction-safety tests need in an archive. }
procedure WriteSingleEntryZip(const APath, AName, AData: string);

implementation

uses
  SysUtils, StrUtils, IO.Files, Compression.Checksums;

function U16(V: Int): string;
begin
  Result := Chr(V and $FF) + Chr((V shr 8) and $FF);
end;

function U32(V: Int64): string;
begin
  Result := U16(Int(V and $FFFF)) + U16(Int((V shr 16) and $FFFF));
end;

function NativePath(const APath: string): string;
begin
  Result := ReplaceAll(APath, '/', DirectorySeparator);
end;

procedure WriteSingleEntryZip(const APath, AName, AData: string);
const
  DosDate = $21;   { 1980-01-01 }
var
  Crc: Int64;
  Local, Central: string;
begin
  Crc := Crc32(AData);
  Local := U32($04034B50) + U16(20) + U16(0) + U16(0) + U16(0) + U16(DosDate) +
    U32(Crc) + U32(Length(AData)) + U32(Length(AData)) + U16(Length(AName)) + U16(0) +
    AName + AData;
  Central := U32($02014B50) + U16(20) + U16(20) + U16(0) + U16(0) + U16(0) + U16(DosDate) +
    U32(Crc) + U32(Length(AData)) + U32(Length(AData)) + U16(Length(AName)) + U16(0) +
    U16(0) + U16(0) + U16(0) + U32(0) + U32(0) + AName;
  WriteFile(APath, Local + Central +
    U32($06054B50) + U16(0) + U16(0) + U16(1) + U16(1) +
    U32(Length(Central)) + U32(Length(Local)) + U16(0));
end;

function RemoveTreeIfExists(const ADir: string): Boolean;
begin
  try
    if GetFileKind(ADir, False) <> fkNone then
      DeleteTree(ADir);
  except
  end;
  Result := GetFileKind(ADir, False) = fkNone;
end;

end.
