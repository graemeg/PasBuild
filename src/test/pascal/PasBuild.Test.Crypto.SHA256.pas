{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Crypto.SHA256;

interface

uses
  SysUtils, StrUtils, Streams, blaise.testing,
  PasBuild.Crypto.SHA256;

type
  { NIST CAVP test vectors for SHA-256 }
  TTestSHA256 = class(TTestCase)
  published
    procedure TestEmptyString;
    procedure TestABC;
    procedure TestLong448Bit;
    procedure TestLong896Bit;
    procedure TestMillionAs;
    procedure TestStreamHashing;
    procedure TestFileHashing;
    procedure TestIncrementalUpdate;
  end;

implementation

{ TTestSHA256 }

procedure TTestSHA256.TestEmptyString;
begin
  AssertEquals('SHA-256 of empty string',
    'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855',
    SHA256String(''));
end;

procedure TTestSHA256.TestABC;
begin
  AssertEquals('SHA-256 of "abc"',
    'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad',
    SHA256String('abc'));
end;

procedure TTestSHA256.TestLong448Bit;
begin
  AssertEquals('SHA-256 of 448-bit message',
    '248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1',
    SHA256String('abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq'));
end;

procedure TTestSHA256.TestLong896Bit;
begin
  AssertEquals('SHA-256 of 896-bit message',
    'cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1',
    SHA256String('abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmn' +
                 'hijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu'));
end;

procedure TTestSHA256.TestMillionAs;
var
  S: string;
begin
  S := DupeString('a', 1000000);
  AssertEquals('SHA-256 of 1 million "a" characters',
    'cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0',
    SHA256String(S));
end;

procedure TTestSHA256.TestStreamHashing;
begin
  AssertEquals('SHA-256 of stream should match string hash',
    'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad',
    SHA256Stream(TMemoryInputStream.Create('abc')));
end;

procedure TTestSHA256.TestFileHashing;
var
  TempFile: string;
  Hash: string;
begin
  TempFile := IncludeTrailingPathDelimiter(GetCurrentDir()) + 'sha256-test-file.tmp';
  WriteFile(TempFile, 'abc');
  try
    Hash := SHA256File(TempFile);
    AssertEquals('SHA-256 of file should match string hash',
      'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad',
      Hash);
  finally
    DeleteFile(TempFile);
  end;
end;

procedure TTestSHA256.TestIncrementalUpdate;
var
  D: TSha256Digest;
begin
  D := TSha256Digest.Create();
  D.Update('a');
  D.Update('b');
  D.Update('c');
  AssertEquals('Incremental SHA-256 should match single-call',
    'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad',
    D.FinishHex());
end;

initialization
  RegisterTest(TTestSHA256);

end.
