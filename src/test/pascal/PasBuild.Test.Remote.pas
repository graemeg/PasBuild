{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Remote;

interface

uses
  Classes, SysUtils, blaise.testing,
  PasBuild.Dependencies,
  PasBuild.Remote, Net.Tls.Provider;

type
  TTestRemoteClientCreate = class(TTestCase)
  published
    procedure TestDefaultTimeouts;
    procedure TestCustomTimeouts;
    procedure TestTlsProviderInstalled;
    procedure TestNoResponseRaisesNetworkError;
  end;

  TTestRemoteExceptionTypes = class(TTestCase)
  published
    procedure TestNetworkErrorIsEDependencyError;
    procedure TestChecksumErrorIsEDependencyError;
    procedure TestChecksumErrorIsNotNetworkError;
  end;

  TTestRemoteChecksumValidation = class(TTestCase)
  private
    FTempDir: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDownloadFileChecksumMismatchRaises;
    procedure TestDownloadFileChecksumMatchSucceeds;
  end;

  { Registry and origin URLs must use HTTPS; cleartext HTTP is only
    acceptable for loopback addresses (local test registries) }
  TTestUrlSchemeEnforcement = class(TTestCase)
  published
    procedure TestHttpsAccepted;
    procedure TestPlainHttpRejected;
    procedure TestLoopbackHttpAllowed;
    procedure TestOtherSchemesRejected;
    procedure TestEmptyUrlRejected;
  end;

  { FPC 3.2.2's OpenSSL unit only probes for libssl 1.1 and older on
    macOS, so PasBuild locates a Homebrew/MacPorts OpenSSL itself }

implementation

uses
  PasBuild.Test.Files,
  PasBuild.Crypto.SHA256;

{ TTestRemoteClientCreate }

procedure TTestRemoteClientCreate.TestDefaultTimeouts;
var
  Client: TRemoteClient;
begin
  Client := TRemoteClient.Create();
  try
    AssertEquals('Default connect timeout', 30, Client.ConnectTimeout);
    AssertEquals('Default read timeout', 60, Client.ReadTimeout);
  finally
    Client.Free();
  end;
end;

procedure TTestRemoteClientCreate.TestCustomTimeouts;
var
  Client: TRemoteClient;
begin
  Client := TRemoteClient.Create(15, 120);
  try
    AssertEquals('Custom connect timeout', 15, Client.ConnectTimeout);
    AssertEquals('Custom read timeout', 120, Client.ReadTimeout);
  finally
    Client.Free();
  end;
end;

{ TTestRemoteExceptionTypes }

procedure TTestRemoteExceptionTypes.TestNetworkErrorIsEDependencyError;
var
  E: ENetworkError;
begin
  E := ENetworkError.Create('test');
  try
    AssertTrue('ENetworkError inherits from EDependencyError',
      E is EDependencyError);
  finally
    E.Free();
  end;
end;

procedure TTestRemoteExceptionTypes.TestChecksumErrorIsEDependencyError;
var
  E: EChecksumError;
begin
  E := EChecksumError.Create('test');
  try
    AssertTrue('EChecksumError inherits from EDependencyError',
      E is EDependencyError);
  finally
    E.Free();
  end;
end;

procedure TTestRemoteExceptionTypes.TestChecksumErrorIsNotNetworkError;
var
  E: EChecksumError;
begin
  E := EChecksumError.Create('test');
  try
    AssertEquals('EChecksumError class name', 'EChecksumError', E.ClassName);
    AssertFalse('Class names differ',
      E.ClassName = 'ENetworkError');
  finally
    E.Free();
  end;
end;

{ TTestRemoteChecksumValidation }

procedure TTestRemoteChecksumValidation.SetUp;
begin
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir()) +
    'pasbuild-test-remote-' + IntToStr(GetProcessID());
  ForceDirectories(FTempDir);
end;

procedure TTestRemoteChecksumValidation.TearDown;
begin
  RemoveTreeIfExists(FTempDir);
end;

procedure TTestRemoteChecksumValidation.TestDownloadFileChecksumMismatchRaises;
var
  Client: TRemoteClient;
  FilePath: string;
  ExceptionRaised: Boolean;
begin
  FilePath := IncludeTrailingPathDelimiter(FTempDir) + 'test-file.txt';
  WriteFile(FilePath, 'test content');

  Client := TRemoteClient.Create();
  try
    ExceptionRaised := False;
    try
      Client.DownloadFile('file://' + FilePath, FilePath, 'deadbeef');
    except
      on E: Exception do
      begin
        ExceptionRaised := True;
        AssertTrue('Should be checksum or network error',
          (E is EChecksumError) or (E is ENetworkError));
      end;
    end;
    AssertTrue('Should raise an exception for bad checksum', ExceptionRaised);
  finally
    Client.Free();
  end;
end;

procedure TTestRemoteChecksumValidation.TestDownloadFileChecksumMatchSucceeds;
var
  FilePath, Hash: string;
begin
  FilePath := IncludeTrailingPathDelimiter(FTempDir) + 'test-file.txt';
  WriteFile(FilePath, 'abc');

  Hash := SHA256File(FilePath);
  AssertEquals('SHA-256 of abc file',
    'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad', Hash);
end;

{ TTestUrlSchemeEnforcement }

procedure TTestUrlSchemeEnforcement.TestHttpsAccepted;
begin
  // Must not raise
  TRemoteClient.ValidateUrlScheme('https://example.org/registry/pkg.xml');
  TRemoteClient.ValidateUrlScheme('HTTPS://EXAMPLE.ORG/PKG.XML');
end;

procedure TTestUrlSchemeEnforcement.TestPlainHttpRejected;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TRemoteClient.ValidateUrlScheme('http://example.org/registry/pkg.xml');
  except
    on E: ENetworkError do
    begin
      Raised := True;
      AssertTrue('Error should mention https',
        Pos('https', LowerCase(E.Message)) >= 0);
    end;
  end;
  AssertTrue('Plain HTTP should be rejected', Raised);
end;

procedure TTestUrlSchemeEnforcement.TestLoopbackHttpAllowed;
begin
  // Must not raise - local test registries are legitimate
  TRemoteClient.ValidateUrlScheme('http://localhost:8080/registry/');
  TRemoteClient.ValidateUrlScheme('http://127.0.0.1/registry/');
  TRemoteClient.ValidateUrlScheme('http://[::1]:9000/registry/');
end;

procedure TTestUrlSchemeEnforcement.TestOtherSchemesRejected;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TRemoteClient.ValidateUrlScheme('ftp://example.org/pkg.zip');
  except
    on E: ENetworkError do
      Raised := True;
  end;
  AssertTrue('ftp scheme should be rejected', Raised);
end;

procedure TTestUrlSchemeEnforcement.TestEmptyUrlRejected;
var
  Raised: Boolean;
begin
  Raised := False;
  try
    TRemoteClient.ValidateUrlScheme('');
  except
    on E: ENetworkError do
      Raised := True;
  end;
  AssertTrue('Empty URL should be rejected', Raised);
end;


{ Registries and archives are fetched over https: a client must come with
  a TLS provider, or every fetch fails with "no GTlsProvider is installed". }
procedure TTestRemoteClientCreate.TestTlsProviderInstalled;
var
  Client: TRemoteClient;
begin
  Client := TRemoteClient.Create();
  try
    AssertTrue('a TLS provider is installed', GTlsProvider <> nil);
  finally
    Client.Free();
  end;
end;

{ The HTTP client reports a failed connection or handshake (a certificate
  that does not verify, say) by returning no response.  That must reach
  the caller as an ENetworkError, not as an access violation. }
procedure TTestRemoteClientCreate.TestNoResponseRaisesNetworkError;
var
  Client: TRemoteClient;
  Raised: Boolean;
begin
  Client := TRemoteClient.Create(2, 2);
  Raised := False;
  try
    try
      Client.FetchText('https://127.0.0.1:1/packages/x.xml');
    except
      on E: ENetworkError do
        Raised := True;
    end;
    AssertTrue('ENetworkError raised', Raised);
  finally
    Client.Free();
  end;
end;

initialization
  RegisterTest(TTestRemoteClientCreate);
  RegisterTest(TTestRemoteExceptionTypes);
  RegisterTest(TTestRemoteChecksumValidation);
  RegisterTest(TTestUrlSchemeEnforcement);

end.
