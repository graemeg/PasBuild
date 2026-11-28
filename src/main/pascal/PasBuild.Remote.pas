{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Remote;

interface

uses
  Classes, SysUtils, Generics.Collections, Net.Http.Client, Net.Http.Client.Tls, Net.Tls.Provider,
  PasBuild.Dependencies,
  PasBuild.Crypto.SHA256;

type
  { StatusCode carries the HTTP status (0 for transport-level failures
    such as DNS errors or connection refusals) so callers can tell
    "package not in this registry" (404) from "registry unreachable" }
  ENetworkError = class(EDependencyError)
  private
    FStatusCode: Int;
  public
    constructor CreateWithStatus(AStatusCode: Int; const AMessage: string);
    property StatusCode: Int read FStatusCode write FStatusCode;
  end;

  EChecksumError = class(EDependencyError);

  TRemoteClient = class
  private
    FConnectTimeout: Int;
    FReadTimeout: Int;
    function CreateHttpClient(): THttpClient;
    { GET AUrl with PasBuild's headers. }
    function HttpGet(AClient: THttpClient; const AUrl: string): THttpClientResponse;
    procedure ValidateChecksum(const AFilePath, AExpectedSHA256: string);
  public
    constructor Create(AConnectTimeout: Int = 30;
      AReadTimeout: Int = 60);

    { Raise ENetworkError unless the URL uses https://, or http:// to a
      loopback address (local test registries). Manifests and archives
      must not travel over cleartext HTTP where they can be rewritten
      on-path. }
    static procedure ValidateUrlScheme(const AUrl: string);

    function FetchText(const AUrl: string): string;
    procedure DownloadFile(const AUrl, ADestPath: string;
      const AExpectedSHA256: string = '');

    property ConnectTimeout: Int read FConnectTimeout write FConnectTimeout;
    property ReadTimeout: Int read FReadTimeout write FReadTimeout;
  end;

implementation

uses
  PasBuild.Utils;

{ ENetworkError }

constructor ENetworkError.CreateWithStatus(AStatusCode: Int;
  const AMessage: string);
begin
  inherited Create(AMessage);
  FStatusCode := AStatusCode;
end;

{ TRemoteClient }

constructor TRemoteClient.Create(AConnectTimeout: Int;
  AReadTimeout: Int);
begin
  inherited Create();
  FConnectTimeout := AConnectTimeout;
  FReadTimeout := AReadTimeout;
  { Registries and archives are served over https; without a provider every
    fetch fails.  Installing it is idempotent. }
  InstallOpenSSLProvider();
end;

static procedure TRemoteClient.ValidateUrlScheme(const AUrl: string);
var
  LowerUrl, Host: string;
  SlashPos, ColonPos: Int;
begin
  LowerUrl := LowerCase(AUrl);

  if Copy(LowerUrl, 0, 8) = 'https://' then
    Exit;

  if Copy(LowerUrl, 0, 7) = 'http://' then
  begin
    // Extract the host component (up to the next '/', stripping any port)
    Host := Copy(LowerUrl, 7, Length(LowerUrl) - 7);
    SlashPos := Pos('/', Host);
    if SlashPos >= 0 then
      Host := Copy(Host, 0, SlashPos);
    if (Host <> '') and (Host[0] = Ord('[')) then
    begin
      // Bracketed IPv6 literal, e.g. [::1]:9000
      ColonPos := Pos(']', Host);
      if ColonPos >= 0 then
        Host := Copy(Host, 0, ColonPos + 1);
    end
    else
    begin
      ColonPos := Pos(':', Host);
      if ColonPos >= 0 then
        Host := Copy(Host, 0, ColonPos);
    end;

    if (Host = 'localhost') or (Host = '[::1]') or
       (Copy(Host, 0, 4) = '127.') then
      Exit;

    raise ENetworkError.CreateFmt(
      'Refusing cleartext HTTP URL "%s". Registries and package origins ' +
      'must use https:// (http:// is only allowed for loopback addresses).',
      [AUrl]);
  end;

  raise ENetworkError.CreateFmt(
    'Unsupported URL scheme in "%s". Only https:// is allowed ' +
    '(http:// for loopback addresses).', [AUrl]);
end;

function TRemoteClient.CreateHttpClient(): THttpClient;
begin
  Result := THttpClient.Create();
  Result.ConnectTimeoutMs := Int64(FConnectTimeout) * 1000;
  Result.ReadTimeoutMs := Int64(FReadTimeout) * 1000;
end;

function TRemoteClient.HttpGet(AClient: THttpClient; const AUrl: string): THttpClientResponse;
var
  Headers: TList<string>;
begin
  Headers := TList<string>.Create();
  Headers.Add('User-Agent: PasBuild/1.0');
  Result := AClient.Request('GET', AUrl, Headers, '');
  { The client returns no response, rather than raising, when the
    connection or the TLS handshake fails (a certificate that does not
    verify, for one); callers wrap this as "Cannot connect to ...". }
  if Result = nil then
    raise ENetworkError.Create('no response (the connection or the TLS handshake failed)');
end;

function TRemoteClient.FetchText(const AUrl: string): string;
var
  Response: THttpClientResponse;
  ResponseCode: Int;
begin
  ValidateUrlScheme(AUrl);

  try
    Response := HttpGet(CreateHttpClient(), AUrl);
  except
    on E: Exception do
      raise ENetworkError.CreateFmt('Cannot connect to %s: %s', [AUrl, E.Message]);
  end;
  ResponseCode := Response.Status;

  // One retry for a server error
  if ResponseCode >= 500 then
  begin
    Sleep(2000);
    try
      Response := HttpGet(CreateHttpClient(), AUrl);
    except
      on E: Exception do
        raise ENetworkError.CreateWithStatus(ResponseCode, Format(
          'Registry returned server error (%d) at %s: %s',
          [ResponseCode, AUrl, E.Message]));
    end;
    ResponseCode := Response.Status;
  end;

  if (ResponseCode >= 400) and (ResponseCode < 500) then
    raise ENetworkError.CreateWithStatus(ResponseCode, Format(
      'HTTP %d: Resource not found at %s', [ResponseCode, AUrl]));

  if ResponseCode >= 500 then
    raise ENetworkError.CreateWithStatus(ResponseCode, Format(
      'Registry returned server error (%d) at %s',
      [ResponseCode, AUrl]));

  Result := Response.Body;
end;

procedure TRemoteClient.DownloadFile(const AUrl, ADestPath: string;
  const AExpectedSHA256: string);
var
  Response: THttpClientResponse;
  DestDir, TempPath: string;
begin
  ValidateUrlScheme(AUrl);

  DestDir := ExtractFileDir(ADestPath);
  if (DestDir <> '') and (not DirectoryExists(DestDir)) then
    ForceDirectories(DestDir);

  // Download to a process-unique temp name and rename into place only
  // after the checksum verifies: an interrupted download can never be
  // mistaken for a valid cached archive, and concurrent pasbuild
  // processes cannot truncate each other's in-progress downloads
  TempPath := ADestPath + '.tmp.' + IntToStr(GetProcessID());

  try
    Response := HttpGet(CreateHttpClient(), AUrl);
  except
    on E: Exception do
      raise ENetworkError.CreateFmt('Cannot connect to %s: %s', [AUrl, E.Message]);
  end;

  if Response.Status >= 400 then
    raise ENetworkError.CreateFmt('HTTP %d downloading %s', [Response.Status, AUrl]);

  try
    WriteFile(TempPath, Response.Body);

    if AExpectedSHA256 <> '' then
      ValidateChecksum(TempPath, AExpectedSHA256);

    if FileExists(ADestPath) then
      DeleteFile(ADestPath);
    if not RenameFile(TempPath, ADestPath) then
      raise ENetworkError.CreateFmt(
        'Cannot move downloaded file into place: %s', [ADestPath]);
  except
    if FileExists(TempPath) then
      DeleteFile(TempPath);
    raise;
  end;
end;

procedure TRemoteClient.ValidateChecksum(const AFilePath,
  AExpectedSHA256: string);
var
  Actual: string;
begin
  Actual := SHA256File(AFilePath);
  if LowerCase(Actual) <> LowerCase(AExpectedSHA256) then
  begin
    DeleteFile(AFilePath);
    raise EChecksumError.CreateFmt(
      'Checksum verification failed. Expected: %s, got: %s. ' +
      'The archive may have been tampered with.',
      [LowerCase(AExpectedSHA256), LowerCase(Actual)]);
  end;
end;

end.
