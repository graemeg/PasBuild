{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Remote.Forge;

interface

uses
  Classes, SysUtils;

type
  TForgeType = (ftUnknown, ftGitHub, ftGitea, ftSourceHut);

  TForgeDetector = class
  public
    static function DetectForge(const AUrl: string): TForgeType;
    static procedure ParseGitHubRepo(const AUrl: string;
      out AOwner, ARepo: string);
    static procedure ParseGiteaRepo(const AUrl: string;
      out AOwner, ARepo: string);
    static function GetTokenEnvVar(AForge: TForgeType): string;
    static function LookupToken(AForge: TForgeType): string;
    static function GetPublishBranchName(const AName, AVersion: string): string;
  end;

  { Automates the fork -> branch -> commit -> pull-request workflow against
    the GitHub REST API. All branch and file operations happen on the
    authenticated user's fork; only the pull request targets the upstream
    registry repository. }
  TGitHubForge = class
  private
    FToken: string;
    FOwner: string;         // upstream registry owner
    FRepo: string;
    FForkOwner: string;     // authenticated user; set by ForkRepository
    FDefaultBranch: string; // upstream default branch, cached
    function ApiRequest(const AMethod, AUrl, ABody: string;
      out AResponse: string): Int;
  public
    constructor Create(const AToken, AOwner, ARepo: string);

    { Request-body builders, exposed for unit testing. Bodies are built
      with fpjson so quoting/newline escaping is always correct. }
    static function BuildCreateRefBody(const ABranchName, ASha: string): string;
    static function BuildContentsBody(const AMessage, AContent, ABranch,
      AExistingSha: string): string;
    static function BuildPullRequestBody(const ATitle, ABody, AHead,
      ABase: string): string;

    function GetAuthenticatedUser: string;
    function GetDefaultBranch: string;
    { Fork the upstream repo to the authenticated user's account and wait
      until the fork is ready. No-op (but still resolves the user) when
      the authenticated user owns the upstream repository. }
    function ForkRepository: Boolean;
    function CreateBranch(const ABranchName: string): Boolean;
    function CreateOrUpdateFile(const ABranchName, AFilePath,
      AContent, AMessage: string): Boolean;
    function CreatePullRequest(const ABranchName, ATitle, ABody: string): string;

    { URL listing open pull requests on AOwner/ARepo whose head is
      AHeadOwner:ABranchName }
    static function BuildOpenPullsUrl(const AOwner, ARepo, AHeadOwner,
      ABranchName: string): string;
    { html_url of the first pull request in a GitHub list response; '' for
      an empty list or anything that is not a JSON array of PRs }
    static function ParseFirstPullRequestUrl(const AJson: string): string;
    { html_url of an open pull request from ABranchName (on the fork used
      by ForkRepository), or '' when there is none }
    function FindOpenPullRequest(const ABranchName: string): string;

    property Token: string read FToken;
    property Owner: string read FOwner;
    property Repo: string read FRepo;
    property ForkOwner: string read FForkOwner;
  end;

implementation

uses
  StrUtils, Generics.Collections, Net.Http.Client, Net.Http.Client.Tls, Net.Tls.Provider,
  Json.Types, Json.Reader, Encoding.Base64,
  PasBuild.Utils,
  PasBuild.Remote;

const
  GITHUB_API = 'https://api.github.com';
  FORK_POLL_ATTEMPTS = 10;
  FORK_POLL_DELAY_MS = 1500;

{ Extract the host component of a URL (no scheme, path or port). }
function ExtractUrlHost(const AUrl: string): string;
var
  P: Int;
begin
  Result := AUrl;
  P := Pos('://', Result);
  if P >= 0 then
    Result := Copy(Result, P + 3, Length(Result) - P - 3);
  P := Pos('/', Result);
  if P >= 0 then
    Result := Copy(Result, 0, P);
  P := Pos(':', Result);
  if P >= 0 then
    Result := Copy(Result, 0, P);
  Result := LowerCase(Result);
end;

function HostMatches(const AHost, ADomain: string): Boolean;
begin
  Result := (AHost = ADomain) or
    ((Length(AHost) > Length(ADomain)) and EndsStr('.' + ADomain, AHost));
end;

{ The node at the dotted APath ('object.sha') under ADoc; nil when a step
  is missing or not an object. }
function JsonAtPath(ADoc: TJSONData; const APath: string): TJSONData;
var
  Steps: TList<string>;
  I: Int;
begin
  Result := ADoc;
  Steps := SplitChar(APath, Ord('.'));
  for I := 0 to Steps.Count - 1 do
  begin
    if (Result = nil) or (Result.JSONType <> jtObject) then
      Exit(nil);
    Result := TJSONObject(Result).Find(Steps[I]);
  end;
end;

{ Parse AJson and return the string at APath. False when the document is
  not valid JSON or the path is absent - never dereferences nil. }
function TryGetJsonString(const AJson, APath: string;
  out AValue: string): Boolean;
var
  Doc, Node: TJSONData;
begin
  Result := False;
  AValue := '';
  if AJson = '' then
    Exit;
  try
    Doc := GetJSON(AJson);
  except
    Exit;
  end;
  Node := JsonAtPath(Doc, APath);
  if (Node <> nil) and not Node.IsNull() then
  begin
    AValue := Node.AsString;
    Result := True;
  end;
end;

{ TForgeDetector }

static function TForgeDetector.DetectForge(const AUrl: string): TForgeType;
var
  Host: string;
begin
  Host := ExtractUrlHost(AUrl);

  if (Host = 'github.com') or (Host = 'raw.githubusercontent.com') or
     HostMatches(Host, 'github.com') or
     HostMatches(Host, 'githubusercontent.com') then
    Exit(ftGitHub);

  if (Host = 'codeberg.org') or HostMatches(Host, 'codeberg.org') or
     (Copy(Host, 0, 6) = 'gitea.') then
    Exit(ftGitea);

  if (Host = 'sr.ht') or HostMatches(Host, 'sr.ht') then
    Exit(ftSourceHut);

  Result := ftUnknown;
end;

{ AText without one trailing '/'. }
function WithoutTrailingSlash(const AText: string): string;
begin
  Result := AText;
  if EndsStr('/', Result) then
    Result := Copy(Result, 0, Length(Result) - 1);
end;

{ AText after the first AMarker in it; '' when AMarker is not there. }
function After(const AText, AMarker: string): string;
var
  P: Int;
begin
  P := Pos(AMarker, AText);
  if P < 0 then
    Exit('');
  Result := Copy(AText, P + Length(AMarker), Length(AText) - P - Length(AMarker));
end;

{ AText up to the first '/' in it (all of AText when there is none). }
function BeforeSlash(const AText: string): string;
var
  P: Int;
begin
  P := Pos('/', AText);
  if P < 0 then
    Result := AText
  else
    Result := Copy(AText, 0, P);
end;

{ 'owner/repo/...' split into AOwner and ARepo; both stay '' when there is
  no '/'. }
procedure SplitOwnerRepo(const APath: string; out AOwner, ARepo: string);
var
  P: Int;
begin
  AOwner := '';
  ARepo := '';
  P := Pos('/', APath);
  if P < 0 then
    Exit;
  AOwner := Copy(APath, 0, P);
  ARepo := BeforeSlash(Copy(APath, P + 1, Length(APath) - P - 1));
end;

static procedure TForgeDetector.ParseGitHubRepo(const AUrl: string;
  out AOwner, ARepo: string);
var
  CleanUrl: string;
begin
  AOwner := '';
  ARepo := '';

  CleanUrl := WithoutTrailingSlash(AUrl);
  if CleanUrl = '' then
    Exit;

  if Pos('raw.githubusercontent.com', CleanUrl) >= 0 then
    SplitOwnerRepo(After(CleanUrl, 'raw.githubusercontent.com/'), AOwner, ARepo)
  else if Pos('github.com', CleanUrl) >= 0 then
    SplitOwnerRepo(After(CleanUrl, 'github.com/'), AOwner, ARepo);
end;

static procedure TForgeDetector.ParseGiteaRepo(const AUrl: string;
  out AOwner, ARepo: string);
var
  Path: string;
  SlashPos: Int;
begin
  AOwner := '';
  ARepo := '';

  if Pos('://', AUrl) < 0 then
    Exit;
  // Past the scheme, then past the host
  Path := After(AUrl, '://');
  SlashPos := Pos('/', Path);
  if SlashPos < 0 then
    Exit;
  Path := WithoutTrailingSlash(Copy(Path, SlashPos + 1, Length(Path) - SlashPos - 1));
  if Path = '' then
    Exit;

  SplitOwnerRepo(Path, AOwner, ARepo);
end;

static function TForgeDetector.GetTokenEnvVar(AForge: TForgeType): string;
begin
  case AForge of
    ftGitHub: Result := 'PASBUILD_GITHUB_TOKEN';
    ftGitea: Result := 'PASBUILD_GITEA_TOKEN';
  else
    Result := '';
  end;
end;

static function TForgeDetector.LookupToken(AForge: TForgeType): string;
var
  EnvVar: string;
begin
  EnvVar := GetTokenEnvVar(AForge);
  if EnvVar <> '' then
    Result := GetEnvironmentVariable(EnvVar)
  else
    Result := '';

  if (Result = '') and (AForge = ftGitHub) then
    Result := GetEnvironmentVariable('GITHUB_TOKEN');
end;

static function TForgeDetector.GetPublishBranchName(
  const AName, AVersion: string): string;
begin
  Result := 'publish/' + AName + '-' + AVersion;
end;

{ TGitHubForge }

constructor TGitHubForge.Create(const AToken, AOwner, ARepo: string);
begin
  inherited Create();
  FToken := AToken;
  FOwner := AOwner;
  FRepo := ARepo;
  FForkOwner := '';
  FDefaultBranch := '';
end;

static function TGitHubForge.BuildCreateRefBody(const ABranchName,
  ASha: string): string;
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject.Create();
  try
    Obj.Add('ref', 'refs/heads/' + ABranchName);
    Obj.Add('sha', ASha);
    Result := Obj.AsJSON();
  finally
    Obj.Free();
  end;
end;

static function TGitHubForge.BuildContentsBody(const AMessage, AContent,
  ABranch, AExistingSha: string): string;
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject.Create();
  try
    Obj.Add('message', AMessage);
    Obj.Add('content', Base64Encode(AContent));
    Obj.Add('branch', ABranch);
    if AExistingSha <> '' then
      Obj.Add('sha', AExistingSha);
    Result := Obj.AsJSON();
  finally
    Obj.Free();
  end;
end;

static function TGitHubForge.BuildPullRequestBody(const ATitle, ABody, AHead,
  ABase: string): string;
var
  Obj: TJSONObject;
begin
  Obj := TJSONObject.Create();
  try
    Obj.Add('title', ATitle);
    Obj.Add('body', ABody);
    Obj.Add('head', AHead);
    Obj.Add('base', ABase);
    Result := Obj.AsJSON();
  finally
    Obj.Free();
  end;
end;

function TGitHubForge.ApiRequest(const AMethod, AUrl, ABody: string;
  out AResponse: string): Int;
var
  Client: THttpClient;
  Headers: TList<string>;
  Response: THttpClientResponse;
begin
  Result := 0;
  AResponse := '';

  InstallOpenSSLProvider();  // forge APIs are https only; idempotent
  Client := THttpClient.Create();
  Headers := TList<string>.Create();
  Headers.Add('Authorization: Bearer ' + FToken);
  Headers.Add('Accept: application/vnd.github+json');
  Headers.Add('User-Agent: PasBuild/1.0');
  if ABody <> '' then
    Headers.Add('Content-Type: application/json');

  // The client verifies the server's certificate: the Authorization header
  // carries the user's token.  Every status is returned, so the caller
  // gets the real status code and error body.
  try
    Response := Client.Request(AMethod, AUrl, Headers, ABody);
  except
    on E: Exception do
    begin
      TUtils.LogError('GitHub API connection failed: ' + E.Message);
      Exit;
    end;
  end;
  { No response: the connection or the TLS handshake failed }
  if Response = nil then
  begin
    TUtils.LogError('GitHub API connection failed: no response from ' + AUrl);
    Exit;
  end;
  Result := Response.Status;
  AResponse := Response.Body;
end;

function TGitHubForge.GetAuthenticatedUser: string;
var
  Status: Int;
  Response: string;
begin
  Result := '';
  Status := ApiRequest('GET', GITHUB_API + '/user', '', Response);
  if Status <> 200 then
  begin
    TUtils.LogError(Format(
      'Cannot resolve the authenticated GitHub user (HTTP %d). ' +
      'Check that the token is valid.', [Status]));
    Exit;
  end;
  if not TryGetJsonString(Response, 'login', Result) then
    TUtils.LogError('Unexpected response from GitHub /user endpoint.');
end;

function TGitHubForge.GetDefaultBranch: string;
var
  Status: Int;
  Response: string;
begin
  if FDefaultBranch <> '' then
    Exit(FDefaultBranch);

  Result := '';
  Status := ApiRequest('GET',
    GITHUB_API + '/repos/' + FOwner + '/' + FRepo, '', Response);
  if Status <> 200 then
  begin
    TUtils.LogError(Format(
      'Cannot read repository %s/%s (HTTP %d).', [FOwner, FRepo, Status]));
    Exit;
  end;
  if TryGetJsonString(Response, 'default_branch', FDefaultBranch) then
    Result := FDefaultBranch
  else
    TUtils.LogError('Unexpected repository response from GitHub API.');
end;

function TGitHubForge.ForkRepository: Boolean;
var
  Status, Attempt: Int;
  Response: string;
begin
  Result := False;

  FForkOwner := GetAuthenticatedUser();
  if FForkOwner = '' then
    Exit;

  // Publishing to a registry the user owns: no fork involved
  if SameText(FForkOwner, FOwner) then
  begin
    TUtils.LogInfo('  You own the registry; submitting from a branch in ' +
      FOwner + '/' + FRepo + ' (no fork needed)');
    Exit(True);
  end;

  TUtils.LogInfo('  Forking repository to ' + FForkOwner + '/' + FRepo + '...');

  Status := ApiRequest('POST',
    GITHUB_API + '/repos/' + FOwner + '/' + FRepo + '/forks', '', Response);
  // 202 = fork queued (asynchronous); 200/201 possible when it already exists
  if (Status < 200) or (Status >= 300) then
  begin
    TUtils.LogError(Format('Fork request failed (HTTP %d): %s',
      [Status, Response]));
    Exit;
  end;

  // Forking is asynchronous - poll until the fork repository responds
  for Attempt := 1 to FORK_POLL_ATTEMPTS do
  begin
    Status := ApiRequest('GET',
      GITHUB_API + '/repos/' + FForkOwner + '/' + FRepo, '', Response);
    if Status = 200 then
      Exit(True);
    Sleep(FORK_POLL_DELAY_MS);
  end;

  TUtils.LogError(Format(
    'Fork of %s/%s did not become ready in time. Retry in a moment.',
    [FOwner, FRepo]));
end;

function TGitHubForge.CreateBranch(const ABranchName: string): Boolean;
var
  Status: Int;
  Response, BaseBranch, BaseSha, BranchOwner: string;
begin
  Result := False;

  BranchOwner := FForkOwner;
  if BranchOwner = '' then
    BranchOwner := FOwner;

  BaseBranch := GetDefaultBranch();
  if BaseBranch = '' then
    Exit;

  Status := ApiRequest('GET',
    GITHUB_API + '/repos/' + BranchOwner + '/' + FRepo +
    '/git/ref/heads/' + BaseBranch, '', Response);
  if Status <> 200 then
  begin
    TUtils.LogError(Format(
      'Cannot read %s branch of %s/%s (HTTP %d).',
      [BaseBranch, BranchOwner, FRepo, Status]));
    Exit;
  end;
  if not TryGetJsonString(Response, 'object.sha', BaseSha) then
  begin
    TUtils.LogError('Unexpected git-ref response from GitHub API.');
    Exit;
  end;

  Status := ApiRequest('POST',
    GITHUB_API + '/repos/' + BranchOwner + '/' + FRepo + '/git/refs',
    BuildCreateRefBody(ABranchName, BaseSha), Response);

  if (Status >= 200) and (Status < 300) then
    Exit(True);

  // 422: reference already exists - reuse it (e.g. a retried publish)
  if Status = 422 then
  begin
    Status := ApiRequest('GET',
      GITHUB_API + '/repos/' + BranchOwner + '/' + FRepo +
      '/git/ref/heads/' + ABranchName, '', Response);
    if Status = 200 then
    begin
      TUtils.LogWarning('Branch ' + ABranchName + ' already exists; reusing it.');
      Exit(True);
    end;
  end;

  TUtils.LogError(Format('Cannot create branch %s (HTTP %d): %s',
    [ABranchName, Status, Response]));
end;

function TGitHubForge.CreateOrUpdateFile(const ABranchName, AFilePath,
  AContent, AMessage: string): Boolean;
var
  Status: Int;
  Response, ExistingSha, FileOwner: string;
begin
  Result := False;

  FileOwner := FForkOwner;
  if FileOwner = '' then
    FileOwner := FOwner;

  // The contents API requires the current blob sha when updating an
  // existing file (404 simply means the file is new)
  ExistingSha := '';
  Status := ApiRequest('GET',
    GITHUB_API + '/repos/' + FileOwner + '/' + FRepo + '/contents/' +
    AFilePath + '?ref=' + ABranchName, '', Response);
  if Status = 200 then
    TryGetJsonString(Response, 'sha', ExistingSha);

  Status := ApiRequest('PUT',
    GITHUB_API + '/repos/' + FileOwner + '/' + FRepo + '/contents/' +
    AFilePath,
    BuildContentsBody(AMessage, AContent, ABranchName, ExistingSha),
    Response);

  if (Status >= 200) and (Status < 300) then
    Exit(True);

  TUtils.LogError(Format('Cannot upload %s (HTTP %d): %s',
    [AFilePath, Status, Response]));
end;

static function TGitHubForge.BuildOpenPullsUrl(const AOwner, ARepo,
  AHeadOwner, ABranchName: string): string;
begin
  Result := GITHUB_API + '/repos/' + AOwner + '/' + ARepo +
    '/pulls?state=open&head=' + AHeadOwner + ':' + ABranchName;
end;

static function TGitHubForge.ParseFirstPullRequestUrl(const AJson: string): string;
var
  Doc, First, Url: TJSONData;
begin
  Result := '';
  try
    Doc := GetJSON(AJson);
  except
    Exit;
  end;
  if (Doc.JSONType = jtArray) and (Doc.Count > 0) then
  begin
    First := TJSONArray(Doc).Items[0];
    if First.JSONType = jtObject then
    begin
      Url := TJSONObject(First).Find('html_url');
      if (Url <> nil) and (Url.JSONType = jtString) then
        Result := Url.AsString;
    end;
  end;
end;

function TGitHubForge.FindOpenPullRequest(const ABranchName: string): string;
var
  Status: Int;
  Response, HeadOwner: string;
begin
  Result := '';
  HeadOwner := FForkOwner;
  if HeadOwner = '' then
    HeadOwner := FOwner;
  Status := ApiRequest('GET', BuildOpenPullsUrl(FOwner, FRepo, HeadOwner,
    ABranchName), '', Response);
  if Status = 200 then
    Result := ParseFirstPullRequestUrl(Response);
end;

function TGitHubForge.CreatePullRequest(const ABranchName, ATitle,
  ABody: string): string;
var
  Status: Int;
  Response, Head, BaseBranch: string;
begin
  Result := '';

  BaseBranch := GetDefaultBranch();
  if BaseBranch = '' then
    Exit;

  // Cross-fork pull requests must qualify the head with the fork owner
  if (FForkOwner <> '') and (not SameText(FForkOwner, FOwner)) then
    Head := FForkOwner + ':' + ABranchName
  else
    Head := ABranchName;

  Status := ApiRequest('POST',
    GITHUB_API + '/repos/' + FOwner + '/' + FRepo + '/pulls',
    BuildPullRequestBody(ATitle, ABody, Head, BaseBranch), Response);

  if (Status >= 200) and (Status < 300) then
  begin
    if not TryGetJsonString(Response, 'html_url', Result) then
      TUtils.LogWarning('Pull request created but no URL was returned.');
  end
  else
    TUtils.LogError(Format('Cannot create pull request (HTTP %d): %s',
      [Status, Response]));
end;

end.
