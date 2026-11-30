{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.Publish;

interface

uses
  StrUtils,
  IO.Files,
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command;

type
  { Raised for publish-specific configuration problems (module lookup,
    unresolvable module dependencies, ...) }
  EPublishError = class(Exception);

  TPublishCommand = class(TBuildCommand)
  private
    FArchiveUrl: string;
    FRegistryId: string;
    FDryRun: Boolean;
    FSha256Override: string;
    FModuleRegistry: TModuleRegistry; // borrowed; nil for single-module
    FProjectRoot: string;             // the aggregator's directory, for a module
    function GetSourceArchivePath: string;
    function GetRegistryUrlForPublish: string;
    function WriteManifestFile(const ADir, AFileName, AContent: string): string;
    function ResolveOriginHash(const AArchivePath: string;
      out ASha256: string; out ASize: Int64): Boolean;
    function FetchExistingVersions(const ARegistryUrl: string): TStringList;
  protected
    function GetName: string; override;
  public
    constructor Create(AConfig: TProjectConfig; AProfileIds: TStringList;
      const AArchiveUrl, ARegistryId: string; ADryRun: Boolean);
    { Publish a library module of a multi-module project. Changes the
      current directory to the module directory so the source-package
      dependency and all relative output paths operate on the module. }
    constructor CreateForModule(AProfileIds: TStringList;
      ARegistry: TModuleRegistry;
      const AModuleName, AArchiveUrl, ARegistryId: string; ADryRun: Boolean);

    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;

    static function ValidateForPublish(AConfig: TProjectConfig): TStringList;
    static function GenerateVersionManifest(AConfig: TProjectConfig;
      const AArchiveUrl, ASha256: string; ASize: Int64;
      ARegistry: TModuleRegistry = nil): string;
    static function GeneratePackageManifest(AConfig: TProjectConfig;
      AExistingVersions: TStringList = nil): string;
    static function GetRegistryManifestPath(const AName, AVersion: string): string;
    { True when AVersion appears in the registry's version list (nil = the
      registry has no package.xml for this package yet) }
    static function IsVersionPublished(AExistingVersions: TStringList;
      const AVersion: string): Boolean;
    { True for development versions ending in -SNAPSHOT, which must never
      enter a registry: registry versions are immutable }
    static function IsSnapshotVersion(const AVersion: string): Boolean;
    { Parse the <versions> list out of an existing registry package.xml.
      Returns an empty list (never raises) for invalid or non-XML input. }
    static function ExtractVersionsFromPackageXml(const AXml: string): TStringList;

    property ArchiveUrl: string read FArchiveUrl write FArchiveUrl;
    property RegistryId: string read FRegistryId write FRegistryId;
    property DryRun: Boolean read FDryRun write FDryRun;
    property Sha256Override: string read FSha256Override write FSha256Override;
  end;

implementation

uses
  DateUtils, Xml.Types, Xml.Reader,
  PasBuild.Utils,
  PasBuild.Crypto.SHA256,
  PasBuild.Settings,
  PasBuild.Remote,
  PasBuild.Remote.Registry,
  PasBuild.Remote.Forge,
  PasBuild.ProjectFlattener,
  PasBuild.Command.SourcePackage;

{ TPublishCommand }

constructor TPublishCommand.Create(AConfig: TProjectConfig;
  AProfileIds: TStringList; const AArchiveUrl, ARegistryId: string;
  ADryRun: Boolean);
begin
  inherited Create(AConfig, AProfileIds);
  FArchiveUrl := AArchiveUrl;
  FRegistryId := ARegistryId;
  FDryRun := ADryRun;
  FModuleRegistry := nil;
end;

constructor TPublishCommand.CreateForModule(AProfileIds: TStringList;
  ARegistry: TModuleRegistry;
  const AModuleName, AArchiveUrl, ARegistryId: string; ADryRun: Boolean);
var
  Module: TModuleInfo;
begin
  Module := ARegistry.FindModuleByName(AModuleName);
  if not Assigned(Module) then
    raise EPublishError.CreateFmt('Module not found: %s', [AModuleName]);

  if Module.Config.BuildConfig.ProjectType <> ptLibrary then
  begin
    case Module.Config.BuildConfig.ProjectType of
      ptApplication: raise EPublishError.CreateFmt(
        'Only library modules can be published. Module "%s" has packaging: application.',
        [AModuleName]);
      ptPom: raise EPublishError.CreateFmt(
        'Only library modules can be published. Module "%s" has packaging: pom.',
        [AModuleName]);
    else
      raise EPublishError.CreateFmt(
        'Only library modules can be published. Module "%s" is not a library.',
        [AModuleName]);
    end;
  end;

  // The source-package dependency and every relative path (target/,
  // target/publish/) resolve against the current directory; without this
  // the aggregator's tree would be archived under the module's name
  FProjectRoot := GetCurrentDir();
  if not SetCurrentDir(Module.Path) then
    raise EPublishError.CreateFmt(
      'Cannot change to module directory: %s', [Module.Path]);
  TUtils.LogInfo('Publishing module ' + AModuleName + ' from ' + Module.Path);

  inherited Create(Module.Config, AProfileIds);
  FArchiveUrl := AArchiveUrl;
  FRegistryId := ARegistryId;
  FDryRun := ADryRun;
  FModuleRegistry := ARegistry;
end;

function TPublishCommand.GetName: string;
begin
  Result := 'publish';
end;

function TPublishCommand.GetDependencies: TBuildCommandList;
var
  Errors: TStringList;
  SourcePackage: TSourcePackageCommand;
begin
  Result := TBuildCommandList.Create();
  try
    // Skip the source-package build when validation will reject the
    // project anyway; Execute reports the validation errors
    Errors := ValidateForPublish(Config);
    try
      if Errors.Count = 0 then
      begin
        SourcePackage := TSourcePackageCommand.Create(Config, ProfileIds);
        // A module's archive must build without its aggregator, and
        // carry the project's licence when it has none of its own
        SourcePackage.ModuleRegistry := FModuleRegistry;
        SourcePackage.ProjectRoot := FProjectRoot;
        Result.Add(SourcePackage);
      end;
    finally
      Errors.Free();
    end;
  except
    Result.Free();
    raise;
  end;
end;

static function TPublishCommand.ValidateForPublish(
  AConfig: TProjectConfig): TStringList;
begin
  Result := TStringList.Create();

  if AConfig.BuildConfig.ProjectType <> ptLibrary then
  begin
    case AConfig.BuildConfig.ProjectType of
      ptApplication: Result.Add('Only library projects can be published. Current packaging: application.');
      ptPom: Result.Add('Only library projects can be published. Current packaging: pom.');
    else
      Result.Add('Only library projects can be published.');
    end;
  end;

  if AConfig.Name = '' then
    Result.Add('Project name is required for publishing.');

  if AConfig.Version = '' then
    Result.Add('Project version is required for publishing.');

  // The Unknown/Proprietary defaults stand in for an absent <author> or
  // <license>; they must not reach a registry
  if (AConfig.Author = '') or not AConfig.AuthorDeclared then
    Result.Add('Project author is required for publishing: set <author> in ' +
      'project.xml (a module inherits its aggregator''s).');

  if (AConfig.License = '') or not AConfig.LicenseDeclared then
    Result.Add('Project license is required for publishing: set <license> in ' +
      'project.xml (a module inherits its aggregator''s).');
end;

static function TPublishCommand.IsSnapshotVersion(const AVersion: string): Boolean;
const
  SUFFIX = '-SNAPSHOT';
begin
  Result := (Length(AVersion) > Length(SUFFIX)) and EndsText(SUFFIX, AVersion);
end;

static function TPublishCommand.IsVersionPublished(
  AExistingVersions: TStringList; const AVersion: string): Boolean;
var
  I: Int;
begin
  Result := False;
  if not Assigned(AExistingVersions) then
    Exit;
  for I := 0 to AExistingVersions.Count - 1 do
    if AExistingVersions[I] = AVersion then
      Exit(True);
end;

static function TPublishCommand.GetRegistryManifestPath(
  const AName, AVersion: string): string;
begin
  Result := 'packages/' + TRegistryManager.GetNamePrefix(AName) + '/' +
    AName + '/' + AVersion + '.xml';
end;

static function TPublishCommand.GenerateVersionManifest(
  AConfig: TProjectConfig; const AArchiveUrl, ASha256: string;
  ASize: Int64; ARegistry: TModuleRegistry): string;
var
  Lines: TStringList;
  DepNames, DepVersions: TStringList;
  I: Int;
  Timestamp: string;
begin
  Timestamp := TUtils.UtcTimestamp();

  // Collect the full dependency list up front: external registry
  // dependencies plus inter-module dependencies translated to their
  // published package names and versions
  DepNames := TStringList.Create();
  DepVersions := TStringList.Create();
  try
    for I := 0 to AConfig.Dependencies.Count - 1 do
    begin
      DepNames.Add(AConfig.Dependencies[I].Name);
      DepVersions.Add(AConfig.Dependencies[I].Version);
    end;

    try
      TProjectFlattener.ResolveModuleDependencies(AConfig, ARegistry,
        DepNames, DepVersions);
    except
      on E: EModuleDependencyError do
        raise EPublishError.Create('Cannot publish ' + E.Message);
    end;

    Lines := TStringList.Create();
    try
      Lines.Add('<?xml version="1.0" encoding="UTF-8"?>');
      Lines.Add('<release>');
      Lines.Add('  <name>' + TUtils.XmlEscapeText(AConfig.Name) + '</name>');
      Lines.Add('  <version>' + TUtils.XmlEscapeText(AConfig.Version) + '</version>');
      Lines.Add('  <author>' + TUtils.XmlEscapeText(AConfig.Author) + '</author>');
      Lines.Add('  <license>' + TUtils.XmlEscapeText(AConfig.License) + '</license>');

      if AConfig.Description <> '' then
        Lines.Add('  <description>' + TUtils.XmlEscapeText(AConfig.Description) + '</description>');

      Lines.Add('');
      Lines.Add('  <origin>');
      Lines.Add('    <url>' + TUtils.XmlEscapeText(AArchiveUrl) + '</url>');
      Lines.Add('    <sha256>' + ASha256 + '</sha256>');
      Lines.Add('    <size>' + IntToStr(ASize) + '</size>');
      Lines.Add('  </origin>');

      Lines.Add('');
      { The compilers the project declares; without a declaration, the one
        publishing it, at its version, which is all that is known to work }
      Lines.Add('  <compilers>');
      if Length(AConfig.Compilers) > 0 then
        for I := 0 to High(AConfig.Compilers) do
        begin
          Lines.Add('    <compiler>');
          Lines.Add('      <name>' + TUtils.XmlEscapeText(AConfig.Compilers[I].Name) + '</name>');
          if AConfig.Compilers[I].MinimumVersion <> '' then
            Lines.Add('      <minimumVersion>' +
              TUtils.XmlEscapeText(AConfig.Compilers[I].MinimumVersion) + '</minimumVersion>');
          Lines.Add('    </compiler>');
        end
      else
      begin
        Lines.Add('    <compiler>');
        Lines.Add('      <name>' + TUtils.DetectCompilerName() + '</name>');
        Lines.Add('      <minimumVersion>' + TUtils.DetectCompilerVersion() + '</minimumVersion>');
        Lines.Add('    </compiler>');
      end;
      Lines.Add('  </compilers>');

      Lines.Add('');
      if DepNames.Count > 0 then
      begin
        Lines.Add('  <dependencies>');
        for I := 0 to DepNames.Count - 1 do
        begin
          Lines.Add('    <dependency>');
          Lines.Add('      <name>' + TUtils.XmlEscapeText(DepNames[I]) + '</name>');
          Lines.Add('      <version>' + TUtils.XmlEscapeText(DepVersions[I]) + '</version>');
          Lines.Add('    </dependency>');
        end;
        Lines.Add('  </dependencies>');
      end
      else
        Lines.Add('  <dependencies/>');

      Lines.Add('');
      Lines.Add('  <publishedAt>' + Timestamp + '</publishedAt>');
      Lines.Add('</release>');

      Result := Lines.Text;
    finally
      Lines.Free();
    end;
  finally
    DepVersions.Free();
    DepNames.Free();
  end;
end;

static function TPublishCommand.ExtractVersionsFromPackageXml(
  const AXml: string): TStringList;
var
  Root, VersionsNode, V: TXMLElement;
begin
  Result := TStringList.Create();
  if Trim(AXml) = '' then
    Exit;

  try
    Root := GetXML(AXml).Root;
  except
    // Invalid XML (e.g. an HTML error page): behave as "no versions"
    Exit;
  end;
  if Root = nil then
    Exit;
  VersionsNode := Root.Find('versions');
  if VersionsNode = nil then
    Exit;
  for V in VersionsNode.Elements('version') do
    Result.Add(Trim(V.Text));
end;

static function TPublishCommand.GeneratePackageManifest(
  AConfig: TProjectConfig; AExistingVersions: TStringList): string;
var
  Lines: TStringList;
  Versions: TStringList;
  I: Int;
begin
  Lines := TStringList.Create();
  try
    Lines.Add('<?xml version="1.0" encoding="UTF-8"?>');
    Lines.Add('<package>');
    Lines.Add('  <name>' + TUtils.XmlEscapeText(AConfig.Name) + '</name>');

    if AConfig.Description <> '' then
      Lines.Add('  <description>' + TUtils.XmlEscapeText(AConfig.Description) + '</description>');

    Lines.Add('  <author>' + TUtils.XmlEscapeText(AConfig.Author) + '</author>');
    Lines.Add('  <license>' + TUtils.XmlEscapeText(AConfig.License) + '</license>');

    if AConfig.RepoUrl <> '' then
      Lines.Add('  <repoUrl>' + TUtils.XmlEscapeText(AConfig.RepoUrl) + '</repoUrl>');

    if AConfig.Keywords.Count > 0 then
    begin
      Lines.Add('');
      Lines.Add('  <keywords>');
      for I := 0 to AConfig.Keywords.Count - 1 do
        Lines.Add('    <keyword>' + TUtils.XmlEscapeText(AConfig.Keywords[I]) + '</keyword>');
      Lines.Add('  </keywords>');
    end;

    // Merge the previously published versions with the current one so a
    // new release never erases the registry's version history
    Versions := TStringList.Create();
    try
      if Assigned(AExistingVersions) then
        Versions.AddStrings(AExistingVersions);
      if Versions.IndexOf(AConfig.Version) < 0 then
        Versions.Add(AConfig.Version);

      Lines.Add('');
      Lines.Add('  <versions>');
      for I := 0 to Versions.Count - 1 do
        Lines.Add('    <version>' + TUtils.XmlEscapeText(Versions[I]) + '</version>');
      Lines.Add('  </versions>');
      Lines.Add('</package>');
    finally
      Versions.Free();
    end;

    Result := Lines.Text;
  finally
    Lines.Free();
  end;
end;

function TPublishCommand.GetSourceArchivePath: string;
var
  BaseName, OutputDir: string;
begin
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  BaseName := Config.Name;
  if BaseName = '' then
    BaseName := 'project';
  Result := OutputDir + DirectorySeparator + BaseName + '-' +
    Config.Version + '-src.zip';
end;

function TPublishCommand.GetRegistryUrlForPublish: string;
var
  I: Int;
  Settings: TSettings;
begin
  if FRegistryId <> '' then
  begin
    for I := 0 to Config.Repositories.Count - 1 do
      if Config.Repositories[I].Id = FRegistryId then
        Exit(Config.Repositories[I].Url);

    Settings := TSettingsLoader.LoadSettings(TSettingsLoader.GetDefaultPath());
    try
      for I := 0 to Settings.Repositories.Count - 1 do
        if Settings.Repositories[I].Id = FRegistryId then
          Exit(Settings.Repositories[I].Url);
    finally
      Settings.Free();
    end;

    raise EPublishError.CreateFmt(
      'Unknown registry id "%s": no matching <repository> in project.xml ' +
      'or ~/.pasbuild/settings.xml.', [FRegistryId]);
  end;

  if Config.Repositories.Count > 0 then
    Exit(Config.Repositories[0].Url);

  Settings := TSettingsLoader.LoadSettings(TSettingsLoader.GetDefaultPath());
  try
    if Settings.Repositories.Count > 0 then
      Exit(Settings.Repositories[0].Url);
  finally
    Settings.Free();
  end;

  Result := GetEnvironmentVariable('PASBUILD_REGISTRY_URL');
  if Result = '' then
    Result := DEFAULT_REGISTRY_URL;
end;

function TPublishCommand.WriteManifestFile(
  const ADir, AFileName, AContent: string): string;
begin
  Result := IncludeTrailingPathDelimiter(ADir) + AFileName;
  ForceDirectories(ExtractFileDir(Result));
  WriteFile(Result, AContent);
end;

function GetFileByteSize(const AFilePath: string): Int64;
begin
  try
    Result := FileSize(AFilePath);
  except
    Result := 0;
  end;
end;

function IsSha256Hex(const AValue: string): Boolean;
var
  I: Int;
begin
  Result := False;
  if Length(AValue) <> 64 then
    Exit;
  for I := 0 to 63 do
    if not (((AValue[I] >= Ord('0')) and (AValue[I] <= Ord('9'))) or
            ((AValue[I] >= Ord('a')) and (AValue[I] <= Ord('f'))) or
            ((AValue[I] >= Ord('A')) and (AValue[I] <= Ord('F')))) then
      Exit;
  Result := True;
end;

function TPublishCommand.ResolveOriginHash(const AArchivePath: string;
  out ASha256: string; out ASize: Int64): Boolean;
var
  Client: TRemoteClient;
  TempPath, LocalSha: string;
begin
  Result := False;
  LocalSha := SHA256File(AArchivePath);
  ASize := GetFileByteSize(AArchivePath);
  ASha256 := '';

  if FSha256Override <> '' then
  begin
    if not IsSha256Hex(FSha256Override) then
    begin
      TUtils.LogError('--sha256 must be 64 hexadecimal characters.');
      Exit;
    end;
    ASha256 := LowerCase(FSha256Override);
    if ASha256 <> LowerCase(LocalSha) then
      TUtils.LogWarning('--sha256 differs from the locally generated ' +
        'archive; the manifest size reflects the local archive.');
    Exit(True);
  end;

  // Consumers verify the hash against the bytes they download from the
  // origin URL, so hash the remote file - not the locally generated one,
  // which may legitimately differ (forge-generated archives, re-zips)
  TempPath := IncludeTrailingPathDelimiter(GetTempDir()) +
    'pasbuild-publish-verify-' + IntToStr(GetProcessID()) + '.zip';
  Client := TRemoteClient.Create();
  try
    try
      TUtils.LogInfo('Downloading release archive to compute its checksum...');
      Client.DownloadFile(FArchiveUrl, TempPath);
      ASha256 := SHA256File(TempPath);
      ASize := GetFileByteSize(TempPath);
      if LowerCase(ASha256) <> LowerCase(LocalSha) then
      begin
        TUtils.LogWarning('The remote archive does not match the locally ' +
          'generated source package:');
        TUtils.LogWarning('  remote sha256: ' + LowerCase(ASha256));
        TUtils.LogWarning('  local  sha256: ' + LowerCase(LocalSha));
        TUtils.LogWarning('The manifest uses the remote hash. Verify the ' +
          'URL points at the intended release archive.');
      end;
      Result := True;
    except
      on E: Exception do
      begin
        if FDryRun then
        begin
          TUtils.LogWarning('Cannot download ' + FArchiveUrl + ': ' + E.Message);
          TUtils.LogWarning('Dry-run continues with the local archive hash; ' +
            'a real publish must be able to fetch the release archive.');
          ASha256 := LocalSha;
          Result := True;
        end
        else
        begin
          TUtils.LogError('Cannot download the release archive: ' + E.Message);
          TUtils.LogError('Fix --archive-url, or pass --sha256 <hex> if the ' +
            'file is not reachable from this machine.');
        end;
      end;
    end;
  finally
    if FileExists(TempPath) then
      DeleteFile(TempPath);
    Client.Free();
  end;
end;

function TPublishCommand.FetchExistingVersions(
  const ARegistryUrl: string): TStringList;
var
  Client: TRemoteClient;
  Base, Url, Xml: string;
begin
  Result := nil;
  Base := ARegistryUrl;
  if (Base <> '') and not EndsStr('/', Base) then
    Base := Base + '/';
  Url := Base + 'packages/' + TRegistryManager.GetNamePrefix(Config.Name) +
    '/' + Config.Name + '/package.xml';

  Client := TRemoteClient.Create();
  try
    try
      Xml := Client.FetchText(Url);
      Result := ExtractVersionsFromPackageXml(Xml);
    except
      // Not found or unreachable: treated as the first publish
      on ENetworkError do
        Result := nil;
    end;
  finally
    Client.Free();
  end;
end;

function TPublishCommand.Execute: Int;
var
  Errors: TStringList;
  ExistingVersions: TStringList;
  I: Int;
  ArchivePath, EffectiveUrl, Sha256: string;
  ArchiveSize: Int64;
  VersionManifest, PackageManifest: string;
  OutputDir, ManifestPath, PackagePath: string;
  VersionFilePath, PackageFilePath: string;
  Forge: TForgeType;
  RegistryUrl, Token, BranchName, PrUrl: string;
  Owner, Repo: string;
  GitHub: TGitHubForge;
begin
  Result := 0;

  TUtils.LogInfo('Publishing package...');

  Errors := ValidateForPublish(Config);
  try
    if Errors.Count > 0 then
    begin
      for I := 0 to Errors.Count - 1 do
        TUtils.LogError(Errors[I]);
      Result := 1;
      Exit;
    end;
  finally
    Errors.Free();
  end;

  if IsSnapshotVersion(Config.Version) then
  begin
    if FDryRun then
      TUtils.LogWarning(Config.Version + ' is a development (SNAPSHOT) ' +
        'version; a real publish would be refused.')
    else
    begin
      TUtils.LogError('Cannot publish development version ' +
        Config.Version + '. Registry versions are immutable; publish a ' +
        'release version instead.');
      Result := 1;
      Exit;
    end;
  end;

  ArchivePath := GetSourceArchivePath();
  if not FileExists(ArchivePath) then
  begin
    TUtils.LogError('Source archive not found: ' + ArchivePath);
    TUtils.LogError('Run "pasbuild source-package" first.');
    Result := 1;
    Exit;
  end;

  TUtils.LogInfo('Source archive: ' + ArchivePath);

  if FArchiveUrl <> '' then
    EffectiveUrl := FArchiveUrl
  else if FDryRun then
  begin
    TUtils.LogWarning('No --archive-url given; the dry-run manifest uses a ' +
      'placeholder URL and the local archive hash.');
    EffectiveUrl := 'https://example.invalid/' + Config.Name + '-' +
      Config.Version + '-src.zip';
  end
  else
  begin
    TUtils.LogError('No --archive-url provided.');
    TUtils.LogError('Upload your source archive and re-run with:');
    TUtils.LogError('  pasbuild publish --archive-url <url-to-archive>');
    Result := 1;
    Exit;
  end;

  if FArchiveUrl = '' then
  begin
    // Dry-run placeholder: nothing to download
    Sha256 := SHA256File(ArchivePath);
    ArchiveSize := GetFileByteSize(ArchivePath);
  end
  else if not ResolveOriginHash(ArchivePath, Sha256, ArchiveSize) then
  begin
    Result := 1;
    Exit;
  end;
  TUtils.LogInfo('SHA-256: ' + Sha256);

  try
    RegistryUrl := GetRegistryUrlForPublish();
  except
    on E: EPublishError do
    begin
      TUtils.LogError(E.Message);
      Result := 1;
      Exit;
    end;
  end;

  // Merge with the registry's existing version history so publishing a
  // new release never removes earlier versions from package.xml
  ExistingVersions := FetchExistingVersions(RegistryUrl);
  try
    // Registry versions are immutable once merged: consumers may already
    // have verified and cached the archive under this version
    if IsVersionPublished(ExistingVersions, Config.Version) then
    begin
      if FDryRun then
        TUtils.LogWarning(Config.Name + ' ' + Config.Version +
          ' is already published in the registry; a real publish would be ' +
          'refused.')
      else
      begin
        TUtils.LogError(Config.Name + ' ' + Config.Version +
          ' is already published in the registry. Published versions ' +
          'cannot be changed; release a new version instead.');
        Result := 1;
        Exit;
      end;
    end;

    try
      if Length(Config.Compilers) = 0 then
        TUtils.LogWarning(Config.Name + ' declares no <compilers> in project.xml, ' +
          'so the release is published for ' + TUtils.DetectCompilerName() + ' ' +
          TUtils.DetectCompilerVersion() + ' or later only.  Declare the ' +
          'compilers it supports (and their oldest versions) to publish them.');
      VersionManifest := GenerateVersionManifest(Config, EffectiveUrl, Sha256,
        ArchiveSize, FModuleRegistry);
    except
      on E: EPublishError do
      begin
        TUtils.LogError(E.Message);
        Result := 1;
        Exit;
      end;
    end;
    PackageManifest := GeneratePackageManifest(Config, ExistingVersions);
  finally
    ExistingVersions.Free();
  end;

  ManifestPath := GetRegistryManifestPath(Config.Name, Config.Version);
  PackagePath := 'packages/' + TRegistryManager.GetNamePrefix(Config.Name) +
    '/' + Config.Name + '/package.xml';

  TUtils.LogInfo('');
  TUtils.LogInfo('Generated version manifest (' + ManifestPath + '):');
  TUtils.LogInfo('');
  WriteLn(VersionManifest);

  TUtils.LogInfo('Generated package manifest (' + PackagePath + '):');
  TUtils.LogInfo('');
  WriteLn(PackageManifest);

  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory) +
    DirectorySeparator + 'publish';

  VersionFilePath := WriteManifestFile(OutputDir, ManifestPath,
    VersionManifest);
  PackageFilePath := WriteManifestFile(OutputDir, PackagePath,
    PackageManifest);

  TUtils.LogInfo('Manifest files written to: ' + OutputDir);
  TUtils.LogInfo('  ' + VersionFilePath);
  TUtils.LogInfo('  ' + PackageFilePath);

  if FDryRun then
  begin
    TUtils.LogInfo('');
    TUtils.LogInfo('Dry-run complete. Manifest files generated but not submitted.');
    TUtils.LogInfo('To submit, copy the manifest files to your registry repository');
    TUtils.LogInfo('and open a pull request.');
    Exit;
  end;

  Forge := TForgeDetector.DetectForge(RegistryUrl);
  Token := TForgeDetector.LookupToken(Forge);
  BranchName := TForgeDetector.GetPublishBranchName(Config.Name,
    Config.Version);

  if (Forge = ftGitHub) and (Token <> '') then
  begin
    TForgeDetector.ParseGitHubRepo(RegistryUrl, Owner, Repo);
    if (Owner = '') or (Repo = '') then
    begin
      TUtils.LogError('Cannot parse owner/repo from registry URL: ' +
        RegistryUrl);
      Result := 1;
      Exit;
    end;

    TUtils.LogInfo('');
    TUtils.LogInfo('Submitting to GitHub registry: ' + Owner + '/' + Repo);

    GitHub := TGitHubForge.Create(Token, Owner, Repo);
    try
      if not GitHub.ForkRepository() then
      begin
        TUtils.LogError('Could not fork the registry repository.');
        Result := 1;
        Exit;
      end;

      // A re-run must not push more commits onto a pending submission
      PrUrl := GitHub.FindOpenPullRequest(BranchName);
      if PrUrl <> '' then
      begin
        TUtils.LogError('A pull request for ' + Config.Name + ' ' +
          Config.Version + ' is already open: ' + PrUrl);
        TUtils.LogError('Merge or close it before publishing this version again.');
        Result := 1;
        Exit;
      end;

      TUtils.LogInfo('  Creating branch: ' + BranchName);
      if not GitHub.CreateBranch(BranchName) then
      begin
        Result := 1;
        Exit;
      end;

      TUtils.LogInfo('  Uploading version manifest...');
      if not GitHub.CreateOrUpdateFile(BranchName, ManifestPath,
        VersionManifest,
        'publish: ' + Config.Name + ' ' + Config.Version) then
      begin
        Result := 1;
        Exit;
      end;

      TUtils.LogInfo('  Uploading package manifest...');
      if not GitHub.CreateOrUpdateFile(BranchName, PackagePath,
        PackageManifest,
        'publish: update package.xml for ' + Config.Name) then
      begin
        Result := 1;
        Exit;
      end;

      TUtils.LogInfo('  Creating pull request...');
      PrUrl := GitHub.CreatePullRequest(BranchName,
        'publish: ' + Config.Name + ' ' + Config.Version,
        'Add ' + Config.Name + ' version ' + Config.Version +
        ' to the registry.' + LineEnding + LineEnding +
        'Generated by `pasbuild publish`.');

      if PrUrl <> '' then
      begin
        TUtils.LogInfo('');
        TUtils.LogInfo('Pull request created: ' + PrUrl);
      end
      else
      begin
        TUtils.LogError('Could not create the pull request. The manifest ' +
          'files are on branch "' + BranchName + '" of your fork; you can ' +
          'open the pull request manually.');
        Result := 1;
        Exit;
      end;
    finally
      GitHub.Free();
    end;
  end
  else
  begin
    TUtils.LogInfo('');
    if (Forge <> ftUnknown) and (Token = '') then
    begin
      TUtils.LogInfo('No authentication token found.');
      TUtils.LogInfo('Set ' + TForgeDetector.GetTokenEnvVar(Forge) +
        ' to enable automated submission.');
      TUtils.LogInfo('');
    end;
    TUtils.LogInfo('Manifest files generated. To submit to the registry:');
    TUtils.LogInfo('  1. Fork the registry repository');
    TUtils.LogInfo('  2. Copy the files from ' + OutputDir + ' to the fork');
    TUtils.LogInfo('  3. Create branch: ' + BranchName);
    TUtils.LogInfo('  4. Commit and open a pull request');
  end;
end;

end.
