{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Dependencies;

interface

uses
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Repository,
  PasBuild.Settings,
  PasBuild.Remote.Registry,
  PasBuild.Remote.Manifest;

type
  { Exception raised when dependency resolution fails }
  EDependencyError = class(Exception);

  { Resolves external dependencies from the local repository, with remote fallback }
  TDependencyResolver = class
  private
    static var GOfflineMode: Boolean;
    static var GForceFetch: Boolean;
  private
    FVerbose: Boolean;
    FOfflineMode: Boolean;
    FForceFetch: Boolean;
    FOwnsSettings: Boolean;
    FVisited: TStringList;
    FRepository: TLocalRepository;
    FSettings: TSettings;
    FProjectRepositories: TRepositoryList;
    { Where an artifact's installed source tree goes (the configuration's
      ResolvedModuleSourcePaths); set for the duration of ResolveDependencies. }
    FSourcePaths: TStringList;
    procedure AddSourcePaths(const AName, AVersion, ATargetId: string);
    procedure ResolveOne(const AName, AVersion, ATargetId: string;
      AResolvedPaths: TStringList);
    function TryRemoteResolve(const AName, AVersion, ATargetId: string;
      AResolvedPaths: TStringList): Boolean;
    function FetchManifestFromRegistries(const AName, AVersion: string): TReleaseManifest;
  public
    constructor Create;
    destructor Destroy; override;

    { Set once at startup from parsed CLI arguments; every resolver created
      via CreateConfigured picks these up }
    static procedure ConfigureGlobal(AOfflineMode, AForceFetch: Boolean);

    { Create a resolver wired with the global CLI flags, user settings.xml
      and the project's <repositories>. The resolver owns the loaded settings.
      AProjectRepositories is a borrowed reference (owned by TProjectConfig). }
    static function CreateConfigured(
      AProjectRepositories: TRepositoryList): TDependencyResolver; overload;
    static function CreateConfigured(AProjectRepositories: TRepositoryList;
      const ASettingsPath: string): TDependencyResolver; overload;

    { Raise EDependencyError unless the fetched manifest declares exactly
      the requested package name and version — a mismatch indicates a
      corrupt or hostile registry entry }
    static procedure VerifyManifestIdentity(AManifest: TReleaseManifest;
      const ARequestedName, ARequestedVersion: string);

    procedure ResolveDependencies(AConfig: TProjectConfig);

    property Verbose: Boolean read FVerbose write FVerbose;
    property OfflineMode: Boolean read FOfflineMode write FOfflineMode;
    property ForceFetch: Boolean read FForceFetch write FForceFetch;
    property Settings: TSettings read FSettings write FSettings;
    property ProjectRepositories: TRepositoryList read FProjectRepositories write FProjectRepositories;
  end;

implementation

uses
  PasBuild.Utils,
  PasBuild.Remote,
  PasBuild.Remote.Builder;

{ TDependencyResolver }

constructor TDependencyResolver.Create;
begin
  inherited Create();
  FVisited := TStringList.Create();
  FVisited.Sorted := True;
  FVisited.Duplicates := dupIgnore;
  FVerbose := False;
  FOfflineMode := False;
  FForceFetch := False;
  FOwnsSettings := False;
  FRepository := TLocalRepository.Create();
  FSettings := nil;
  FProjectRepositories := nil;
end;

destructor TDependencyResolver.Destroy;
begin
  if FOwnsSettings then
    FSettings.Free();
  FRepository.Free();
  FVisited.Free();
  inherited Destroy();
end;

static procedure TDependencyResolver.ConfigureGlobal(AOfflineMode,
  AForceFetch: Boolean);
begin
  GOfflineMode := AOfflineMode;
  GForceFetch := AForceFetch;
end;

static function TDependencyResolver.CreateConfigured(
  AProjectRepositories: TRepositoryList): TDependencyResolver;
begin
  Result := CreateConfigured(AProjectRepositories, TSettingsLoader.GetDefaultPath());
end;

static function TDependencyResolver.CreateConfigured(
  AProjectRepositories: TRepositoryList;
  const ASettingsPath: string): TDependencyResolver;
begin
  Result := TDependencyResolver.Create();
  try
    try
      Result.FSettings := TSettingsLoader.LoadSettings(ASettingsPath);
    except
      on E: Exception do
        raise EDependencyError.CreateFmt(
          'Failed to load settings file %s: %s', [ASettingsPath, E.Message]);
    end;
    Result.FOwnsSettings := True;
    Result.FProjectRepositories := AProjectRepositories;
    Result.FOfflineMode := GOfflineMode or Result.FSettings.OfflineMode;
    Result.FForceFetch := GForceFetch;
  except
    Result.Free();
    raise;
  end;
end;

function TDependencyResolver.FetchManifestFromRegistries(
  const AName, AVersion: string): TReleaseManifest;
var
  Manager: TRegistryManager;
  Repos: TRepositoryList;
  Client: TRemoteClient;
  ConnTimeout, ReadTimeout: Int;
  EnvUrl, ManifestUrl, XmlContent: string;
  I: Int;
begin
  Result := nil;
  EnvUrl := GetEnvironmentVariable('PASBUILD_REGISTRY_URL');

  Manager := TRegistryManager.Create(FProjectRepositories, FSettings, EnvUrl);
  try
    Repos := Manager.GetEffectiveRepositories();
    try
      if Assigned(FSettings) then
      begin
        ConnTimeout := FSettings.ConnectTimeout;
        ReadTimeout := FSettings.ReadTimeout;
      end
      else
      begin
        ConnTimeout := 30;
        ReadTimeout := 60;
      end;

      Client := TRemoteClient.Create(ConnTimeout, ReadTimeout);
      try
        for I := 0 to Repos.Count - 1 do
        begin
          ManifestUrl := TRegistryManager.BuildManifestUrl(
            Repos[I].Url, AName, AVersion);
          try
            if FVerbose then
              TUtils.LogInfo('  Checking registry "' + Repos[I].Id +
                '" for ' + AName + ':' + AVersion + '...');

            XmlContent := Client.FetchText(ManifestUrl);
            try
              Result := TManifestParser.ParseVersionManifestFromString(XmlContent);
            except
              // A manifest that fetched but failed validation is a corrupt
              // or hostile registry entry: fail hard rather than silently
              // trying the next registry
              on E: EManifestError do
                raise EDependencyError.CreateFmt(
                  'Registry "%s" returned an invalid manifest for "%s:%s": %s',
                  [Repos[I].Id, AName, AVersion, E.Message]);
            end;
            Exit;
          except
            on E: ENetworkError do
            begin
              // 404/410 means "this registry does not have the package";
              // anything else (transport failure, 5xx, auth) means the
              // registry could not be consulted at all - say so, or a
              // network outage masquerades as "package does not exist"
              if (E.StatusCode = 404) or (E.StatusCode = 410) then
              begin
                if FVerbose then
                  TUtils.LogInfo('  Not found in "' + Repos[I].Id + '": ' +
                    E.Message);
              end
              else
                TUtils.LogWarning('Registry "' + Repos[I].Id +
                  '" could not be consulted: ' + E.Message);
            end;
          end;
        end;
      finally
        Client.Free();
      end;
    finally
      Repos.Free();
    end;
  finally
    Manager.Free();
  end;
end;

static procedure TDependencyResolver.VerifyManifestIdentity(
  AManifest: TReleaseManifest;
  const ARequestedName, ARequestedVersion: string);
begin
  if (AManifest.Name <> ARequestedName) or
     (AManifest.Version <> ARequestedVersion) then
    raise EDependencyError.CreateFmt(
      'Registry manifest identity mismatch: requested "%s:%s" but the ' +
      'manifest declares "%s:%s". The registry entry is corrupt or has ' +
      'been tampered with.',
      [ARequestedName, ARequestedVersion, AManifest.Name, AManifest.Version]);
end;

function TDependencyResolver.TryRemoteResolve(const AName, AVersion,
  ATargetId: string; AResolvedPaths: TStringList): Boolean;
var
  Manifest: TReleaseManifest;
  Builder: TRemoteBuilder;
  CompilerName, CompilerVersion, MinVer, UnitsPath: string;
  CompilerList, ResolveStack, StackEntry: string;
  ConnTimeout, ReadTimeout, I: Int;
begin
  Result := False;

  // Cycle guard across pasbuild subprocesses: if an ancestor process is
  // already building this exact package, fetching it again would fork
  // subprocesses without bound
  StackEntry := AName + ':' + AVersion;
  ResolveStack := GetEnvironmentVariable('PASBUILD_RESOLVE_STACK');
  if TUtils.ResolveStackContains(ResolveStack, StackEntry) then
    raise EDependencyError.CreateFmt(
      'Dependency cycle detected across remote packages: %s -> %s. ' +
      'Break the cycle in the packages'' declared dependencies.',
      [ResolveStack, StackEntry]);

  Manifest := FetchManifestFromRegistries(AName, AVersion);
  if not Assigned(Manifest) then
    Exit;

  try
    VerifyManifestIdentity(Manifest, AName, AVersion);

    CompilerName := TUtils.DetectCompilerName();
    CompilerVersion := TUtils.DetectCompilerVersion();

    if not Manifest.IsCompatibleWith(CompilerName) then
    begin
      CompilerList := '';
      for I := 0 to High(Manifest.Compilers) do
      begin
        if CompilerList <> '' then
          CompilerList := CompilerList + ', ';
        CompilerList := CompilerList + Manifest.Compilers[I].Name;
      end;
      if CompilerList = '' then
        CompilerList := '(none declared)';
      raise EDependencyError.CreateFmt(
        'Package "%s:%s" is not compatible with compiler "%s". ' +
        'Compatible compilers: %s',
        [AName, AVersion, CompilerName, CompilerList]);
    end;

    MinVer := Manifest.MinVersionFor(CompilerName);
    if (MinVer <> '') and
       (TUtils.CompareVersions(CompilerVersion, MinVer) < 0) then
      raise EDependencyError.CreateFmt(
        'Package "%s:%s" requires %s >= %s, but found %s',
        [AName, AVersion, CompilerName, MinVer, CompilerVersion]);

    for I := 0 to Length(Manifest.Dependencies) - 1 do
      ResolveOne(
        Manifest.Dependencies[I].Name,
        Manifest.Dependencies[I].Version,
        ATargetId,
        AResolvedPaths
      );

    if Assigned(FSettings) then
    begin
      ConnTimeout := FSettings.ConnectTimeout;
      ReadTimeout := FSettings.ReadTimeout;
    end
    else
    begin
      ConnTimeout := 30;
      ReadTimeout := 60;
    end;

    TUtils.LogInfo('  Fetching remote dependency: ' + AName + ':' + AVersion);
    Builder := TRemoteBuilder.Create(ConnTimeout, ReadTimeout);
    try
      Builder.Verbose := FVerbose;
      Builder.BuildAndInstall(Manifest);
    finally
      Builder.Free();
    end;

    // The subprocess reported success, but it may have installed under a
    // different compiler target than this process expects; verify before
    // handing out a units path that does not exist
    if not FRepository.ArtifactExists(AName, AVersion, ATargetId) then
      raise EDependencyError.CreateFmt(
        'Remote dependency "%s:%s" was built and installed, but no artifact ' +
        'exists for target "%s". The dependency may have been installed ' +
        'under a different compiler target.',
        [AName, AVersion, ATargetId]);

    UnitsPath := FRepository.GetUnitsPath(AName, AVersion, ATargetId);
    if AResolvedPaths.IndexOf(UnitsPath) < 0 then
      AResolvedPaths.Add(UnitsPath);
    AddSourcePaths(AName, AVersion, ATargetId);
    Result := True;
  finally
    Manifest.Free();
  end;
end;

procedure TDependencyResolver.AddSourcePaths(const AName, AVersion, ATargetId: string);
var
  Root: string;
  SubDirs: TStringList;
  I: Int;
begin
  if FSourcePaths = nil then
    Exit;
  Root := FRepository.GetSourcesPath(AName, AVersion, ATargetId);
  if not DirectoryExists(Root) then
    Exit;
  if FSourcePaths.IndexOf(Root) < 0 then
    FSourcePaths.Add(Root);
  SubDirs := TUtils.ScanForUnitPaths(Root);
  try
    for I := 0 to SubDirs.Count - 1 do
      if FSourcePaths.IndexOf(SubDirs[I]) < 0 then
        FSourcePaths.Add(SubDirs[I]);
  finally
    SubDirs.Free();
  end;
end;

procedure TDependencyResolver.ResolveOne(const AName, AVersion, ATargetId: string;
  AResolvedPaths: TStringList);
var
  Key, UnitsPath: string;
  Metadata: TArtifactMetadata;
  I: Int;
  Targets: TStringList;
  LocalExists: Boolean;
begin
  Key := AName + ':' + AVersion;

  if FVisited.IndexOf(Key) >= 0 then
    Exit;
  FVisited.Add(Key);

  LocalExists := FRepository.ArtifactExists(AName, AVersion, ATargetId);

  if LocalExists and (not FForceFetch) then
  begin
    UnitsPath := FRepository.GetUnitsPath(AName, AVersion, ATargetId);
    if AResolvedPaths.IndexOf(UnitsPath) < 0 then
      AResolvedPaths.Add(UnitsPath);
    AddSourcePaths(AName, AVersion, ATargetId);

    if FVerbose then
      TUtils.LogInfo('  Resolved: ' + AName + ':' + AVersion + ' -> ' + UnitsPath);

    Metadata := FRepository.ReadMetadata(AName, AVersion, ATargetId);
    try
      for I := 0 to Length(Metadata.Dependencies) - 1 do
        ResolveOne(
          Metadata.Dependencies[I].Name,
          Metadata.Dependencies[I].Version,
          ATargetId,
          AResolvedPaths
        );
    finally
      Metadata.Free();
    end;
    Exit;
  end;

  if FOfflineMode then
  begin
    Targets := FRepository.GetAvailableTargets(AName, AVersion);
    try
      if Targets.Count > 0 then
        raise EDependencyError.CreateFmt(
          'Dependency "%s:%s" not found for target "%s". ' +
          'Available targets: %s. Recompile and install with matching compiler target.',
          [AName, AVersion, ATargetId, Targets.CommaText])
      else
        raise EDependencyError.CreateFmt(
          'Dependency "%s:%s" not found in local repository and remote ' +
          'fetching is disabled (--offline or offlineMode in settings.xml). ' +
          'Run "pasbuild install" in the dependency project first.',
          [AName, AVersion]);
    finally
      Targets.Free();
    end;
  end;

  if TryRemoteResolve(AName, AVersion, ATargetId, AResolvedPaths) then
    Exit;

  Targets := FRepository.GetAvailableTargets(AName, AVersion);
  try
    if Targets.Count > 0 then
      raise EDependencyError.CreateFmt(
        'Dependency "%s:%s" not found for target "%s". ' +
        'Available targets: %s. Recompile and install with matching compiler target.',
        [AName, AVersion, ATargetId, Targets.CommaText])
    else
      raise EDependencyError.CreateFmt(
        'Dependency "%s:%s" not found in local repository or any configured registry. ' +
        'Run "pasbuild install" in the dependency project first.',
        [AName, AVersion]);
  finally
    Targets.Free();
  end;
end;

procedure TDependencyResolver.ResolveDependencies(AConfig: TProjectConfig);
var
  TargetId: string;
  I: Int;
begin
  if AConfig.Dependencies.Count = 0 then
    Exit;

  if AConfig.Dependencies.Count = 1 then
    TUtils.LogInfo('Resolving 1 external dependency...')
  else
    TUtils.LogInfo('Resolving ' + IntToStr(AConfig.Dependencies.Count) +
                   ' external dependencies...');

  TargetId := TUtils.GetTargetQuadruplet();

  // Clear visited set for this resolution run
  FVisited.Clear();
  FSourcePaths := AConfig.BuildConfig.ResolvedModuleSourcePaths;
  try
    // Resolve each declared dependency
    for I := 0 to AConfig.Dependencies.Count - 1 do
    begin
      ResolveOne(
        AConfig.Dependencies[I].Name,
        AConfig.Dependencies[I].Version,
        TargetId,
        AConfig.BuildConfig.ResolvedModulePaths
      );
    end;
  finally
    FSourcePaths := nil;
  end;

  TUtils.LogInfo('Dependencies resolved successfully');
end;

end.
