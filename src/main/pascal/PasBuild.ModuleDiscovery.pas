{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.ModuleDiscovery;

interface

uses
  PasBuild.Utils,
  StrUtils,
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Config;

type
  { Module discovery and resolution }
  TModuleDiscoverer = class
  private
    static function ResolvePath(const ABaseDir, ARelativePath: string): string;
    static function IsPathWithinTree(const APath, ATreeRoot: string): Boolean;
    static procedure InheritProfiles(const AParentConfig, AChildConfig: TProjectConfig);
    static procedure DiscoverModulesRecursive(
      const AAggregatorConfig: TProjectConfig;
      const AAggregatorDir: string;
      const ARootDir: string;
      const AInheritedVersion: string;
      ARegistry: TModuleRegistry;
      AVisitedAggregators: TStringList;
      AForceAll: Boolean
    );
  public
    static function DiscoverModules(const AAggregatorPath: string;
    AForceAll: Boolean = False): TModuleRegistry;
  end;

implementation

{ TModuleDiscoverer }

static function TModuleDiscoverer.ResolvePath(const ABaseDir, ARelativePath: string): string;
var
  NormalizedPath: string;
begin
  { Normalize path separators to platform-specific }
  NormalizedPath := ReplaceAll(ARelativePath, '/', DirectorySeparator);

  { Expand relative path from base directory }
  Result := ExpandFileName(IncludeTrailingPathDelimiter(ABaseDir) + NormalizedPath);

  { Ensure we have a normalized path }
  Result := ExpandFileName(Result);
end;

static function TModuleDiscoverer.IsPathWithinTree(const APath, ATreeRoot: string): Boolean;
var
  NormalizedPath, NormalizedRoot: string;
begin
  { Normalize both paths for comparison }
  NormalizedPath := ExpandFileName(APath);
  NormalizedRoot := IncludeTrailingPathDelimiter(ExpandFileName(ATreeRoot));

  { Check if path starts with root }
  Result := Pos(NormalizedRoot, NormalizedPath) = 0;
end;

static procedure TModuleDiscoverer.InheritProfiles(
  const AParentConfig, AChildConfig: TProjectConfig);
var
  I, J: Int;
  ParentProfile, ChildProfile: TProfile;
begin
  for I := 0 to AParentConfig.Profiles.Count - 1 do
  begin
    ParentProfile := AParentConfig.Profiles[I];
    { Only inherit if child does not already define a profile with this id }
    if AChildConfig.Profiles.FindById(ParentProfile.Id) = nil then
    begin
      ChildProfile := TProfile.Create();
      ChildProfile.Id := ParentProfile.Id;
      for J := 0 to ParentProfile.Defines.Count - 1 do
        ChildProfile.Defines.Add(ParentProfile.Defines[J]);
      for J := 0 to ParentProfile.CompilerOptions.Count - 1 do
        ChildProfile.CompilerOptions.Add(ParentProfile.CompilerOptions[J]);
      AChildConfig.Profiles.Add(ChildProfile);
    end;
  end;
end;

static procedure TModuleDiscoverer.DiscoverModulesRecursive(
  const AAggregatorConfig: TProjectConfig;
  const AAggregatorDir: string;
  const ARootDir: string;
  const AInheritedVersion: string;
  ARegistry: TModuleRegistry;
  AVisitedAggregators: TStringList;
  AForceAll: Boolean
);
var
  I: Int;
  ModulePath: string;
  AbsoluteModulePath: string;
  ModuleProjectXml: string;
  ModuleConfig: TProjectConfig;
  ModuleInfo: TModuleInfo;
begin
  for I := 0 to AAggregatorConfig.Modules.Count - 1 do
  begin
    ModulePath := AAggregatorConfig.Modules[I];

    // Skip inactive modules unless --all was requested
    if (not AForceAll) and
       (AAggregatorConfig.InactiveModules.IndexOf(ModulePath) >= 0) then
      Continue;

    AbsoluteModulePath := ResolvePath(AAggregatorDir, ModulePath);

    { Cycle detection: check early before loading the module }
    if AVisitedAggregators.IndexOf(ExcludeTrailingPathDelimiter(AbsoluteModulePath)) >= 0 then
      raise Exception.CreateFmt(
        'Circular aggregator reference detected: %s (from %s)',
        [ModulePath, AAggregatorDir]);

    { Validate path is within project tree (always check against root) }
    if not IsPathWithinTree(AbsoluteModulePath, ARootDir) then
      raise Exception.CreateFmt('Module path outside project tree: %s', [ModulePath]);

    { Check if project.xml exists }
    ModuleProjectXml := IncludeTrailingPathDelimiter(AbsoluteModulePath) + 'project.xml';
    if not FileExists(ModuleProjectXml) then
      raise Exception.CreateFmt('Module project.xml not found: %s', [ModuleProjectXml]);

    { Load module configuration (allow empty version for inheritance) }
    ModuleConfig := TConfigLoader.LoadProjectXML(ModuleProjectXml, True);

    { Version inheritance: if module has no version, inherit from parent aggregator }
    if ModuleConfig.Version = '' then
      ModuleConfig.Version := AInheritedVersion
    else if ModuleConfig.Version <> AInheritedVersion then
      raise Exception.CreateFmt(
        'Module "%s" version "%s" does not match aggregator version "%s". ' +
        'Remove <version> from module to inherit from aggregator, or set it to "%s".',
        [ModuleConfig.Name, ModuleConfig.Version, AInheritedVersion, AInheritedVersion]);

    { Metadata inheritance: a module that does not state its author,
      license or repository takes its aggregator's, as it does the
      version; published modules need them in their registry manifests }
    if (not ModuleConfig.AuthorDeclared) and AAggregatorConfig.AuthorDeclared then
      ModuleConfig.Author := AAggregatorConfig.Author;
    if (not ModuleConfig.LicenseDeclared) and AAggregatorConfig.LicenseDeclared then
      ModuleConfig.License := AAggregatorConfig.License;
    if ModuleConfig.RepoUrl = '' then
      ModuleConfig.RepoUrl := AAggregatorConfig.RepoUrl;

    { Profile inheritance: inherit parent profiles not already defined in child }
    InheritProfiles(AAggregatorConfig, ModuleConfig);

    { Compiler inheritance: a module that declares no <compilers> can be
      built by whatever its aggregator declares; one that declares its own
      keeps them (they are not merged) }
    if Length(ModuleConfig.Compilers) = 0 then
      ModuleConfig.Compilers := AAggregatorConfig.Compilers;

    { Create module info }
    ModuleInfo := TModuleInfo.Create();
    ModuleInfo.Name := ModuleConfig.Name;
    ModuleInfo.Path := AbsoluteModulePath;
    ModuleInfo.Config := ModuleConfig;  { Assign config (owned by ModuleInfo) }
    ModuleInfo.UnitsDirectory := IncludeTrailingPathDelimiter(AbsoluteModulePath) + 'target' + DirectorySeparator + 'units';

    { Register in registry }
    ARegistry.RegisterModule(ModuleInfo);

    { If this module is itself an aggregator, recurse into its children }
    if (ModuleConfig.BuildConfig.ProjectType = ptPom) and
       (ModuleConfig.Modules.Count > 0) then
    begin
      { Mark as visited and recurse }
      AVisitedAggregators.Add(ExcludeTrailingPathDelimiter(AbsoluteModulePath));
      DiscoverModulesRecursive(
        ModuleConfig,
        AbsoluteModulePath,
        ARootDir,
        ModuleConfig.Version,  { Pass resolved version down the chain }
        ARegistry,
        AVisitedAggregators,
        AForceAll
      );
    end;
  end;
end;

static function TModuleDiscoverer.DiscoverModules(const AAggregatorPath: string;
  AForceAll: Boolean = False): TModuleRegistry;
var
  AggregatorConfig: TProjectConfig;
  AggregatorDir: string;
  VisitedAggregators: TStringList;
  I, J: Int;
  ModuleInfo: TModuleInfo;
  DependencyPath: string;
  AbsoluteDependencyPath: string;
  DependencyModuleInfo: TModuleInfo;
begin
  Result := TModuleRegistry.Create();

  try
    { Load aggregator project.xml }
    AggregatorConfig := TConfigLoader.LoadProjectXML(AAggregatorPath);
    try
      { Validate it's an aggregator }
      if AggregatorConfig.BuildConfig.ProjectType <> ptPom then
        raise Exception.Create('Aggregator project must have packaging=pom');

      { Get aggregator directory }
      AggregatorDir := ExtractFilePath(AAggregatorPath);
      if AggregatorDir = '' then
        AggregatorDir := TUtils.CurrentDir();
      AggregatorDir := ExpandFileName(AggregatorDir);

      { Recursively discover all modules }
      VisitedAggregators := TStringList.Create();
      try
        VisitedAggregators.Add(ExcludeTrailingPathDelimiter(AggregatorDir));  { Seed with root aggregator path }
        DiscoverModulesRecursive(
          AggregatorConfig,
          AggregatorDir,
          AggregatorDir,
          AggregatorConfig.Version,
          Result,
          VisitedAggregators,
          AForceAll
        );
      finally
        VisitedAggregators.Free();
      end;

      { Second pass: Resolve dependencies across all discovered modules }
      for I := 0 to Result.Modules.Count - 1 do
      begin
        ModuleInfo := TModuleInfo(Result.Modules[I]);

        { Process module dependencies }
        for J := 0 to ModuleInfo.Config.ModuleDependencies.Count - 1 do
        begin
          DependencyPath := ModuleInfo.Config.ModuleDependencies[J];

          { Resolve relative to module's directory }
          AbsoluteDependencyPath := ResolvePath(ModuleInfo.Path, DependencyPath);

          { Validate path is within project tree }
          if not IsPathWithinTree(AbsoluteDependencyPath, AggregatorDir) then
            raise Exception.CreateFmt('Dependency path outside project tree: %s', [DependencyPath]);

          { Find module by path }
          DependencyModuleInfo := Result.FindModuleByPath(AbsoluteDependencyPath);
          if DependencyModuleInfo = nil then
            raise Exception.CreateFmt('Dependency module not found: %s (resolved to %s)', [DependencyPath, AbsoluteDependencyPath]);

          { Add dependency name to module's dependencies }
          if ModuleInfo.Dependencies.IndexOf(DependencyModuleInfo.Name) < 0 then
            ModuleInfo.Dependencies.Add(DependencyModuleInfo.Name);

          { Update ModuleDependencies with resolved module name (replaces
            raw relative path like "../opdf-lib" with the actual module name
            "opdf-lib") so that install metadata records clean names. }
          ModuleInfo.Config.ModuleDependencies.Strings[J] := DependencyModuleInfo.Name;
        end;
      end;

    finally
      AggregatorConfig.Free();
    end;

  except
    Result.Free();
    raise;
  end;
end;

end.
