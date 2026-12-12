{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Types;

interface

uses
  Classes, SysUtils, Generics.Collections;

type
  { Project type enumeration }
  TProjectType = (ptApplication, ptLibrary, ptPom);

  { Forward declarations }
  TProfile = class;
  TBuildConfig = class;
  TTestConfig = class;
  TResourcesConfig = class;
  TSourcePackageConfig = class;
  TProjectConfig = class;
  TConditionalPath = class;
  TDependencyInfo = class;
  TModuleInfo = class;
  TModuleRegistry = class;

  { A compiler a project can be built with: its name (lower case, as
    TCompilerBackend.Name gives it lower-cased: 'fpc', 'blaise') and the
    oldest version that builds it ('' for any).  Declared in project.xml
    (<compilers>) and published in a registry release manifest. }
  TCompilerRequirement = record
    Name: string;
    MinimumVersion: string;
  end;
  TCompilerRequirementArray = array of TCompilerRequirement;

  { TConditionalPath - Represents a path with an optional condition }
  TConditionalPath = class
  private
    FPath: string;
    FCondition: string;
  public
    constructor Create(const APath: string; const ACondition: string = '');

    property Path: string read FPath write FPath;
    property Condition: string read FCondition write FCondition;
  end;

  { TConditionalPathList - Strongly-typed collection of conditional paths }
  TConditionalPathList = class(TList<TConditionalPath>)
  end;

  { TProfile - Represents a build profile with defines and compiler options }
  TProfile = class
  private
    FId: string;
    FDefines: TStringList;
    FCompilerOptions: TStringList;
  public
    constructor Create;

    property Id: string read FId write FId;
    property Defines: TStringList read FDefines;
    property CompilerOptions: TStringList read FCompilerOptions;
  end;

  { TProfileList - Strongly-typed collection of build profiles using generics }
  TProfileList = class(TList<TProfile>)
  public
    function FindById(const AId: string): TProfile;
  end;

  { TBuildConfig - Build configuration section }
  TBuildConfig = class
  private
    FProjectType: TProjectType;
    FMainSource: string;
    FOutputDirectory: string;
    FExecutableName: string;
    FDefines: TStringList;
    FCompilerOptions: TStringList;
    FUnitPaths: TConditionalPathList;
    FIncludePaths: TConditionalPathList;
    FManualUnitPaths: Boolean;
    FSourceDirectory: string;           // Source directory (default: src/main/pascal)
    FResolvedModulePaths: TStringList;  // Artifact paths from module dependencies
    FResolvedModuleSourcePaths: TStringList;  // Source directories of module dependencies
    FBootstrapExclude: TStringList;     // Unit names excluded from bootstrap uses clause
    FThreads: string;                   // Aggregator only: modules built at once (N or xC; '' = serial)
  public
    constructor Create;

    property ProjectType: TProjectType read FProjectType write FProjectType;
    property MainSource: string read FMainSource write FMainSource;
    property OutputDirectory: string read FOutputDirectory write FOutputDirectory;
    property ExecutableName: string read FExecutableName write FExecutableName;
    property Defines: TStringList read FDefines;
    property CompilerOptions: TStringList read FCompilerOptions;
    property UnitPaths: TConditionalPathList read FUnitPaths;
    property IncludePaths: TConditionalPathList read FIncludePaths;
    property ManualUnitPaths: Boolean read FManualUnitPaths write FManualUnitPaths;
    property SourceDirectory: string read FSourceDirectory write FSourceDirectory;
    property ResolvedModulePaths: TStringList read FResolvedModulePaths;
    { Used by backends that compile dependencies from source (Blaise) }
    property ResolvedModuleSourcePaths: TStringList read FResolvedModuleSourcePaths;
    property BootstrapExclude: TStringList read FBootstrapExclude;
    { Aggregator only: how many modules the reactor builds at once, as
      -T takes it (N, or xC for x times the CPU cores); '' = one at a time }
    property Threads: string read FThreads write FThreads;
  end;

  { TTestConfig - Test configuration section }
  TTestConfig = class
  private
    FTestSource: string;
    FSourceDirectory: string;
    FFrameworkOptions: TStringList;
  public
    constructor Create;

    property TestSource: string read FTestSource write FTestSource;
    property SourceDirectory: string read FSourceDirectory write FSourceDirectory;
    property FrameworkOptions: TStringList read FFrameworkOptions;
  end;

  { TResourcesConfig - Resources configuration section }
  TResourcesConfig = class
  private
    FDirectory: string;
    FFiltering: Boolean;
  public
    constructor Create;

    property Directory: string read FDirectory write FDirectory;
    property Filtering: Boolean read FFiltering write FFiltering;
  end;

  { TSourcePackageConfig - Source package configuration section }
  TSourcePackageConfig = class
  private
    FIncludeDirs: TStringList;
  public
    constructor Create;

    property IncludeDirs: TStringList read FIncludeDirs;
  end;

  { TRepositoryInfo - Remote registry configuration entry }
  TRepositoryInfo = class
  private
    FId: string;
    FUrl: string;
  public
    constructor Create(const AId, AUrl: string);

    property Id: string read FId write FId;
    property Url: string read FUrl write FUrl;
  end;

  { List of repository configurations }
  TRepositoryList = class(TList<TRepositoryInfo>)
  end;

  { TDependencyInfo - External dependency declaration }
  TDependencyInfo = class
  private
    FName: string;
    FVersion: string;
  public
    constructor Create(const AName, AVersion: string);

    property Name: string read FName write FName;
    property Version: string read FVersion write FVersion;
  end;

  { List of dependency declarations }
  TDependencyList = class(TList<TDependencyInfo>)
  end;

  { TProjectConfig - Complete project configuration }
  TProjectConfig = class
  private
    FName: string;
    FVersion: string;
    FAuthor: string;
    FLicense: string;
    FAuthorDeclared: Boolean;
    FLicenseDeclared: Boolean;
    FProjectUrl: string;
    FRepoUrl: string;
    FBuildConfig: TBuildConfig;
    FTestConfig: TTestConfig;
    FResourcesConfig: TResourcesConfig;
    FTestResourcesConfig: TResourcesConfig;
    FSourcePackageConfig: TSourcePackageConfig;
    FProfiles: TProfileList;
    FModules: TStringList;                   // Child modules (for aggregator)
    FInactiveModules: TStringList;           // Modules with activeByDefault="false"
    FModuleDependencies: TStringList;        // Module dependencies (for library/app)
    FDependencies: TDependencyList;          // External dependencies (from local repository)
    FDescription: string;
    FKeywords: TStringList;
    FRepositories: TRepositoryList;
    FCompilers: TCompilerRequirementArray;
    procedure SetAuthor(const AValue: string);
    procedure SetLicense(const AValue: string);
  public
    constructor Create;

    property Name: string read FName write FName;
    property Version: string read FVersion write FVersion;
    { 'Unknown' and 'Proprietary' until set; setting one (from
      project.xml, by inheritance from an aggregator, or in code) marks it
      declared, which publishing requires. }
    property Author: string read FAuthor write SetAuthor;
    property License: string read FLicense write SetLicense;
    property AuthorDeclared: Boolean read FAuthorDeclared;
    property LicenseDeclared: Boolean read FLicenseDeclared;
    property Description: string read FDescription write FDescription;
    property ProjectUrl: string read FProjectUrl write FProjectUrl;
    property RepoUrl: string read FRepoUrl write FRepoUrl;
    property BuildConfig: TBuildConfig read FBuildConfig;
    property TestConfig: TTestConfig read FTestConfig;
    property ResourcesConfig: TResourcesConfig read FResourcesConfig;
    property TestResourcesConfig: TResourcesConfig read FTestResourcesConfig;
    property SourcePackageConfig: TSourcePackageConfig read FSourcePackageConfig;
    property Profiles: TProfileList read FProfiles;
    property Modules: TStringList read FModules;                           // Child modules list
    property InactiveModules: TStringList read FInactiveModules;          // Modules with activeByDefault="false"
    property ModuleDependencies: TStringList read FModuleDependencies;    // Module dependencies
    property Dependencies: TDependencyList read FDependencies;            // External dependencies
    property Keywords: TStringList read FKeywords;
    property Repositories: TRepositoryList read FRepositories;
    { The compilers that can build the project (<compilers>); empty when
      it does not say, which means any. }
    property Compilers: TCompilerRequirementArray read FCompilers write FCompilers;
  end;

  { TModuleInfo - Module metadata for build ordering }
  TModuleInfo = class
  private
    FName: string;
    FPath: string;
    FConfig: TProjectConfig;
    FDependencies: TStringList;
    FUnitsDirectory: string;
  public
    constructor Create;

    property Name: string read FName write FName;
    property Path: string read FPath write FPath;
    property Config: TProjectConfig read FConfig write FConfig;
    property Dependencies: TStringList read FDependencies;
    property UnitsDirectory: string read FUnitsDirectory write FUnitsDirectory;
  end;

  { TModuleRegistry - Registry for module resolution and lookup }
  TModuleRegistry = class
  private
    FModules: TList<TModuleInfo>;
    FModulesByName: TStringList;
    procedure ResolveArtifactsRecursive(AModule: TModuleInfo; AOriginalModule: TModuleInfo; VisitedModules: TStringList);
  public
    constructor Create;

    procedure RegisterModule(AModule: TModuleInfo);
    function FindModuleByName(const AName: string): TModuleInfo;
    function FindModuleByPath(const APath: string): TModuleInfo;
    function FindModuleByDirName(const ADirName: string): TModuleInfo;
    function GetBuildOrder(): TList<TModuleInfo>;
    procedure FilterBuildOrder(ABuildOrder: TList<TModuleInfo>; const ASelectedModule: string);
    procedure ResolveArtifacts(AModule: TModuleInfo);

    property Modules: TList<TModuleInfo> read FModules;
  end;

implementation

uses
  StrUtils;

{ TConditionalPath }

constructor TConditionalPath.Create(const APath: string; const ACondition: string = '');
begin
  inherited Create();
  FPath := APath;
  FCondition := ACondition;
end;

{ TProfile }

constructor TProfile.Create;
begin
  inherited Create();
  FDefines := TStringList.Create();
  FDefines.Duplicates := dupIgnore;
  FDefines.Sorted := True;

  FCompilerOptions := TStringList.Create();
  FCompilerOptions.Duplicates := dupIgnore;
end;


{ TProfileList }

function TProfileList.FindById(const AId: string): TProfile;
var
  Profile: TProfile;
begin
  Result := nil;
  for Profile in Self do
  begin
    if Profile.Id = AId then
    begin
      Result := Profile;
      Exit;
    end;
  end;
end;

{ TBuildConfig }

constructor TBuildConfig.Create;
begin
  inherited Create();
  FDefines := TStringList.Create();
  FDefines.Duplicates := dupIgnore;
  FDefines.Sorted := True;

  FCompilerOptions := TStringList.Create();
  FCompilerOptions.Duplicates := dupIgnore;

  FUnitPaths := TConditionalPathList.Create();

  FIncludePaths := TConditionalPathList.Create();

  FResolvedModulePaths := TStringList.Create();
  FResolvedModulePaths.Duplicates := dupIgnore;
  FResolvedModuleSourcePaths := TStringList.Create();
  FResolvedModuleSourcePaths.Duplicates := dupIgnore;

  FBootstrapExclude := TStringList.Create();
  FBootstrapExclude.CaseSensitive := False;
  FBootstrapExclude.Duplicates := dupIgnore;
  FBootstrapExclude.Sorted := True;

  // Set defaults
  FProjectType := ptApplication;  // Application by default
  FOutputDirectory := 'target';
  FSourceDirectory := 'src/main/pascal';  // Standard layout by default
  FManualUnitPaths := False;  // Auto-scan by default
end;


{ TTestConfig }

constructor TTestConfig.Create;
begin
  inherited Create();
  FFrameworkOptions := TStringList.Create();
  FFrameworkOptions.Duplicates := dupIgnore;

  // Set defaults
  FTestSource := 'TestRunner.pas';  // Common default name
  FSourceDirectory := 'src/test/pascal';  // Standard layout by default
end;


{ TResourcesConfig }

constructor TResourcesConfig.Create;
begin
  inherited Create();
  FDirectory := 'src/main/resources';  // Default
  FFiltering := False;  // Default: no filtering
end;

{ TSourcePackageConfig }

constructor TSourcePackageConfig.Create;
begin
  inherited Create();
  FIncludeDirs := TStringList.Create();
  FIncludeDirs.Duplicates := dupIgnore;
end;


{ TProjectConfig }

procedure TProjectConfig.SetAuthor(const AValue: string);
begin
  FAuthor := AValue;
  FAuthorDeclared := True;
end;

procedure TProjectConfig.SetLicense(const AValue: string);
begin
  FLicense := AValue;
  FLicenseDeclared := True;
end;

constructor TProjectConfig.Create;
begin
  inherited Create();
  FBuildConfig := TBuildConfig.Create();
  FTestConfig := TTestConfig.Create();
  FResourcesConfig := TResourcesConfig.Create();
  FTestResourcesConfig := TResourcesConfig.Create();
  FTestResourcesConfig.Directory := 'src/test/resources';  // Override default for test resources
  FSourcePackageConfig := TSourcePackageConfig.Create();
  FProfiles := TProfileList.Create();

  // Multi-module support
  FModules := TStringList.Create();
  FModules.Duplicates := dupIgnore;

  FInactiveModules := TStringList.Create();
  FInactiveModules.Duplicates := dupIgnore;

  FModuleDependencies := TStringList.Create();
  FModuleDependencies.Duplicates := dupIgnore;

  FDependencies := TDependencyList.Create();

  FKeywords := TStringList.Create();
  FKeywords.Duplicates := dupIgnore;
  FKeywords.Sorted := True;

  FRepositories := TRepositoryList.Create();

  // Set defaults
  FAuthor := 'Unknown';
  FLicense := 'Proprietary';
  FDescription := '';
end;


{ TRepositoryInfo }

constructor TRepositoryInfo.Create(const AId, AUrl: string);
begin
  inherited Create();
  FId := AId;
  FUrl := AUrl;
end;

{ TDependencyInfo }

constructor TDependencyInfo.Create(const AName, AVersion: string);
begin
  inherited Create();
  FName := AName;
  FVersion := AVersion;
end;

{ TModuleInfo implementation }

constructor TModuleInfo.Create;
begin
  inherited Create();
  FDependencies := TStringList.Create();
  FDependencies.Duplicates := dupIgnore;
  FConfig := nil;
end;


{ TModuleRegistry implementation }

constructor TModuleRegistry.Create;
begin
  inherited Create();
  FModules := TList<TModuleInfo>.Create();
  FModulesByName := TStringList.Create();
  FModulesByName.Duplicates := dupError;  { Raise error on duplicate }
end;


procedure TModuleRegistry.RegisterModule(AModule: TModuleInfo);
begin
  if not Assigned(AModule) then
    raise Exception.Create('Cannot register nil module');

  if FModulesByName.IndexOf(AModule.Name) >= 0 then
    raise Exception.CreateFmt('Duplicate module name: %s', [AModule.Name]);

  FModules.Add(AModule);
  FModulesByName.AddObject(AModule.Name, AModule);
end;

function TModuleRegistry.FindModuleByName(const AName: string): TModuleInfo;
var
  Index: Int;
begin
  Index := FModulesByName.IndexOf(AName);
  if Index >= 0 then
    Result := TModuleInfo(FModulesByName.Objects[Index])
  else
    Result := nil;
end;

function TModuleRegistry.FindModuleByPath(const APath: string): TModuleInfo;
var
  I: Int;
begin
  Result := nil;
  for I := 0 to FModules.Count - 1 do
  begin
    if SameFileName(FModules[I].Path, APath) then
    begin
      Result := FModules[I];
      Exit;
    end;
  end;
end;

function TModuleRegistry.FindModuleByDirName(const ADirName: string): TModuleInfo;
var
  I: Int;
  Module: TModuleInfo;
  ModuleDir: string;
begin
  Result := nil;
  for I := 0 to FModules.Count - 1 do
  begin
    Module := FModules[I];
    ModuleDir := ExtractFileName(ExcludeTrailingPathDelimiter(Module.Path));
    if SameText(ModuleDir, ADirName) then
    begin
      Result := Module;
      Exit;
    end;
  end;
end;

function TModuleRegistry.GetBuildOrder(): TList<TModuleInfo>;
var
  Visited, RecStack: TStringList;
  Order: TList<TModuleInfo>;

  procedure Visit(const ModuleName: string);
  var
    Module: TModuleInfo;
    I: Int;
    DepName: string;
    DepModule: TModuleInfo;
    StackIndex: Int;
  begin
    Module := FindModuleByName(ModuleName);
    if Module = nil then
      raise Exception.CreateFmt('Module not found: %s', [ModuleName]);

    { Check if already visited }
    if Visited.IndexOf(ModuleName) >= 0 then
      Exit;

    { Check for cycle (module in recursion stack) }
    if RecStack.IndexOf(ModuleName) >= 0 then
      raise Exception.CreateFmt('Cyclic dependency detected: %s', [ModuleName]);

    RecStack.Add(ModuleName);

    { Visit all dependencies first (depth-first) }
    for I := 0 to Module.Dependencies.Count - 1 do
    begin
      DepName := Module.Dependencies[I];
      DepModule := FindModuleByName(DepName);
      if DepModule = nil then
        raise Exception.CreateFmt('Dependency not found: %s (required by %s)', [DepName, ModuleName]);
      Visit(DepName);
    end;

    StackIndex := RecStack.IndexOf(ModuleName);
    if StackIndex >= 0 then
      RecStack.Delete(StackIndex);

    { Mark as visited and add to build order }
    Visited.Add(ModuleName);
    Order.Add(Module);
  end;

var
  I: Int;
begin
  Order := TList<TModuleInfo>.Create();
  Visited := TStringList.Create();
  Visited.Duplicates := dupIgnore;
  RecStack := TStringList.Create();
  RecStack.Duplicates := dupIgnore;

  { Visit all modules to build topological order }
  for I := 0 to FModules.Count - 1 do
    if Visited.IndexOf(FModules[I].Name) < 0 then
      Visit(FModules[I].Name);
  Result := Order;
end;

{ APath with '/' for every separator: Windows accepts '/' and '\' alike,
  elsewhere '\' is an ordinary character and is left alone. }
function WithForwardSlashes(const APath: string): string;
begin
  {$IFDEF WINDOWS}
  Result := ReplaceAll(APath, '\', '/');
  {$ELSE}
  Result := APath;
  {$ENDIF}
end;

{ Whether APath lies inside ADir (not ADir itself), whichever separators
  either is written with. }
function IsUnderDirectory(const APath, ADir: string): Boolean;
begin
  Result := StartsStr(WithForwardSlashes(ExcludeTrailingPathDelimiter(ADir)) + '/',
    WithForwardSlashes(APath));
end;

procedure TModuleRegistry.FilterBuildOrder(ABuildOrder: TList<TModuleInfo>; const ASelectedModule: string);

  procedure CollectTransitiveDeps(const AModuleName: string; ANeeded: TStringList);
  var
    Module: TModuleInfo;
    I: Int;
  begin
    if ANeeded.IndexOf(AModuleName) >= 0 then
      Exit;
    ANeeded.Add(AModuleName);

    Module := FindModuleByName(AModuleName);
    if Module = nil then
      Exit;

    for I := 0 to Module.Dependencies.Count - 1 do
      CollectTransitiveDeps(Module.Dependencies[I], ANeeded);
  end;

var
  SelectedModuleInfo: TModuleInfo;
  ResolvedName: string;
  Needed: TStringList;
  FilteredOrder: TList<TModuleInfo>;
  Module: TModuleInfo;
  I: Int;
begin
  SelectedModuleInfo := FindModuleByName(ASelectedModule);
  if SelectedModuleInfo = nil then
    SelectedModuleInfo := FindModuleByDirName(ASelectedModule);
  if SelectedModuleInfo = nil then
  begin
    ABuildOrder.Clear();
    Exit;
  end;

  ResolvedName := SelectedModuleInfo.Name;

  Needed := TStringList.Create();
  Needed.Duplicates := dupIgnore;
  Needed.Sorted := True;

  { If selected module is an aggregator (POM), expand to its child modules (Maven 4 behaviour) }
  if (SelectedModuleInfo.Config <> nil) and
     (SelectedModuleInfo.Config.BuildConfig.ProjectType = ptPom) then
  begin
    { Add the aggregator itself (will be skipped at build time, but shown in summary) }
    Needed.Add(ResolvedName);

    { Find all modules whose path is under this aggregator's path }
    for I := 0 to FModules.Count - 1 do
    begin
      Module := FModules[I];
      if IsUnderDirectory(Module.Path, SelectedModuleInfo.Path) then
        CollectTransitiveDeps(Module.Name, Needed);
    end;
  end
  else
    { Non-aggregator: just collect the module and its transitive dependencies }
    CollectTransitiveDeps(ResolvedName, Needed);

  { Filter build order to only include needed modules, preserving topological order }
  FilteredOrder := TList<TModuleInfo>.Create();
  for I := 0 to ABuildOrder.Count - 1 do
  begin
    Module := ABuildOrder[I];
    if Needed.IndexOf(Module.Name) >= 0 then
      FilteredOrder.Add(Module);
  end;

  ABuildOrder.Clear();
  for I := 0 to FilteredOrder.Count - 1 do
    ABuildOrder.Add(FilteredOrder[I]);
end;

procedure TModuleRegistry.ResolveArtifacts(AModule: TModuleInfo);
begin
  { Track visited modules to avoid infinite loops in case of cycles }
  ResolveArtifactsRecursive(AModule, AModule, TStringList.Create());
end;

procedure TModuleRegistry.ResolveArtifactsRecursive(AModule: TModuleInfo; AOriginalModule: TModuleInfo; VisitedModules: TStringList);
var
  I: Int;
  DepName: string;
  DepModule: TModuleInfo;
  UnitsPath, SourcePath: string;
begin
  { Iterate through module's dependencies and add their units and source
    directories (including transitive) }
  for I := 0 to AModule.Dependencies.Count - 1 do
  begin
    DepName := AModule.Dependencies[I];

    { Skip if already visited (prevents infinite recursion) }
    if VisitedModules.IndexOf(DepName) >= 0 then
      Continue;

    VisitedModules.Add(DepName);

    DepModule := FindModuleByName(DepName);

    if DepModule = nil then
      raise Exception.CreateFmt('Module "%s" referenced by "%s" not found',
        [DepName, AModule.Name]);

    { Only library and application modules produce artifacts }
    if DepModule.Config <> nil then
    begin
      if DepModule.Config.BuildConfig.ProjectType in [ptLibrary, ptApplication] then
      begin
        UnitsPath := DepModule.UnitsDirectory;
        { Add to the original module's resolved paths, not the current dependency's paths }
        SourcePath := IncludeTrailingPathDelimiter(DepModule.Path) +
          DepModule.Config.BuildConfig.SourceDirectory;
        if AOriginalModule.Config <> nil then
        begin
          AOriginalModule.Config.BuildConfig.ResolvedModulePaths.Add(UnitsPath);
          AOriginalModule.Config.BuildConfig.ResolvedModuleSourcePaths.Add(SourcePath);
        end;
      end
      else if DepModule.Config.BuildConfig.ProjectType = ptPom then
        raise Exception.CreateFmt(
          'Module "%s" cannot depend on aggregator "%s" (packaging=pom)',
          [AModule.Name, DepName]);
    end;

    { Recursively resolve transitive dependencies }
    ResolveArtifactsRecursive(DepModule, AOriginalModule, VisitedModules);
  end;
end;

end.
