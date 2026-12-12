{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Config;

interface

uses
  Classes, SysUtils, StrUtils, Xml.Types,
  PasBuild.Types;

type
  { Exception raised when project.xml is invalid }
  EProjectConfigError = class(Exception);

  { Configuration loader and validator }
  TConfigLoader = class
  private
    static function GetNodeText(AParent: TXMLElement; const ATagName: string; const ADefault: string = ''): string;
    static procedure ParseDefines(AParent: TXMLElement; ADefines: TStringList);
    static procedure ParseCompilerOptions(AParent: TXMLElement; AOptions: TStringList);
    static procedure ParseConditionalPaths(AParent: TXMLElement; const ATagName: string; APaths: TConditionalPathList);
    static procedure ParseBootstrapExclude(AParent: TXMLElement; AExclude: TStringList);
    static procedure ParseBuildSection(ABuildNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseTestSection(ATestNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseResourcesSection(AResourcesNode: TXMLElement; AResourcesConfig: TResourcesConfig);
    static procedure ParseSourcePackageSection(ASourcePackageNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseModules(AModulesNode: TXMLElement; AModuleList: TStringList;
      AInactiveModuleList: TStringList = nil);
    static procedure ParseDependencies(ADepsNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseCompilers(ACompilersNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseProfile(AProfileNode: TXMLElement; AProfile: TProfile);
    static procedure ParseProfiles(AProfilesNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ParseKeywords(AKeywordsNode: TXMLElement; AKeywords: TStringList);
    static procedure ParseRepositories(AReposNode: TXMLElement; AConfig: TProjectConfig);
    static procedure ValidatePackagingRules(AConfig: TProjectConfig);
  public
    static function LoadProjectXML(const AFilePath: string;
      AAllowEmptyVersion: Boolean = False): TProjectConfig;
    static function ValidateConfig(AConfig: TProjectConfig): Boolean;
    static function ValidateSemanticVersion(const AVersion: string): Boolean;
    static function FindProjectRoot(const AStartDir: string): string;
  end;

implementation

uses
  Generics.Collections, Xml.Reader, Text.Regex,
  PasBuild.Reactor.Parallel,
  PasBuild.Utils;

{ The trimmed text of AElement, '' for nil or whitespace only. }
function TextOf(AElement: TXMLElement): string;
begin
  if AElement = nil then
    Result := ''
  else
    Result := Trim(AElement.Text);
end;

{ The trimmed texts of AParent's <AListTag> children named AItemTag, in
  order, skipping empty ones. }
procedure AddChildTexts(AParent: TXMLElement; const AListTag, AItemTag: string; AList: TStringList);
var
  ListElement, Item: TXMLElement;
  S: string;
begin
  if AParent = nil then
    Exit;
  ListElement := AParent.Find(AListTag);
  if ListElement = nil then
    Exit;
  for Item in ListElement.Elements(AItemTag) do
  begin
    S := TextOf(Item);
    if S <> '' then
      AList.Add(S);
  end;
end;

{ TConfigLoader }

static function TConfigLoader.GetNodeText(AParent: TXMLElement; const ATagName: string; const ADefault: string): string;
var
  S: string;
begin
  Result := ADefault;
  if AParent = nil then
    Exit;
  S := TextOf(AParent.Find(ATagName));
  if S <> '' then
    Result := S;
end;

static procedure TConfigLoader.ParseDefines(AParent: TXMLElement; ADefines: TStringList);
begin
  AddChildTexts(AParent, 'defines', 'define', ADefines);
end;

static procedure TConfigLoader.ParseCompilerOptions(AParent: TXMLElement; AOptions: TStringList);
begin
  AddChildTexts(AParent, 'compilerOptions', 'option', AOptions);
end;

static procedure TConfigLoader.ParseConditionalPaths(AParent: TXMLElement; const ATagName: string; APaths: TConditionalPathList);
var
  PathsElement, PathElement: TXMLElement;
  PathValue: string;
begin
  if AParent = nil then
    Exit;
  PathsElement := AParent.Find(ATagName);
  if PathsElement = nil then
    Exit;

  for PathElement in PathsElement.Elements('path') do
  begin
    PathValue := TextOf(PathElement);
    if PathValue <> '' then
      APaths.Add(TConditionalPath.Create(PathValue, Trim(PathElement.Attributes['condition'])));
  end;
end;

static procedure TConfigLoader.ParseBootstrapExclude(AParent: TXMLElement; AExclude: TStringList);
begin
  AddChildTexts(AParent, 'bootstrapExclude', 'unit', AExclude);
end;

static procedure TConfigLoader.ParseBuildSection(ABuildNode: TXMLElement; AConfig: TProjectConfig);
var
  ProjectTypeStr: string;
  PackagingStr: string;
  ThreadCount: Int;
begin
  if ABuildNode = nil then
    raise EProjectConfigError.Create('Missing required <build> section');

  // Parse packaging type (prefer <packaging>, fallback to <projectType> for backward compat)
  PackagingStr := GetNodeText(ABuildNode, 'packaging', '');
  if PackagingStr <> '' then
    ProjectTypeStr := LowerCase(PackagingStr)
  else
    ProjectTypeStr := LowerCase(GetNodeText(ABuildNode, 'projectType', 'application'));

  if ProjectTypeStr = 'library' then
    AConfig.BuildConfig.ProjectType := ptLibrary
  else if ProjectTypeStr = 'application' then
    AConfig.BuildConfig.ProjectType := ptApplication
  else if ProjectTypeStr = 'pom' then
    AConfig.BuildConfig.ProjectType := ptPom
  else
    raise EProjectConfigError.CreateFmt('Invalid packaging type: %s (expected: application, library, or pom)', [ProjectTypeStr]);

  AConfig.BuildConfig.MainSource := GetNodeText(ABuildNode, 'mainSource');
  AConfig.BuildConfig.OutputDirectory := GetNodeText(ABuildNode, 'outputDirectory', 'target');
  AConfig.BuildConfig.ExecutableName := GetNodeText(ABuildNode, 'executableName');
  AConfig.BuildConfig.SourceDirectory := GetNodeText(ABuildNode, 'sourceDirectory', 'src/main/pascal');

  // Aggregator only: modules built at once (checked in ValidatePackagingRules)
  AConfig.BuildConfig.Threads := Trim(GetNodeText(ABuildNode, 'threads'));
  if (AConfig.BuildConfig.Threads <> '') and
     not ParseThreadSpec(AConfig.BuildConfig.Threads, 1, ThreadCount) then
    raise EProjectConfigError.CreateFmt(
      'Invalid <threads>: %s (expected a whole number such as 4, or a multiple of the CPU cores such as 0.5C)',
      [AConfig.BuildConfig.Threads]);

  // Parse manualUnitPaths flag (default: false = auto-scan enabled)
  AConfig.BuildConfig.ManualUnitPaths := LowerCase(GetNodeText(ABuildNode, 'manualUnitPaths', 'false')) = 'true';

  ParseDefines(ABuildNode, AConfig.BuildConfig.Defines);
  ParseCompilerOptions(ABuildNode, AConfig.BuildConfig.CompilerOptions);
  ParseConditionalPaths(ABuildNode, 'unitPaths', AConfig.BuildConfig.UnitPaths);
  ParseConditionalPaths(ABuildNode, 'includePaths', AConfig.BuildConfig.IncludePaths);
  // bootstrapExclude: library projects only, but safe to parse for all
  ParseBootstrapExclude(ABuildNode, AConfig.BuildConfig.BootstrapExclude);
end;

static procedure TConfigLoader.ParseTestSection(ATestNode: TXMLElement; AConfig: TProjectConfig);
begin
  if ATestNode = nil then
    Exit; // Test section is optional

  AConfig.TestConfig.TestSource := GetNodeText(ATestNode, 'testSource', 'TestRunner.pas');
  AConfig.TestConfig.SourceDirectory := GetNodeText(ATestNode, 'testSourceDirectory', 'src/test/pascal');
  AddChildTexts(ATestNode, 'frameworkOptions', 'option', AConfig.TestConfig.FrameworkOptions);
end;

static procedure TConfigLoader.ParseResourcesSection(AResourcesNode: TXMLElement; AResourcesConfig: TResourcesConfig);
var
  FilteringStr: string;
begin
  if AResourcesNode = nil then
    Exit; // Resources section is optional

  AResourcesConfig.Directory := GetNodeText(AResourcesNode, 'directory', AResourcesConfig.Directory);
  FilteringStr := LowerCase(GetNodeText(AResourcesNode, 'filtering', 'false'));
  AResourcesConfig.Filtering := (FilteringStr = 'true') or (FilteringStr = '1') or (FilteringStr = 'yes');
end;

static procedure TConfigLoader.ParseSourcePackageSection(ASourcePackageNode: TXMLElement; AConfig: TProjectConfig);
var
  IncludeElement: TXMLElement;
  IncludeDir: string;
begin
  if ASourcePackageNode = nil then
    Exit; // Source package section is optional

  for IncludeElement in ASourcePackageNode.Elements('include') do
  begin
    IncludeDir := TextOf(IncludeElement);
    if IncludeDir <> '' then
      AConfig.SourcePackageConfig.IncludeDirs.Add(IncludeDir);
  end;
end;

static procedure TConfigLoader.ParseModules(AModulesNode: TXMLElement; AModuleList: TStringList;
  AInactiveModuleList: TStringList = nil);
var
  ModuleElement: TXMLElement;
  ModulePath: string;
  ActiveByDefault: Boolean;
begin
  if AModulesNode = nil then
    Exit; // Modules are optional

  for ModuleElement in AModulesNode.Elements('module') do
  begin
    ModulePath := TextOf(ModuleElement);
    if ModulePath = '' then
      Continue;
    AModuleList.Add(ModulePath);

    // Optional activeByDefault attribute (default: true)
    ActiveByDefault := True;
    if ModuleElement.HasAttribute('activeByDefault') then
      ActiveByDefault := LowerCase(Trim(ModuleElement.Attributes['activeByDefault'])) <> 'false';

    if (not ActiveByDefault) and (AInactiveModuleList <> nil) then
      AInactiveModuleList.Add(ModulePath);
  end;
end;

{ <compilers><compiler><name>blaise</name><minimumVersion>0.16.0</minimumVersion>
  </compiler>...</compilers>: the compilers that can build the project.  Names
  are compared without regard to case, so they are kept lower-cased;
  <minimumVersion> is optional. }
static procedure TConfigLoader.ParseCompilers(ACompilersNode: TXMLElement; AConfig: TProjectConfig);
var
  Element: TXMLElement;
  Reqs: TCompilerRequirementArray;
  Req: TCompilerRequirement;
  I, N: Int;
begin
  if ACompilersNode = nil then
    Exit;
  Reqs := nil;
  N := 0;
  for Element in ACompilersNode.Elements('compiler') do
  begin
    Req.Name := LowerCase(Trim(GetNodeText(Element, 'name')));
    Req.MinimumVersion := Trim(GetNodeText(Element, 'minimumVersion'));
    if Req.Name = '' then
      raise EProjectConfigError.Create('<compilers>: a <compiler> is missing its <name>');
    if (Req.MinimumVersion <> '') and not ValidateSemanticVersion(Req.MinimumVersion) then
      raise EProjectConfigError.CreateFmt(
        '<compilers>: compiler "%s" has an invalid <minimumVersion>: %s',
        [Req.Name, Req.MinimumVersion]);
    for I := 0 to N - 1 do
      if Reqs[I].Name = Req.Name then
        raise EProjectConfigError.CreateFmt('<compilers>: compiler "%s" is listed twice', [Req.Name]);
    SetLength(Reqs, N + 1);
    Reqs[N] := Req;
    N := N + 1;
  end;
  AConfig.Compilers := Reqs;
end;

static procedure TConfigLoader.ParseDependencies(ADepsNode: TXMLElement; AConfig: TProjectConfig);
var
  DepElement: TXMLElement;
  DepName, DepVersion: string;
  J: Int;
begin
  if ADepsNode = nil then
    Exit; // Dependencies section is optional

  for DepElement in ADepsNode.Elements('dependency') do
  begin
    DepName := GetNodeText(DepElement, 'name');
    DepVersion := GetNodeText(DepElement, 'version');

    if DepName = '' then
      raise EProjectConfigError.Create('Dependency missing required <name>');
    if not TUtils.IsValidPackageName(DepName) then
      raise EProjectConfigError.CreateFmt(
        'Dependency name "%s" contains invalid characters. Names must ' +
        'start with a letter or digit and may only contain letters, ' +
        'digits, ".", "-" and "_".', [DepName]);
    if DepVersion = '' then
      raise EProjectConfigError.CreateFmt('Dependency "%s" missing required <version>', [DepName]);
    if not ValidateSemanticVersion(DepVersion) then
      raise EProjectConfigError.CreateFmt('Dependency "%s" has invalid version: %s', [DepName, DepVersion]);

    for J := 0 to AConfig.Dependencies.Count - 1 do
      if AConfig.Dependencies[J].Name = DepName then
        raise EProjectConfigError.CreateFmt('Duplicate dependency: "%s"', [DepName]);

    AConfig.Dependencies.Add(TDependencyInfo.Create(DepName, DepVersion));
  end;
end;

static procedure TConfigLoader.ParseProfile(AProfileNode: TXMLElement; AProfile: TProfile);
begin
  AProfile.Id := GetNodeText(AProfileNode, 'id');
  if AProfile.Id = '' then
    raise EProjectConfigError.Create('Profile missing required <id>');

  ParseDefines(AProfileNode, AProfile.Defines);
  ParseCompilerOptions(AProfileNode, AProfile.CompilerOptions);
end;

static procedure TConfigLoader.ParseProfiles(AProfilesNode: TXMLElement; AConfig: TProjectConfig);
var
  ProfileElement: TXMLElement;
  Profile: TProfile;
begin
  if AProfilesNode = nil then
    Exit; // Profiles are optional

  for ProfileElement in AProfilesNode.Elements('profile') do
  begin
    Profile := TProfile.Create();
    ParseProfile(ProfileElement, Profile);
    AConfig.Profiles.Add(Profile);
  end;
end;

static procedure TConfigLoader.ParseKeywords(AKeywordsNode: TXMLElement; AKeywords: TStringList);
var
  KeywordElement: TXMLElement;
  Keyword: string;
begin
  if AKeywordsNode = nil then
    Exit;

  for KeywordElement in AKeywordsNode.Elements('keyword') do
  begin
    Keyword := TextOf(KeywordElement);
    if Keyword <> '' then
      AKeywords.Add(Keyword);
  end;
end;

static procedure TConfigLoader.ParseRepositories(AReposNode: TXMLElement; AConfig: TProjectConfig);
var
  RepoElement: TXMLElement;
  Id, Url: string;
begin
  if AReposNode = nil then
    Exit;

  for RepoElement in AReposNode.Elements('repository') do
  begin
    Id := GetNodeText(RepoElement, 'id');
    Url := GetNodeText(RepoElement, 'url');
    if (Id <> '') and (Url <> '') then
      AConfig.Repositories.Add(TRepositoryInfo.Create(Id, Url));
  end;
end;

{ The parsed document of AFilePath; raises (EXMLParseError, or the read
  error) when it cannot be read or is malformed. }
function ReadXMLDocument(const AFilePath: string): TXMLDocument;
begin
  Result := GetXML(ReadFile(AFilePath));
end;

static function TConfigLoader.LoadProjectXML(const AFilePath: string;
  AAllowEmptyVersion: Boolean = False): TProjectConfig;
var
  Doc: TXMLDocument;
  RootNode, BuildNode, TestNode: TXMLElement;
  Config: TProjectConfig;
begin
  if not FileExists(AFilePath) then
    raise EProjectConfigError.CreateFmt('project.xml not found: %s', [AFilePath]);

  try
    Doc := ReadXMLDocument(AFilePath);
  except
    on E: Exception do
      raise EProjectConfigError.CreateFmt('Invalid XML in project.xml: %s', [E.Message]);
  end;

  Config := TProjectConfig.Create();

  RootNode := Doc.Root;
  if (RootNode = nil) or (RootNode.Name <> 'project') then
    raise EProjectConfigError.Create('Root element must be <project>');

  // Required metadata
  Config.Name := GetNodeText(RootNode, 'name');
  if Config.Name = '' then
    raise EProjectConfigError.Create('Missing required field: <name>');

  Config.Version := GetNodeText(RootNode, 'version');
  if (Config.Version = '') and (not AAllowEmptyVersion) then
    raise EProjectConfigError.Create('Missing required field: <version>. ' +
      'If this is a child module, run pasbuild from the project root directory instead');

  // Optional metadata (defaults already set in TProjectConfig.Create)
  // Set only when present, so that an absent one stays undeclared (and
  // a module can inherit its aggregator's)
  if RootNode.Find('author') <> nil then
    Config.Author := GetNodeText(RootNode, 'author', 'Unknown');
  if RootNode.Find('license') <> nil then
    Config.License := GetNodeText(RootNode, 'license', 'Proprietary');
  Config.ProjectUrl := GetNodeText(RootNode, 'projectUrl');
  Config.RepoUrl := GetNodeText(RootNode, 'repoUrl');
  Config.Description := GetNodeText(RootNode, 'description');

  ParseKeywords(RootNode.Find('keywords'), Config.Keywords);
  ParseRepositories(RootNode.Find('repositories'), Config);

  // <build> section (required)
  BuildNode := RootNode.Find('build');
  ParseBuildSection(BuildNode, Config);

  // MainSource is required for applications, optional for libraries (auto-generated bootstrap)
  if (Config.BuildConfig.ProjectType = ptApplication) and (Config.BuildConfig.MainSource = '') then
    raise EProjectConfigError.Create('Missing required field: <build><mainSource> for application projects');

  if Config.BuildConfig.ExecutableName = '' then
    Config.BuildConfig.ExecutableName := LowerCase(Config.Name);

  // <test> section (optional)
  TestNode := RootNode.Find('test');
  ParseTestSection(TestNode, Config);

  // <resources> under <build> and under <test> (optional)
  ParseResourcesSection(BuildNode.Find('resources'), Config.ResourcesConfig);
  if TestNode <> nil then
    ParseResourcesSection(TestNode.Find('resources'), Config.TestResourcesConfig);

  ParseSourcePackageSection(BuildNode.Find('sourcePackage'), Config);
  ParseProfiles(RootNode.Find('profiles'), Config);

  // <modules> (aggregators) and <moduleDependencies> (libraries and applications)
  ParseModules(RootNode.Find('modules'), Config.Modules, Config.InactiveModules);
  ParseModules(RootNode.Find('moduleDependencies'), Config.ModuleDependencies);

  // <dependencies> (external repository dependencies)
  ParseDependencies(RootNode.Find('dependencies'), Config);

  // <compilers> (the compilers that can build the project; optional)
  ParseCompilers(RootNode.Find('compilers'), Config);

  ValidatePackagingRules(Config);
  Result := Config;
end;

static function TConfigLoader.ValidateConfig(AConfig: TProjectConfig): Boolean;
begin
  Result := False;

  if AConfig = nil then
    raise EProjectConfigError.Create('Config object is nil');

  // Semantic version (skip if empty - version may be inherited from aggregator)
  if (AConfig.Version <> '') and not ValidateSemanticVersion(AConfig.Version) then
    raise EProjectConfigError.CreateFmt('Invalid version format: %s (expected: MAJOR.MINOR.PATCH or MAJOR.MINOR.PATCH-PRERELEASE)', [AConfig.Version]);

  // Name contains only valid characters
  if not TRegex.IsMatch(AConfig.Name, '^[a-zA-Z0-9_-]+$') then
    raise EProjectConfigError.CreateFmt('Invalid project name: %s (only alphanumeric, hyphens, underscores allowed)', [AConfig.Name]);

  // Main source file has a valid extension (only for applications with mainSource)
  if (AConfig.BuildConfig.ProjectType = ptApplication) and (AConfig.BuildConfig.MainSource <> '') then
  begin
    if not (EndsStr('.pas', AConfig.BuildConfig.MainSource) or
            EndsStr('.pp', AConfig.BuildConfig.MainSource) or
            EndsStr('.lpr', AConfig.BuildConfig.MainSource)) then
      raise EProjectConfigError.CreateFmt('Invalid main source extension: %s (expected: .pas, .pp, or .lpr)', [AConfig.BuildConfig.MainSource]);
  end;

  Result := True;
end;

static function TConfigLoader.ValidateSemanticVersion(const AVersion: string): Boolean;
begin
  // Semantic Versioning 2.0.0: MAJOR.MINOR.PATCH[-PRERELEASE]
  // Examples: 1.0.0, 1.0.0-alpha, 1.0.0-beta.2, 1.0.0-rc.1, 1.0.0-SNAPSHOT
  Result := TRegex.IsMatch(AVersion, '^\d+\.\d+\.\d+(-[a-zA-Z0-9.-]+)?$');
end;

static procedure TConfigLoader.ValidatePackagingRules(AConfig: TProjectConfig);
begin
  if AConfig = nil then
    raise EProjectConfigError.Create('Config object is nil');

  if (AConfig.BuildConfig.ProjectType <> ptPom) and (AConfig.BuildConfig.Threads <> '') then
    raise EProjectConfigError.Create('<threads> applies only to an aggregator (packaging=pom): it sets how many of its modules are built at once');

  case AConfig.BuildConfig.ProjectType of
    ptPom:
      begin
        if AConfig.Modules.Count = 0 then
          raise EProjectConfigError.Create('POM aggregator requires <modules> list (at least one child module)');
        if AConfig.BuildConfig.MainSource <> '' then
          raise EProjectConfigError.Create('POM aggregator cannot have <mainSource> (aggregators do not compile)');
        if AConfig.ModuleDependencies.Count > 0 then
          raise EProjectConfigError.Create('POM aggregator cannot have <moduleDependencies> (only child modules via <modules>)');
      end;
    ptLibrary:
      if AConfig.Modules.Count > 0 then
        raise EProjectConfigError.Create('Library cannot have child <modules> (only aggregator projects can list modules)');
    ptApplication:
      if AConfig.Modules.Count > 0 then
        raise EProjectConfigError.Create('Application cannot have child <modules> (only aggregator projects can list modules)');
  end;
end;

static function TConfigLoader.FindProjectRoot(const AStartDir: string): string;
{ The outermost aggregator that builds AStartDir: walking up, an aggregator
  counts only when one of its <modules> is the directory reached so far
  (AStartDir, or an aggregator already found), so a project that merely
  sits inside another's directory tree (an example, a test fixture) is
  built on its own. }
var
  Dir, ParentDir, ProjectFile, Head, ModuleDir: string;
  Doc: TXMLDocument;
  RootNode, BuildNode, ModulesNode, ModuleElement: TXMLElement;
  Packaging: string;
  Listed: Boolean;
begin
  Result := '';
  Dir := ExcludeTrailingPathDelimiter(ExpandFileName(AStartDir));

  if not DirectoryExists(Dir) then
    Exit;
  Head := Dir;

  while True do
  begin
    ParentDir := ExcludeTrailingPathDelimiter(ExtractFilePath(Dir));
    if (ParentDir = Dir) or (ParentDir = '') then
      Break;
    Dir := ParentDir;

    ProjectFile := IncludeTrailingPathDelimiter(Dir) + 'project.xml';
    if not FileExists(ProjectFile) then
      Continue;

    try
      Doc := ReadXMLDocument(ProjectFile);
    except
      // Malformed XML — skip this directory
      Continue;
    end;

    RootNode := Doc.Root;
    if (RootNode = nil) or (RootNode.Name <> 'project') then
      Continue;

    Packaging := '';
    BuildNode := RootNode.Find('build');
    if BuildNode <> nil then
      Packaging := TextOf(BuildNode.Find('packaging'));
    if not SameText(Packaging, 'pom') then
      Continue;

    Listed := False;
    ModulesNode := RootNode.Find('modules');
    if ModulesNode <> nil then
      for ModuleElement in ModulesNode.Elements('module') do
        if not Listed then
        begin
          ModuleDir := ExcludeTrailingPathDelimiter(ExpandFileName(
            IncludeTrailingPathDelimiter(Dir) + TextOf(ModuleElement)));
          Listed := SameText(ModuleDir, Head);
        end;

    { An aggregator that does not build what we have so far ends the
      walk: anything above it is unrelated too. }
    if not Listed then
      Break;
    Result := Dir;
    Head := Dir;
  end;
end;

end.
