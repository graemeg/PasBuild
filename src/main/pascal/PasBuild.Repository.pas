{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Repository;

interface

uses
  Classes, SysUtils, StrUtils, Generics.Collections, IO.Files, Xml.Types, Xml.Reader;

type
  { Dependency information stored in metadata }
  TMetadataDependency = record
    Name: string;
    Version: string;
  end;
  TMetadataDependencyArray = array of TMetadataDependency;

  { Artifact metadata read from/written to metadata.xml }
  TArtifactMetadata = class
  private
    FName: string;
    FVersion: string;
    FPackaging: string;
    FCompiler: string;
    FCompilerVersion: string;
    FTargetCPU: string;
    FTargetOS: string;
    FTimestamp: string;
    FDependencies: TMetadataDependencyArray;
  public
    property Name: string read FName write FName;
    property Version: string read FVersion write FVersion;
    property Packaging: string read FPackaging write FPackaging;
    property Compiler: string read FCompiler write FCompiler;
    property CompilerVersion: string read FCompilerVersion write FCompilerVersion;
    property TargetCPU: string read FTargetCPU write FTargetCPU;
    property TargetOS: string read FTargetOS write FTargetOS;
    property Timestamp: string read FTimestamp write FTimestamp;
    property Dependencies: TMetadataDependencyArray read FDependencies write FDependencies;
  end;

  { Local repository management }
  TLocalRepository = class
  private
    FRepositoryRoot: string;
  public
    constructor Create; overload;
    constructor Create(const ARepositoryRoot: string); overload;

    { Default repository root directory }
    static function GetDefaultRoot: string;

    property RepositoryRoot: string read FRepositoryRoot;

    { Path construction }
    function GetArtifactPath(const AName, AVersion, ATargetId: string): string;
    function GetUnitsPath(const AName, AVersion, ATargetId: string): string;
    { The module's source tree, installed for compilers that may rebuild
      their dependencies from source (Blaise). }
    function GetSourcesPath(const AName, AVersion, ATargetId: string): string;
    function GetMetadataPath(const AName, AVersion, ATargetId: string): string;

    { Repository queries }
    function ArtifactExists(const AName, AVersion, ATargetId: string): Boolean;
    function GetAvailableTargets(const AName, AVersion: string): TStringList;

    { Directory management }
    procedure EnsureDirectoryStructure(const AName, AVersion, ATargetId: string);

    { Artifact installation }
    procedure CopyUnitFiles(const ASourceUnitsDir, AName, AVersion, ATargetId: string);
    function CountFiles(const ADirectory, APattern: string): Int;
    { As CountFiles, including subdirectories. }
    function CountFilesRecursive(const ADirectory, APattern: string): Int;
    { Replace the artifact's source tree with a copy of ASourceDir: every
      file in every subdirectory (units, include files and files the units
      embed), so files removed since a previous install do not linger. }
    procedure CopySourceTree(const ASourceDir, AName, AVersion, ATargetId: string);

    { Metadata operations }
    procedure WriteMetadata(const AName, AVersion, ATargetId: string; AMetadata: TArtifactMetadata);
    function ReadMetadata(const AName, AVersion, ATargetId: string): TArtifactMetadata;
  end;

implementation

{ TLocalRepository }

constructor TLocalRepository.Create;
begin
  inherited Create();
  FRepositoryRoot := GetDefaultRoot();
end;

constructor TLocalRepository.Create(const ARepositoryRoot: string);
begin
  inherited Create();
  FRepositoryRoot := ARepositoryRoot;
end;

static function TLocalRepository.GetDefaultRoot: string;
begin
  Result := GetUserDir() +
            '.pasbuild' + DirectorySeparator + 'repository';
end;

function TLocalRepository.GetArtifactPath(const AName, AVersion, ATargetId: string): string;
begin
  Result := FRepositoryRoot + DirectorySeparator +
            AName + DirectorySeparator +
            AVersion + DirectorySeparator +
            ATargetId;
end;

function TLocalRepository.GetUnitsPath(const AName, AVersion, ATargetId: string): string;
begin
  Result := GetArtifactPath(AName, AVersion, ATargetId) + DirectorySeparator + 'units';
end;

function TLocalRepository.GetSourcesPath(const AName, AVersion, ATargetId: string): string;
begin
  Result := GetArtifactPath(AName, AVersion, ATargetId) + DirectorySeparator + 'src';
end;

function TLocalRepository.GetMetadataPath(const AName, AVersion, ATargetId: string): string;
begin
  Result := GetArtifactPath(AName, AVersion, ATargetId) + DirectorySeparator + 'metadata.xml';
end;

function TLocalRepository.ArtifactExists(const AName, AVersion, ATargetId: string): Boolean;
var
  ArtifactDir, MetadataFile: string;
begin
  ArtifactDir := GetArtifactPath(AName, AVersion, ATargetId);
  MetadataFile := GetMetadataPath(AName, AVersion, ATargetId);
  Result := DirectoryExists(ArtifactDir) and FileExists(MetadataFile);
end;

{ The names in ADir of its sub-folders (AFolders) or of its other entries,
  sorted; links count as what they point to.  Empty when ADir cannot be
  read. }
function ListNamesIn(const ADir: string; AFolders: Boolean): TStringList;
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  Kind: TFileKind;
begin
  Result := TStringList.Create();
  try
    Entries := ListDirectory(ADir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    Kind := E.Kind;
    if Kind = fkSymlink then
      Kind := GetFileKind(IncludeTrailingPathDelimiter(ADir) + E.Name, True);
    if (Kind = fkDirectory) = AFolders then
      Result.Add(E.Name);
  end;
end;

function TLocalRepository.GetAvailableTargets(const AName, AVersion: string): TStringList;
var
  VersionDir: string;
  Names: TStringList;
begin
  Result := TStringList.Create();
  Result.Sorted := True;

  VersionDir := FRepositoryRoot + DirectorySeparator +
                AName + DirectorySeparator + AVersion;

  if not DirectoryExists(VersionDir) then
    Exit;

  Names := ListNamesIn(VersionDir, True);
  Result.AddStrings(Names);
end;

procedure TLocalRepository.EnsureDirectoryStructure(const AName, AVersion, ATargetId: string);
var
  UnitsDir: string;
begin
  UnitsDir := GetUnitsPath(AName, AVersion, ATargetId);
  if not ForceDirectories(UnitsDir) then
    raise Exception.CreateFmt('Failed to create repository directory: %s', [UnitsDir]);
end;

procedure TLocalRepository.CopyUnitFiles(const ASourceUnitsDir, AName, AVersion, ATargetId: string);
var
  Names: TStringList;
  DestDir, Name: string;
  I: Int;
begin
  if not DirectoryExists(ASourceUnitsDir) then
    raise Exception.CreateFmt('Source units directory not found: %s', [ASourceUnitsDir]);

  DestDir := GetUnitsPath(AName, AVersion, ATargetId);

  // Copy .ppu and .o files
  Names := ListNamesIn(ASourceUnitsDir, False);
  for I := 0 to Names.Count - 1 do
  begin
    Name := Names[I];
    if EndsText('.ppu', Name) or EndsText('.o', Name) then
      CopyFile(IncludeTrailingPathDelimiter(ASourceUnitsDir) + Name,
        IncludeTrailingPathDelimiter(DestDir) + Name, True);
  end;
end;

{ Remove ADir and everything below it, if it is there. }
procedure RemoveTree(const ADir: string);
begin
  if not DirectoryExists(ADir) then
    Exit;
  try
    DeleteTree(ADir);
  except
    on E: Exception do
      raise Exception.CreateFmt('Failed to remove directory %s: %s', [ADir, E.Message]);
  end;
end;

{ Copy the tree ASourceDir to ADestDir, leaving out hidden entries (names
  starting with '.', such as .git or .DS_Store). }
procedure CopySourceFiles(const ASourceDir, ADestDir: string);
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  Source, Dest: string;
  Kind: TFileKind;
begin
  if not ForceDirectories(ADestDir) then
    raise Exception.CreateFmt('Failed to create directory %s', [ADestDir]);
  Entries := ListDirectory(ASourceDir);
  for E in Entries do
  begin
    if (E.Name = '') or StartsStr('.', E.Name) then
      Continue;
    Source := IncludeTrailingPathDelimiter(ASourceDir) + E.Name;
    Dest := IncludeTrailingPathDelimiter(ADestDir) + E.Name;
    Kind := E.Kind;
    if Kind = fkSymlink then
      Kind := GetFileKind(Source, True);
    if Kind = fkDirectory then
      CopySourceFiles(Source, Dest)
    else
      CopyFile(Source, Dest, True);
  end;
end;

procedure TLocalRepository.CopySourceTree(const ASourceDir, AName, AVersion, ATargetId: string);
var
  DestDir: string;
begin
  if not DirectoryExists(ASourceDir) then
    raise Exception.CreateFmt('Source directory not found: %s', [ASourceDir]);
  DestDir := GetSourcesPath(AName, AVersion, ATargetId);
  RemoveTree(DestDir);
  CopySourceFiles(ASourceDir, DestDir);
end;

function TLocalRepository.CountFilesRecursive(const ADirectory, APattern: string): Int;
var
  Names: TStringList;
  I: Int;
begin
  Result := CountFiles(ADirectory, APattern);
  if not DirectoryExists(ADirectory) then
    Exit;
  Names := ListNamesIn(ADirectory, True);
  for I := 0 to Names.Count - 1 do
    if not StartsStr('.', Names[I]) then
      Result := Result + CountFilesRecursive(
        IncludeTrailingPathDelimiter(ADirectory) + Names[I], APattern);
end;

function TLocalRepository.CountFiles(const ADirectory, APattern: string): Int;
var
  Names: TStringList;
  I: Int;
begin
  Result := 0;
  if not DirectoryExists(ADirectory) then
    Exit;
  Names := ListNamesIn(ADirectory, False);
  for I := 0 to Names.Count - 1 do
    if MatchGlob(Names[I], APattern) then
      Result := Result + 1;
end;

procedure TLocalRepository.WriteMetadata(const AName, AVersion, ATargetId: string;
  AMetadata: TArtifactMetadata);
var
  Doc: TXMLDocument;
  Root, Build, Deps, Dep: TXMLElement;
  I: Int;
begin
  Doc := TXMLDocument.Create();
  Root := TXMLElement.Create('artifact');
  Doc.Root := Root;

  // Identity
  Root.AddElement('name', AMetadata.Name);
  Root.AddElement('version', AMetadata.Version);
  Root.AddElement('packaging', AMetadata.Packaging);

  // <build> section
  Build := Root.AddElement('build');
  Build.AddElement('compiler', AMetadata.Compiler);
  Build.AddElement('compilerVersion', AMetadata.CompilerVersion);
  Build.AddElement('targetCPU', AMetadata.TargetCPU);
  Build.AddElement('targetOS', AMetadata.TargetOS);
  Build.AddElement('timestamp', AMetadata.Timestamp);

  // <dependencies> section
  Deps := Root.AddElement('dependencies');
  for I := 0 to Length(AMetadata.Dependencies) - 1 do
  begin
    Dep := Deps.AddElement('dependency');
    Dep.AddElement('name', AMetadata.Dependencies[I].Name);
    Dep.AddElement('version', AMetadata.Dependencies[I].Version);
  end;

  WriteFile(GetMetadataPath(AName, AVersion, ATargetId), Doc.FormatXML() + LineEnding);
end;

function TLocalRepository.ReadMetadata(const AName, AVersion, ATargetId: string): TArtifactMetadata;
var
  Doc: TXMLDocument;
  Root, Build, Deps: TXMLElement;
  DepList: TList<TXMLElement>;
  MetadataPath: string;
  Deps2: TMetadataDependencyArray;
  I: Int;
begin
  MetadataPath := GetMetadataPath(AName, AVersion, ATargetId);

  if not FileExists(MetadataPath) then
    raise Exception.CreateFmt('Metadata file not found: %s', [MetadataPath]);

  Result := TArtifactMetadata.Create();
  Doc := GetXML(ReadFile(MetadataPath));
  Root := Doc.Root;

  Result.Name := Root.ChildText('name');
  Result.Version := Root.ChildText('version');
  Result.Packaging := Root.ChildText('packaging');

  // <build> section
  Build := Root.Find('build');
  if Build <> nil then
  begin
    Result.Compiler := Build.ChildText('compiler');
    Result.CompilerVersion := Build.ChildText('compilerVersion');
    // Backwards compat: old metadata used <fpcVersion> without <compiler>
    if (Result.CompilerVersion = '') and (Result.Compiler = '') then
    begin
      Result.CompilerVersion := Build.ChildText('fpcVersion');
      if Result.CompilerVersion <> '' then
        Result.Compiler := 'fpc';
    end;
    Result.TargetCPU := Build.ChildText('targetCPU');
    Result.TargetOS := Build.ChildText('targetOS');
    Result.Timestamp := Build.ChildText('timestamp');
  end;

  // <dependencies> section
  Deps := Root.Find('dependencies');
  if Deps <> nil then
  begin
    DepList := Deps.Elements('dependency');
    SetLength(Deps2, DepList.Count);
    for I := 0 to DepList.Count - 1 do
    begin
      Deps2[I].Name := DepList[I].ChildText('name');
      Deps2[I].Version := DepList[I].ChildText('version');
    end;
    Result.Dependencies := Deps2;
  end;
end;

end.
