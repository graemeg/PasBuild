{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.SourcePackage;

interface

uses
  Classes, SysUtils, Generics.Collections, IO.Files,
  PasBuild.Types,
  PasBuild.Command,
  PasBuild.Utils;

type
  { Raised when source-package cannot select the requested module }
  ESourcePackageError = class(Exception);

  { SourcePackage command - creates source archive }
  TSourcePackageCommand = class(TBuildCommand)
  private
    FModuleRegistry: TModuleRegistry; // borrowed; nil for standalone projects
    FProjectRoot: string;
    function GetArchiveFileName: string;
    function FindFileWithVariants(const ABaseName: string): string;
    function FindProjectFile(const ABaseName: string): string;
    function IsPathSafe(const APath: string): Boolean;
    procedure AddDirectoryToZip(AZip: TZipBuilder; const ASourceDir, AArchivePrefix: string);
    function CreateSourceArchive(const AArchiveName: string): Int;
  protected
    function GetName: string; override;
  public
    { Package one module of a multi-module project on its own: the
      archive (in the module's target/) holds the module's sources and a
      flattened project.xml, so that it builds without the rest of the
      project, as a published module must.  The current directory must be
      the project root; it changes to the module's directory. }
    constructor CreateForModule(AProfileIds: TStringList;
      ARegistry: TModuleRegistry; const AModuleName: string);
    function Execute: Int; override;
    { When set, the project is a module of this registry and the archived
      project.xml is flattened so the archive builds on its own }
    property ModuleRegistry: TModuleRegistry read FModuleRegistry write FModuleRegistry;
    { The multi-module project's root directory, for a module: a LICENSE,
      COPYING or NOTICE the module lacks is taken from the nearest
      directory above it, up to this one.  Empty for a standalone project. }
    property ProjectRoot: string read FProjectRoot write FProjectRoot;
  end;

implementation

uses
  PasBuild.ProjectFlattener;

{ TSourcePackageCommand }

constructor TSourcePackageCommand.CreateForModule(AProfileIds: TStringList;
  ARegistry: TModuleRegistry; const AModuleName: string);
var
  Module: TModuleInfo;
begin
  Module := ARegistry.FindModuleByName(AModuleName);
  if not Assigned(Module) then
    raise ESourcePackageError.CreateFmt('Module not found: %s', [AModuleName]);
  if Module.Config.BuildConfig.ProjectType = ptPom then
    raise ESourcePackageError.CreateFmt(
      'Module "%s" is an aggregator; package its modules one by one.', [AModuleName]);

  // Relative paths (target/, src/) resolve against the module directory
  FProjectRoot := GetCurrentDir();
  if not SetCurrentDir(Module.Path) then
    raise ESourcePackageError.CreateFmt(
      'Cannot change to module directory: %s', [Module.Path]);
  TUtils.LogInfo('Packaging module ' + AModuleName + ' from ' + Module.Path);

  inherited Create(Module.Config, AProfileIds);
  FModuleRegistry := ARegistry;
end;

function TSourcePackageCommand.GetName: string;
begin
  Result := 'source-package';
end;

function TSourcePackageCommand.GetArchiveFileName: string;
var
  BaseName, OutputDir: string;
begin
  // Archive name: target/<projectName>-<version>-src.zip
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);

  BaseName := Config.Name;
  if BaseName = '' then
    BaseName := 'project';

  Result := OutputDir + DirectorySeparator + BaseName + '-' + Config.Version + '-src.zip';
end;

function TSourcePackageCommand.FindFileWithVariants(const ABaseName: string): string;
const
  FileExtensions: array[0..4] of string = (
    '',           // No extension
    '.txt',
    '.md',
    '.adoc',
    '.rst'
  );
var
  Extension, FileName: string;
begin
  Result := '';

  for Extension in FileExtensions do
  begin
    FileName := ABaseName + Extension;
    if FileExists(FileName) then
    begin
      Result := FileName;
      Exit;
    end;
  end;
end;

function TSourcePackageCommand.FindProjectFile(const ABaseName: string): string;
var
  Root, Dir, Parent: string;
begin
  Result := FindFileWithVariants(ABaseName);
  if (Result <> '') or (FProjectRoot = '') then
    Exit;
  // A module: look in the directories above it, up to the project root
  Root := ExcludeTrailingPathDelimiter(FProjectRoot);
  Dir := ExcludeTrailingPathDelimiter(GetCurrentDir());
  while Pos(IncludeTrailingPathDelimiter(Root), Dir) = 0 do
  begin
    Parent := ExcludeTrailingPathDelimiter(ExtractFileDir(Dir));
    if Parent = Dir then
      Exit;
    Dir := Parent;
    Result := FindFileWithVariants(IncludeTrailingPathDelimiter(Dir) + ABaseName);
    if Result <> '' then
      Exit;
  end;
end;

function TSourcePackageCommand.IsPathSafe(const APath: string): Boolean;
var
  NormalizedPath: string;
begin
  // Security: Only allow paths within project root (no .. or absolute paths)
  NormalizedPath := TUtils.NormalizePath(APath);

  // Reject absolute paths
  if (Length(NormalizedPath) > 0) and (NormalizedPath[0] = Ord(DirectorySeparator[0])) then
  begin
    Result := False;
    Exit;
  end;

  {$IFDEF WINDOWS}
  // Reject Windows absolute paths (C:\, D:\, etc.)
  if (Length(NormalizedPath) > 1) and (NormalizedPath[1] = Ord(':')) then
  begin
    Result := False;
    Exit;
  end;
  {$ENDIF}

  // Reject paths with .. (parent directory)
  if Pos('..', NormalizedPath) >= 0 then
  begin
    Result := False;
    Exit;
  end;

  Result := True;
end;

procedure TSourcePackageCommand.AddDirectoryToZip(AZip: TZipBuilder; const ASourceDir, AArchivePrefix: string);
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  SourcePath, ArchivePath: string;
begin
  try
    Entries := ListDirectory(ASourceDir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    SourcePath := ASourceDir + DirectorySeparator + E.Name;
    ArchivePath := AArchivePrefix + E.Name;
    if (E.Kind = fkDirectory) or ((E.Kind = fkSymlink) and (GetFileKind(SourcePath, True) = fkDirectory)) then
      // Recursively add subdirectory
      AddDirectoryToZip(AZip, SourcePath, ArchivePath + DirectorySeparator)
    else
    begin
      TUtils.LogInfo('Adding to archive: ' + SourcePath);
      AZip.Add(SourcePath, ArchivePath);
    end;
  end;
end;

function TSourcePackageCommand.CreateSourceArchive(const AArchiveName: string): Int;
var
  Zip: TZipBuilder;
  LicenseFile, NoticeFile, ReadmeFile, BootstrapFile, InstallFile: string;
  IncludeDir: string;
  ArchivePrefix: string;
  ProjectXml: TStringList;
  FlatPath: string;
begin
  Result := 0;

  // Archive prefix: <projectName>-<version>/
  ArchivePrefix := Config.Name + '-' + Config.Version + DirectorySeparator;

  Zip := TZipBuilder.Create();
  try

    // DEFAULT INCLUDES

    // 1. src/ directory (all source code)
    if DirectoryExists('src') then
    begin
      TUtils.LogInfo('Adding src/ directory');
      AddDirectoryToZip(Zip, 'src', ArchivePrefix + 'src' + DirectorySeparator);
    end
    else
      TUtils.LogWarning('src/ directory not found');

    // 2. project.xml
    if FileExists('project.xml') then
    begin
      if Assigned(FModuleRegistry) then
      begin
        TUtils.LogInfo('Adding to archive: project.xml (flattened for standalone build)');
        // Written to disk (not a stream entry) so the archive entry carries
        // normal file permissions; stream entries extract as mode 000
        FlatPath := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory) +
          DirectorySeparator + 'flattened-project.xml';
        ProjectXml := TStringList.Create();
        try
          ProjectXml.LoadFromFile('project.xml');
          ProjectXml.Text := TProjectFlattener.FlattenProjectXml(
            ProjectXml.Text, Config, FModuleRegistry);
          ProjectXml.SaveToFile(FlatPath);
        finally
          ProjectXml.Free();
        end;
        // Zip entries record mtimes: keep the source's timestamp so that
        // unchanged sources produce a byte-identical archive
        SetModifiedMillis(FlatPath, GetModifiedMillis('project.xml'));
        Zip.Add(FlatPath, ArchivePrefix + 'project.xml');
      end
      else
      begin
        TUtils.LogInfo('Adding to archive: project.xml');
        Zip.Add('project.xml', ArchivePrefix + 'project.xml');
      end;
    end
    else
      TUtils.LogWarning('project.xml not found');

    // 3. LICENSE file variants (a module without one carries its
    // project's), and the NOTICE that some licences require with it
    LicenseFile := FindProjectFile('LICENSE');
    if LicenseFile = '' then
      LicenseFile := FindProjectFile('COPYING');

    if LicenseFile <> '' then
    begin
      TUtils.LogInfo('Adding to archive: ' + LicenseFile);
      Zip.Add(LicenseFile, ArchivePrefix + ExtractFileName(LicenseFile));
    end
    else
      TUtils.LogInfo('LICENSE/COPYING file not found, skipping');

    NoticeFile := FindProjectFile('NOTICE');
    if NoticeFile <> '' then
    begin
      TUtils.LogInfo('Adding to archive: ' + NoticeFile);
      Zip.Add(NoticeFile, ArchivePrefix + ExtractFileName(NoticeFile));
    end;

    // 4. README file variants
    ReadmeFile := FindFileWithVariants('README');
    if ReadmeFile <> '' then
    begin
      TUtils.LogInfo('Adding to archive: ' + ReadmeFile);
      Zip.Add(ReadmeFile, ArchivePrefix + ExtractFileName(ReadmeFile));
    end
    else
      TUtils.LogInfo('README file not found, skipping');

    // 5. BOOTSTRAP file variants
    BootstrapFile := FindFileWithVariants('BOOTSTRAP');
    if BootstrapFile <> '' then
    begin
      TUtils.LogInfo('Adding to archive: ' + BootstrapFile);
      Zip.Add(BootstrapFile, ArchivePrefix + ExtractFileName(BootstrapFile));
    end;

    // 6. INSTALL file variants
    InstallFile := FindFileWithVariants('INSTALL');
    if InstallFile <> '' then
    begin
      TUtils.LogInfo('Adding to archive: ' + InstallFile);
      Zip.Add(InstallFile, ArchivePrefix + ExtractFileName(InstallFile));
    end;

    // OPTIONAL INCLUDES (from configuration)

    for IncludeDir in Config.SourcePackageConfig.IncludeDirs do
    begin
      // Security check: Only allow safe paths
      if not IsPathSafe(IncludeDir) then
      begin
        TUtils.LogError('Security violation: Unsafe path in sourcePackage config: ' + IncludeDir);
        TUtils.LogError('Paths must be relative and within project root (no .., no absolute paths)');
        Result := 1;
        Exit;
      end;

      if DirectoryExists(IncludeDir) then
      begin
        TUtils.LogInfo('Adding configured directory: ' + IncludeDir);
        AddDirectoryToZip(Zip, IncludeDir, ArchivePrefix + IncludeDir + DirectorySeparator);
      end
      else if FileExists(IncludeDir) then
      begin
        TUtils.LogInfo('Adding configured file: ' + IncludeDir);
        Zip.Add(IncludeDir, ArchivePrefix + IncludeDir);
      end
      else
        TUtils.LogWarning('Configured include not found: ' + IncludeDir);
    end;

    // Create the archive
    if Zip.Count() = 0 then
    begin
      TUtils.LogError('No files to include in source archive');
      Result := 1;
      Exit;
    end;

    Zip.WriteTo(AArchiveName);
    TUtils.LogInfo('Created source archive: ' + AArchiveName);

  finally
    Zip.Free();
  end;
end;

function TSourcePackageCommand.Execute: Int;
var
  ArchiveName: string;
  OutputDir: string;
begin
  Result := 0;

  TUtils.LogInfo('Creating source package...');

  // Ensure target directory exists
  OutputDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory);
  if not ForceDirectories(OutputDir) then
  begin
    TUtils.LogError('Failed to create output directory: ' + OutputDir);
    Result := 1;
    Exit;
  end;

  // Get archive filename
  ArchiveName := GetArchiveFileName();

  // Delete existing archive if present
  if FileExists(ArchiveName) then
  begin
    TUtils.LogInfo('Removing existing archive: ' + ArchiveName);
    if not TUtils.TryDeleteFile(ArchiveName) then
    begin
      TUtils.LogError('Failed to delete existing archive: ' + ArchiveName);
      Result := 1;
      Exit;
    end;
  end;

  // Create the source archive
  Result := CreateSourceArchive(ArchiveName);

  if Result = 0 then
    TUtils.LogInfo('Source package created successfully: ' + ArchiveName)
  else
    TUtils.LogError('Source package creation failed');
end;

end.
