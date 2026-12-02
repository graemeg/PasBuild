{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Command.Install;

interface

uses
  Classes, SysUtils,
  PasBuild.Types,
  PasBuild.Command;

type
  { Install command - installs compiled artifacts to local repository }
  TInstallCommand = class(TBuildCommand)
  private
    FModuleRegistry: TModuleRegistry; // borrowed; nil for single-module
  protected
    function GetName: string; override;
  public
    function Execute: Int; override;
    function GetDependencies: TBuildCommandList; override;
    { The reactor's module registry. With it, module dependencies are
      recorded under their package names and versions, and non-library
      siblings (build-order-only) are left out of the metadata. }
    property ModuleRegistry: TModuleRegistry read FModuleRegistry write FModuleRegistry;
  end;

implementation

uses
  PasBuild.Utils,
  PasBuild.Repository,
  PasBuild.Compiler.Backend,
  PasBuild.ProjectFlattener,
  PasBuild.Command.Compile;

{ TInstallCommand }

function TInstallCommand.GetName: string;
begin
  Result := 'install';
end;

function TInstallCommand.Execute: Int;
var
  TargetId, UnitsDir, SourceDir: string;
  Repo: TLocalRepository;
  Metadata: TArtifactMetadata;
  DepArray: TMetadataDependencyArray;
  I, PPUCount, OCount, SourceCount: Int;
  PackagingStr: string;
  FromSource: Boolean;
  ModNames, ModVersions: TStringList;
begin
  Result := 0;

  { Only libraries are installed: an application's units are program
    internals that no other project can depend on. }
  if Config.BuildConfig.ProjectType = ptApplication then
  begin
    TUtils.LogWarning('Skipping install of application ' + Config.Name +
                      ': only library projects are installed to the local repository.');
    Exit;
  end;

  TUtils.LogInfo('Installing to local repository...');

  if Config.BuildConfig.ProjectType = ptPom then
  begin
    TUtils.LogError('Cannot install aggregator project (packaging=pom). Install individual modules instead.');
    Result := 1;
    Exit;
  end;

  try
    TargetId := TUtils.GetTargetQuadruplet();
  except
    on E: Exception do
    begin
      TUtils.LogError('Failed to detect compiler target: ' + E.Message);
      Result := 1;
      Exit;
    end;
  end;

  UnitsDir := TUtils.NormalizePath(Config.BuildConfig.OutputDirectory) +
              DirectorySeparator + 'units';
  if not DirectoryExists(UnitsDir) then
  begin
    TUtils.LogError('Units directory not found: ' + UnitsDir);
    TUtils.LogError('Run "pasbuild compile" first.');
    Result := 1;
    Exit;
  end;

  { A compiler that may rebuild its dependencies from source (Blaise) needs
    the module's sources in the artifact.  Its compiled objects are installed
    too and spare that work, but only the compiler binary that wrote them can
    use them (and a --no-incremental build has none).  FPC links the compiled
    units themselves. }
  FromSource := TUtils.GetCompilerBackend().CompilesDependenciesFromSource();
  SourceDir := TUtils.NormalizePath(Config.BuildConfig.SourceDirectory);

  Repo := TLocalRepository.Create();
  try
    PPUCount := Repo.CountFiles(UnitsDir, '*.ppu');
    OCount := Repo.CountFiles(UnitsDir, '*.o');
    if FromSource then
    begin
      SourceCount := Repo.CountFilesRecursive(SourceDir, '*.pas');
      if SourceCount = 0 then
      begin
        TUtils.LogError('No source units (.pas) found in: ' + SourceDir);
        Result := 1;
        Exit;
      end;
      TUtils.LogInfo('Found ' + IntToStr(SourceCount) + ' source unit(s) and ' +
                     IntToStr(OCount) + ' cached object file(s)');
    end
    else
    begin
      if PPUCount = 0 then
      begin
        TUtils.LogError('No compiled units (.ppu) found in: ' + UnitsDir);
        Result := 1;
        Exit;
      end;
      TUtils.LogInfo('Found ' + IntToStr(PPUCount) + ' unit(s) and ' +
                     IntToStr(OCount) + ' object file(s)');
    end;

    try
      Repo.EnsureDirectoryStructure(Config.Name, Config.Version, TargetId);
    except
      on E: Exception do
      begin
        TUtils.LogError('Failed to create repository directory: ' + E.Message);
        Result := 1;
        Exit;
      end;
    end;

    try
      Repo.CopyUnitFiles(UnitsDir, Config.Name, Config.Version, TargetId);
      TUtils.LogInfo('Copied unit files to repository');
      if FromSource then
      begin
        Repo.CopySourceTree(SourceDir, Config.Name, Config.Version, TargetId);
        TUtils.LogInfo('Copied source tree to repository');
      end;
    except
      on E: Exception do
      begin
        TUtils.LogError('Failed to copy unit files: ' + E.Message);
        Result := 1;
        Exit;
      end;
    end;

    Metadata := TArtifactMetadata.Create();
    try
      Metadata.Name := Config.Name;
      Metadata.Version := Config.Version;

      case Config.BuildConfig.ProjectType of
        ptLibrary: PackagingStr := 'library';
        ptApplication: PackagingStr := 'application';
        else PackagingStr := 'unknown';
      end;
      Metadata.Packaging := PackagingStr;

      Metadata.Compiler := TUtils.DetectCompilerName();
      Metadata.CompilerVersion := TUtils.DetectCompilerVersion();
      Metadata.TargetCPU := TUtils.DetectTargetCPU();
      Metadata.TargetOS := TUtils.DetectTargetOS();
      Metadata.Timestamp := TUtils.BuildTimestamp();

      ModNames := TStringList.Create();
      ModVersions := TStringList.Create();
      try
        if FModuleRegistry <> nil then
        begin
          try
            TProjectFlattener.ResolveModuleDependencies(Config, FModuleRegistry,
              ModNames, ModVersions);
          except
            on E: EModuleDependencyError do
            begin
              TUtils.LogError(E.Message);
              Result := 1;
              Exit;
            end;
          end;
        end
        else
          for I := 0 to Config.ModuleDependencies.Count - 1 do
          begin
            ModNames.Add(Config.ModuleDependencies[I]);
            ModVersions.Add(Config.Version);
          end;

        SetLength(DepArray, Config.Dependencies.Count + ModNames.Count);

        for I := 0 to Config.Dependencies.Count - 1 do
        begin
          DepArray[I].Name := Config.Dependencies[I].Name;
          DepArray[I].Version := Config.Dependencies[I].Version;
        end;

        for I := 0 to ModNames.Count - 1 do
        begin
          DepArray[Config.Dependencies.Count + I].Name := ModNames[I];
          DepArray[Config.Dependencies.Count + I].Version := ModVersions[I];
        end;
      finally
        ModVersions.Free();
        ModNames.Free();
      end;

      Metadata.Dependencies := DepArray;

      try
        Repo.WriteMetadata(Config.Name, Config.Version, TargetId, Metadata);
      except
        on E: Exception do
        begin
          TUtils.LogError('Failed to write metadata: ' + E.Message);
          Result := 1;
          Exit;
        end;
      end;
    finally
      Metadata.Free();
    end;

    TUtils.LogInfo('Installed ' + Config.Name + ':' + Config.Version +
                   ' [' + TargetId + ']');
    TUtils.LogInfo('  -> ' + Repo.GetArtifactPath(
                   Config.Name, Config.Version, TargetId));
  finally
    Repo.Free();
  end;
end;

function TInstallCommand.GetDependencies: TBuildCommandList;
begin
  Result := TBuildCommandList.Create();
  { An application is not installed, so there is nothing to compile for it. }
  if Config.BuildConfig.ProjectType = ptApplication then
    Exit;
  try
    // install depends on: compile (which itself depends on process-resources)
    Result.Add(TCompileCommand.Create(Config, ProfileIds));
  except
    Result.Free();
    raise;
  end;
end;

end.
