{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Utils;

interface

uses
  Classes, SysUtils, StrUtils, Generics.Collections, DateUtils,
  IO.Files, IO.Process, Compression.Zip,
  PasBuild.Types,
  PasBuild.Compiler.Backend,
  PasBuild.Utils.Console;

type
  { Called with each piece of a child process's output as it arrives. }
  TOutputChunk = reference to procedure(const AChunk: string);

  { The files of a zip archive, gathered first and written by WriteTo, as
    FPC's TZipper did: an archive with no entries is never created.  Each
    entry keeps its file's modification time (TUtils.ZipAddFile). }
  TZipBuilder = class
  private
    FDiskPaths: TList<string>;
    FArchiveNames: TList<string>;
  public
    constructor Create;
    { Add the file ADiskPath as AArchiveName. }
    procedure Add(const ADiskPath, AArchiveName: string);
    function Count(): Int;
    procedure WriteTo(const AArchivePath: string);
  end;

  { Utility functions for file operations and process execution }
  TUtils = class
  private
    static var FFPCExecutable: string;
    static var FQuietMode: Boolean;
    static var FBackend: TCompilerBackend;
    static var FSourceDateEpoch: string;
    static var FSourceDateEpochSet: Boolean;
    { Unknown profiles noted this run, in order of first sighting, and for
      each (same index) the projects it was missing from. }
    static var FUnknownProfileIds: TStringList;
    static var FUnknownProfileProjects: TList<TStringList>;
    { The message of the last line logged, so a separator is not doubled. }
    static var FLastLogMessage: string;
  public
    static property QuietMode: Boolean read FQuietMode write FQuietMode;
    { Compiler backend — set once at startup by PasBuild.pas via the factory. }
    static procedure SetCompilerBackend(ABackend: TCompilerBackend);
    static function GetCompilerBackend(): TCompilerBackend;
    { Legacy accessors — delegate to the active backend. }
    static procedure SetFPCExecutable(const APath: string);
    static function GetFPCExecutable(): string;
    { Path normalization }
    static function NormalizePath(const APath: string): string;
    static function IsModuleRootRelativePath(const APath: string): Boolean;

    { Directory and file operations }
    static function VerifyDirectoryLayout(const AProjectRoot: string): Boolean; overload;
    static function VerifyDirectoryLayout(const AProjectRoot: string; const ASourceDirectory: string): Boolean; overload;
    static function ScanForUnitPaths(const ABaseDir: string): TStringList;
    static function ScanForIncludePaths(const ABaseDir: string): TStringList;
    static function ScanForUnitPathsFiltered(const ABaseDir: string; AConditionalPaths: TConditionalPathList; AActiveDefines: TStringList): TStringList;
    static function ScanForIncludePathsFiltered(const ABaseDir: string; AConditionalPaths: TConditionalPathList; AActiveDefines: TStringList): TStringList;
    static function DirectoryContainsIncludeFiles(const ADirectory: string): Boolean;

    { Condition evaluation }
    static function IsConditionMet(const ACondition: string; AActiveDefines: TStringList): Boolean;

    { Process execution.  A command string runs through the shell (/bin/sh -c,
      or cmd.exe /c on Windows); standard output and error are read as they
      arrive, together. }
    static function ExecuteProcess(const ACommand: string; AShowOutput: Boolean): Int;
    static function ExecuteProcessWithCapture(const ACommand: string; out AOutput: string): Int;
    static function ExecuteProcessWithLog(const ACommand: string; const ALogFile: string; AShowErrors: Boolean): Int;
    { Run an executable with an argument array in a given working directory,
      capturing combined stdout/stderr. No shell is involved, so arguments
      and paths need no quoting and cannot be used for command injection.
      AExtraEnv ('NAME=value' entries) overrides/extends the inherited
      environment. }
    static function ExecuteProcessInDirWithCapture(const AExecutable: string;
      const AArgs: array of string; const AWorkDir: string;
      out AOutput: string; AExtraEnv: TStringList = nil): Int;
    { Run AExecutable with AArgs in AWorkDir ('' = the current one), handing
      each piece of output (standard output and error) to AOnOutput, and
      return its exit code (128 + the signal for a child a signal ended, as
      a shell reports it).  AEnv: nil inherits the environment, else
      'NAME=value' entries added to it.  Raises EProcessStartError when the
      program cannot be started. }
    static function RunProcess(const AExecutable: string; AArgs: TList<string>;
      const AWorkDir: string; AEnv: TStringList; AOnOutput: TOutputChunk): Int;
    { Run AExecutable with AArgs (no shell) to ask it something, such as a
      compiler's version: its exit code, with standard output and error in
      AOutput.  A program that cannot be started is an answer, not an
      error: AStarted is False, AOutput '' and the result 127 (as a shell
      reports a missing command), and nothing is logged. }
    static function ProbeProcess(const AExecutable: string; const AArgs: array of string;
      out AOutput: string; out AStarted: Boolean): Int;
    { The program and arguments that run ACommand.  On POSIX that is
      /bin/sh -c ACommand.  On Windows the program is started directly with
      ACommand split by SplitCommandLine: cmd.exe /c cannot be used, as
      CreateProcess quoting escapes the double quotes inside ACommand, which
      cmd.exe passes on as they are, so a quoted path with a space reached
      the compiler as two broken arguments. }
    static procedure ShellCommand(const ACommand: string; out AExecutable: string; AArgs: TList<string>);
    { ACommand split into its program and arguments, the inverse of building
      it with QuotePath: whitespace separates arguments except inside double
      quotes, and the quotes are removed.  Backslashes are ordinary
      characters (they are Windows path separators). }
    static function SplitCommandLine(const ACommand: string): TList<string>;
    { The last ACount non-blank lines of AText; caller frees the list. }
    static function TailLines(const AText: string; ACount: Int): TStringList;
    { Absolute path of the running pasbuild binary (safe against relative
      argv[0] and a later working-directory change). }
    static function GetSelfExePath(): string;
    { Absolute path for an argv[0] value: a bare name (no directory part,
      as when launched via PATH) is looked up in ASearchPath; anything
      else, or a name not found there, is expanded against the cwd. }
    static function ResolveArgv0(const AArg0, ASearchPath: string): string;
    { AName looked up in the directories of ASearchPath (separated by
      PathSeparator; on Windows NAME.exe is tried too); '' when absent. }
    static function SearchPath(const AName, ASearchPath: string): string;
    { APath relative to the directory ABaseDir (both absolute); APath itself
      when it is not below ABaseDir. }
    static function ExtractRelativePath(const ABaseDir, APath: string): string;

    { Package identifier validation — names/versions feed filesystem paths,
      registry URLs and subprocess arguments }
    static function IsValidPackageName(const AName: string): Boolean;
    static function IsValidPackageVersion(const AVersion: string): Boolean;

    { Numeric component-wise version comparison: negative when A < B,
      zero when equal, positive when A > B. Missing components count as 0,
      non-numeric suffixes are ignored. }
    static function CompareVersions(const AVersionA, AVersionB: string): Int;
    { Why the compiler ACompiler at version AVersion cannot build the
      project AProject, given the compilers it declares (ARequirements):
      '' when it can.  Nothing declared means any compiler; names compare
      without regard to case; a pre-release (0.16.0-SNAPSHOT) meets its own
      version's minimum, as CompareVersions ignores suffixes; and an
      unknown AVersion ('') is not held against the compiler. }
    static function CompilerSupportError(const ARequirements: TCompilerRequirementArray;
      const ACompiler, AVersion, AProject: string): string;
    { Why a registry package APackage ('name:version'), which needs ACompiler
      AMinimum or later, cannot be built with the AFound version of it: ''
      when it can (or AMinimum is ''); a found version of '' means the
      compiler could not be run to report one. }
    static function PackageCompilerVersionError(
      const APackage, ACompiler, AMinimum, AFound: string): string;
    { Why the project AProject cannot be built: the compiler ACompiler (its
      kind, or the executable it was told to use) could not be started. }
    static function CompilerNotFoundError(const ACompiler, AProject: string): string;

    { Cross-process remote-resolve stack (comma-separated name:version
      entries carried in the PASBUILD_RESOLVE_STACK environment variable)
      used to detect dependency cycles across pasbuild subprocesses }
    static function ResolveStackContains(const AStack, AEntry: string): Boolean;
    static function AppendToResolveStack(const AStack, AEntry: string): string;

    { Compiler detection — delegate to the active backend. }
    static function DetectCompilerVersion(): string;
    static function DetectCompilerName(): string;
    static function DetectTargetCPU(): string;
    static function DetectTargetOS(): string;
    static function GetTargetQuadruplet(): string;
    static function GetPackagePlatformSuffix(): string;
    static function IsCompilerAvailable(): Boolean;

    { Path utilities }
    { Give APath's owner, group and others execute permission (chmod +x),
      without a shell.  Nothing on Windows, which has no execute bits. }
    static procedure MakeExecutable(const APath: string);
    static function QuotePath(const APath: string): string;

    { XML utilities }
    static function XmlEscapeText(const AText: string): string;

    { Platform utilities }
    static function GetPlatformExecutableSuffix(): string;

    { SOURCE_DATE_EPOCH (https://reproducible-builds.org/docs/source-date-epoch/):
      seconds since 1970-01-01T00:00:00Z.  When set, every time PasBuild
      writes into build output is that time, in UTC, so rebuilding the same
      sources gives the same output.  SourceDateEpoch is the environment
      variable's value, '' when unset; SetSourceDateEpoch replaces it
      (Blaise has no setenv, so the tests use it). }
    static function SourceDateEpoch(): string;
    static procedure SetSourceDateEpoch(const AValue: string);
    { AValue is decimal digits only, in the range TInstant can hold. }
    static function IsValidSourceDateEpoch(const AValue: string): Boolean;

    { The build time: SOURCE_DATE_EPOCH in UTC when set, else the local
      time now, as 'yyyy-mm-dd', 'hh:nn:ss' and 'yyyy-mm-ddThh:nn:ss'.
      They raise EConvertError when SOURCE_DATE_EPOCH is not valid. }
    static function BuildDateTime(): DateUtils.TDateTime;
    static function BuildDateStamp(): string;
    static function BuildTimeOfDay(): string;
    static function BuildTimestamp(): string;

    { The time a zip entry records for a file modified at AModifiedMillis
      (Unix milliseconds): the local time, or, when SOURCE_DATE_EPOCH is
      set, the earlier of the file's time and the epoch, in UTC. }
    static function ZipEntryTime(AModifiedMillis: Int64): DateUtils.TDateTime;

    { The local year now; and the UTC time now as 'yyyy-mm-ddThh:nn:ssZ'. }
    static function CurrentYear(): string;
    static function UtcTimestamp(): string;

    { Logging helpers }
    static procedure LogInfo(const AMessage: string);
    static procedure LogError(const AMessage: string);
    static procedure LogWarning(const AMessage: string);
    static procedure LogTag(const ATag: string; const AMessage: string; AToStdErr: Boolean = False);
    static procedure LogSeparator();

    { Unknown profiles.  Asking for a profile a project does not define is a
      warning, not an error (a module may lack a profile its siblings have),
      but the warning scrolls away among the compiler output (GH #19).  Each
      one is noted as it is met and repeated once the goal has finished. }
    static procedure NoteUnknownProfile(const AProfileId, AProjectName: string);
    { One line per unknown profile, naming the projects it was missing from;
      empty when every requested profile was found. }
    static function UnknownProfileSummary(): TStringList;
    { Logs UnknownProfileSummary as warnings, under a separator. }
    static procedure LogUnknownProfiles();
    static procedure ClearUnknownProfiles();

    { Cache directory helpers }
    static function GetCacheRoot(): string;
    static function GetDownloadCacheDir(): string;
    static function GetBuildCacheDir(): string;
    static function EnsureCacheDir(const ASubDir: string): string;

    { Build status tracking }
    static function CreateStatusDirectory(const AGoalName: string): string;
    static function CollectSourceFiles(const ABaseDir: string): TStringList;
    static function CollectIncludeFiles(const ABaseDir: string): TStringList;
    static procedure WriteListFile(const AFilePath: string; AList: TStringList);

    { Write a file that every build generates.  One that already holds
      AContent keeps its modification time, so that what is made from it
      stays up to date.  Raises as WriteFile does. }
    static procedure WriteFileIfDifferent(const APath, AContent: string);
    { Copy ASource over ATarget unless that is a file with the same content
      and permissions.  Raises as CopyFile does. }
    static procedure CopyFileIfDifferent(const ASource, ATarget: string);

    { The file that running AName starts: AName when it has a directory,
      else the first on the PATH.  AName when there is none. }
    static function ExecutableOnPath(const AName: string): string;

    { The current directory without a trailing separator (except for a
      root), as FPC's GetCurrentDir gives it; Blaise's ends in one. }
    static function CurrentDir(): string;

    { A line read from standard input, without its line break; '' at end
      of input.  (Blaise has no console ReadLn yet: docs/blaise-port.adoc.) }
    static function ReadConsoleLine(): string;

    { Delete the file APath; True when it is gone afterwards. }
    static function TryDeleteFile(const APath: string): Boolean;

    { The names in ADir of its sub-folders (AFolders) or of its other
      entries, sorted; links count as what they point to.  Empty when
      ADir cannot be read.  Caller owns the list. }
    static function ListNames(const ADir: string; AFolders: Boolean): TStringList;

    { Add the file ADiskPath to AZip as AArchiveName ('/' separators), with
      the file's own modification time (ZipEntryTime), so unchanged sources
      give a byte-identical archive. }
    static procedure ZipAddFile(AZip: TZipWriter; const AArchiveName, ADiskPath: string);
  end;

implementation

{ The entries of ADir that are folders (following links), skipping '.',
  '..', version-control folders and names starting with 'backup'. }
function ScanSubDirs(const ADir: string): TStringList;
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  Path: string;
begin
  Result := TStringList.Create();
  try
    Entries := ListDirectory(ADir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    if (E.Name = '.') or (E.Name = '..') or (E.Name = '.git') or (E.Name = '.svn') or
       StartsStr('backup', E.Name) then
      Continue;
    Path := IncludeTrailingPathDelimiter(ADir) + E.Name;
    if (E.Kind = fkDirectory) or ((E.Kind = fkSymlink) and (GetFileKind(Path, True) = fkDirectory)) then
      Result.Add(Path);
  end;
end;

{ The regular files of ADir (following links) whose lower-cased name ends
  with one of AExtensions. }
procedure AddFilesWithExtensions(const ADir: string; const AExtensions: array of string; AList: TStringList);
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  Path, Lower, Ext: string;
begin
  try
    Entries := ListDirectory(ADir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    Path := IncludeTrailingPathDelimiter(ADir) + E.Name;
    if (E.Kind = fkDirectory) or ((E.Kind = fkSymlink) and (GetFileKind(Path, True) <> fkFile)) then
      Continue;
    Lower := LowerCase(E.Name);
    for Ext in AExtensions do
      if EndsStr(Ext, Lower) then
      begin
        AList.Add(Path);
        Break;
      end;
  end;
end;

procedure RecursiveScanDirs(const ADir: string; AList: TStringList);
var
  Subs: TStringList;
  I: Int;
begin
  Subs := ScanSubDirs(ADir);
  for I := 0 to Subs.Count - 1 do
  begin
    AList.Add(Subs[I]);
    RecursiveScanDirs(Subs[I], AList);
  end;
end;

function IsAlnumByte(B: Int): Boolean;
begin
  Result := ((B >= Ord('a')) and (B <= Ord('z'))) or ((B >= Ord('A')) and (B <= Ord('Z'))) or
    ((B >= Ord('0')) and (B <= Ord('9')));
end;

function IsDigitByte(B: Int): Boolean;
begin
  Result := (B >= Ord('0')) and (B <= Ord('9'));
end;

{ A path with '/' for every separator, for prefix comparisons. }
function ForwardSlashes(const APath: string): string;
begin
  Result := ReplaceAll(APath, '\', '/');
end;

{ TUtils }

static procedure TUtils.SetCompilerBackend(ABackend: TCompilerBackend);
begin
  FBackend := ABackend;
end;

static function TUtils.GetCompilerBackend(): TCompilerBackend;
begin
  if FBackend = nil then
    raise Exception.Create('No compiler backend configured');
  Result := FBackend;
end;

static procedure TUtils.SetFPCExecutable(const APath: string);
begin
  FFPCExecutable := APath;
end;

static function TUtils.GetFPCExecutable(): string;
begin
  if FBackend <> nil then
    Result := FBackend.Executable
  else if FFPCExecutable <> '' then
    Result := FFPCExecutable
  else
    Result := 'fpc';
end;

static function TUtils.NormalizePath(const APath: string): string;
begin
  // project.xml always uses / (Maven convention); convert to the platform's
  // directory separator
  Result := ReplaceAll(APath, '/', DirectorySeparator);
end;

static function TUtils.IsModuleRootRelativePath(const APath: string): Boolean;
begin
  // Paths starting with ../ or ./ are relative to the module root (the directory
  // containing project.xml), not to the source directory.
  Result := StartsStr('../', APath) or StartsStr('./', APath);
end;

static function TUtils.VerifyDirectoryLayout(const AProjectRoot: string): Boolean;
begin
  Result := VerifyDirectoryLayout(AProjectRoot, 'src/main/pascal');
end;

static function TUtils.VerifyDirectoryLayout(const AProjectRoot: string; const ASourceDirectory: string): Boolean;
var
  SourceDir: string;
begin
  Result := False;
  SourceDir := IncludeTrailingPathDelimiter(AProjectRoot) + NormalizePath(ASourceDirectory);
  if not DirectoryExists(SourceDir) then
  begin
    LogError('Source directory not found: ' + ASourceDirectory + '/');
    Exit;
  end;
  Result := True;
end;

static function TUtils.ScanForUnitPaths(const ABaseDir: string): TStringList;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;
  RecursiveScanDirs(ExcludeTrailingPathDelimiter(ABaseDir), Result);
end;

static function TUtils.ScanForIncludePaths(const ABaseDir: string): TStringList;
var
  UnitPaths: TStringList;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;

  if DirectoryContainsIncludeFiles(ABaseDir) then
    Result.Add(ABaseDir);

  UnitPaths := ScanForUnitPaths(ABaseDir);
  for I := 0 to UnitPaths.Count - 1 do
    if DirectoryContainsIncludeFiles(UnitPaths[I]) then
      Result.Add(UnitPaths[I]);
end;

static procedure TUtils.ShellCommand(const ACommand: string; out AExecutable: string; AArgs: TList<string>);
{$IFDEF WINDOWS}
var
  Parts: TList<string>;
  I: Int;
{$ENDIF}
begin
  {$IFDEF WINDOWS}
  Parts := SplitCommandLine(ACommand);
  AExecutable := '';
  if Parts.Count > 0 then
    AExecutable := Parts[0];
  for I := 1 to Parts.Count - 1 do
    AArgs.Add(Parts[I]);
  {$ELSE}
  AExecutable := '/bin/sh';
  AArgs.Add('-c');
  AArgs.Add(ACommand);
  {$ENDIF}
end;

static function TUtils.SplitCommandLine(const ACommand: string): TList<string>;
var
  I, SegStart: Int;
  C: Byte;
  Current: string;
  InArg, InQuote: Boolean;
begin
  Result := TList<string>.Create();
  Current := '';
  InArg := False;
  InQuote := False;
  { Text from SegStart up to the current byte is not yet in Current.  The
    delimiters are ASCII, so copying whole runs keeps UTF-8 intact. }
  SegStart := 0;
  for I := 0 to Length(ACommand) - 1 do
  begin
    C := ACommand[I];
    if C = Ord('"') then
    begin
      Current := Current + Copy(ACommand, SegStart, I - SegStart);
      SegStart := I + 1;
      InQuote := not InQuote;
      InArg := True;
    end
    else if ((C = Ord(' ')) or (C = 9)) and not InQuote then
    begin
      Current := Current + Copy(ACommand, SegStart, I - SegStart);
      SegStart := I + 1;
      if InArg then
        Result.Add(Current);
      Current := '';
      InArg := False;
    end
    else
      InArg := True;
  end;
  Current := Current + Copy(ACommand, SegStart, Length(ACommand) - SegStart);
  if InArg then
    Result.Add(Current);
end;

static function TUtils.RunProcess(const AExecutable: string; AArgs: TList<string>;
  const AWorkDir: string; AEnv: TStringList; AOnOutput: TOutputChunk): Int;
var
  P: TSubprocess;
  I, Eq: Int;
  Output, Error: string;
begin
  P := TSubprocess.Create(AExecutable);
  for I := 0 to AArgs.Count - 1 do
    P.Args.Add(AArgs[I]);
  if AWorkDir <> '' then
    P.WorkingDirectory := AWorkDir;
  if (AEnv <> nil) and (AEnv.Count > 0) then
    for I := 0 to AEnv.Count - 1 do
    begin
      Eq := Pos('=', AEnv[I]);
      if Eq > 0 then
        P.Environment[Copy(AEnv[I], 0, Eq)] := Copy(AEnv[I], Eq + 1, Length(AEnv[I]) - Eq - 1);
    end;
  P.Start();
  P.CloseInput();
  while P.Read(-1, Output, Error) do
  begin
    if (Output <> '') and Assigned(AOnOutput) then
      AOnOutput(Output);
    if (Error <> '') and Assigned(AOnOutput) then
      AOnOutput(Error);
  end;
  Result := P.WaitForExit();
end;

static function TUtils.ExecuteProcess(const ACommand: string; AShowOutput: Boolean): Int;
var
  Exe: string;
  Args: TList<string>;
begin
  Args := TList<string>.Create();
  ShellCommand(ACommand, Exe, Args);
  try
    Result := RunProcess(Exe, Args, '', nil,
      procedure(const AChunk: string)
      begin
        if AShowOutput then
          Write(AChunk);
      end);
  except
    on E: Exception do
    begin
      LogError('Failed to execute: ' + ACommand);
      LogError('Error: ' + E.Message);
      Result := 1;
    end;
  end;
end;

static function TUtils.ExecuteProcessWithCapture(const ACommand: string; out AOutput: string): Int;
var
  Exe, Captured: string;
  Args: TList<string>;
begin
  AOutput := '';
  Captured := '';
  Args := TList<string>.Create();
  ShellCommand(ACommand, Exe, Args);
  try
    Result := RunProcess(Exe, Args, '', nil,
      procedure(const AChunk: string)
      begin
        Captured := Captured + AChunk;
      end);
    AOutput := Captured;
  except
    on E: Exception do
    begin
      LogError('Failed to execute: ' + ACommand);
      LogError('Error: ' + E.Message);
      Result := 1;
    end;
  end;
end;

static function TUtils.ProbeProcess(const AExecutable: string; const AArgs: array of string;
  out AOutput: string; out AStarted: Boolean): Int;
var
  Args: TList<string>;
  I: Int;
  Captured: string;
begin
  AOutput := '';
  AStarted := True;
  Captured := '';
  Args := TList<string>.Create();
  for I := Low(AArgs) to High(AArgs) do
    Args.Add(AArgs[I]);
  try
    Result := RunProcess(AExecutable, Args, '', nil,
      procedure(const AChunk: string)
      begin
        Captured := Captured + AChunk;
      end);
    AOutput := Captured;
  except
    on E: EProcessStartError do
    begin
      AStarted := False;
      Result := 127;
    end;
  end;
end;

static function TUtils.ExecuteProcessInDirWithCapture(const AExecutable: string;
  const AArgs: array of string; const AWorkDir: string;
  out AOutput: string; AExtraEnv: TStringList = nil): Int;
var
  Args: TList<string>;
  I: Int;
  Captured: string;
begin
  AOutput := '';
  Captured := '';
  Args := TList<string>.Create();
  for I := Low(AArgs) to High(AArgs) do
    Args.Add(AArgs[I]);
  try
    Result := RunProcess(AExecutable, Args, AWorkDir, AExtraEnv,
      procedure(const AChunk: string)
      begin
        Captured := Captured + AChunk;
      end);
    AOutput := Captured;
  except
    on E: Exception do
    begin
      LogError('Failed to execute: ' + AExecutable);
      LogError('Error: ' + E.Message);
      Result := 1;
    end;
  end;
end;

static function TUtils.GetSelfExePath(): string;
{$IFDEF LINUX}
var
  LinkTarget: string;
{$ENDIF}
begin
  {$IFDEF LINUX}
  LinkTarget := '';
  try
    LinkTarget := ReadSymlink('/proc/self/exe');
  except
    LinkTarget := '';
  end;
  if LinkTarget <> '' then
    Exit(LinkTarget);
  {$ENDIF}
  { ParamStr(0) may be the raw argv[0]: a bare name when the binary was
    launched via PATH }
  Result := ResolveArgv0(ParamStr(0), GetEnvironmentVariable('PATH'));
end;

static function TUtils.SearchPath(const AName, ASearchPath: string): string;
var
  Dirs: TStringList;
  I: Int;
  Candidate: string;
begin
  Result := '';
  if AName = '' then
    Exit;
  Dirs := TStringList.Create();
  Dirs.Text := ReplaceAll(ASearchPath, PathSeparator, LineEnding);
  for I := 0 to Dirs.Count - 1 do
  begin
    if Dirs[I] = '' then
      Continue;
    Candidate := IncludeTrailingPathDelimiter(Dirs[I]) + AName;
    if FileExists(Candidate) then
      Exit(Candidate);
    {$IFDEF WINDOWS}
    if FileExists(Candidate + '.exe') then
      Exit(Candidate + '.exe');
    {$ENDIF}
  end;
end;

static function TUtils.ResolveArgv0(const AArg0, ASearchPath: string): string;
begin
  Result := '';
  if (ExtractFilePath(AArg0) = '') and (AArg0 <> '') then
    Result := SearchPath(AArg0, ASearchPath);
  if Result = '' then
    Result := AArg0;
  Result := ExpandFileName(Result);
end;

static function TUtils.ExtractRelativePath(const ABaseDir, APath: string): string;
var
  Base: string;
begin
  Base := IncludeTrailingPathDelimiter(ABaseDir);
  if StartsStr(Base, APath) then
    Result := Copy(APath, Length(Base), Length(APath) - Length(Base))
  else if APath = ExcludeTrailingPathDelimiter(Base) then
    Result := ''
  else
    Result := APath;
end;

static function TUtils.IsValidPackageName(const AName: string): Boolean;
var
  I: Int;
  B: Int;
begin
  Result := False;
  if AName = '' then
    Exit;
  // First character must be alphanumeric: forbids leading '.', '-'
  // (hidden files, traversal, option injection)
  if not IsAlnumByte(AName[0]) then
    Exit;
  for I := 1 to Length(AName) - 1 do
  begin
    B := AName[I];
    if not (IsAlnumByte(B) or (B = Ord('.')) or (B = Ord('-')) or (B = Ord('_'))) then
      Exit;
  end;
  Result := True;
end;

static function TUtils.IsValidPackageVersion(const AVersion: string): Boolean;
var
  I: Int;
  B: Int;
begin
  Result := False;
  if AVersion = '' then
    Exit;
  if not IsDigitByte(AVersion[0]) then
    Exit;
  for I := 1 to Length(AVersion) - 1 do
  begin
    B := AVersion[I];
    if not (IsAlnumByte(B) or (B = Ord('.')) or (B = Ord('-')) or (B = Ord('_')) or (B = Ord('+'))) then
      Exit;
  end;
  Result := True;
end;

static function TUtils.CompareVersions(const AVersionA, AVersionB: string): Int;

  { Next numeric component from AVersion starting at APos (0-based).
    Stops at '.' or any non-digit; advances APos past the separator. }
  function NextComponent(const AVersion: string; var APos: Int): Int;
  begin
    Result := 0;
    while (APos < Length(AVersion)) and IsDigitByte(AVersion[APos]) do
    begin
      Result := Result * 10 + (AVersion[APos] - Ord('0'));
      APos := APos + 1;
    end;
    // Skip everything up to and including the next dot (ignores
    // pre-release/build suffixes like '-rc.1')
    while (APos < Length(AVersion)) and (AVersion[APos] <> Ord('.')) do
      APos := APos + 1;
    if APos < Length(AVersion) then
      APos := APos + 1;
  end;

var
  PosA, PosB, CompA, CompB: Int;
begin
  PosA := 0;
  PosB := 0;
  while (PosA < Length(AVersionA)) or (PosB < Length(AVersionB)) do
  begin
    CompA := NextComponent(AVersionA, PosA);
    CompB := NextComponent(AVersionB, PosB);
    if CompA <> CompB then
      Exit(CompA - CompB);
  end;
  Result := 0;
end;

static function TUtils.CompilerSupportError(const ARequirements: TCompilerRequirementArray;
  const ACompiler, AVersion, AProject: string): string;
var
  I: Int;
  Listed: string;
begin
  Result := '';
  if Length(ARequirements) = 0 then
    Exit;
  for I := 0 to High(ARequirements) do
    if ARequirements[I].Name = LowerCase(ACompiler) then
    begin
      if (ARequirements[I].MinimumVersion <> '') and (AVersion <> '') and
         (CompareVersions(AVersion, ARequirements[I].MinimumVersion) < 0) then
        Result := Format('%s requires %s %s or later, but this is %s %s',
          [AProject, ARequirements[I].Name, ARequirements[I].MinimumVersion,
           LowerCase(ACompiler), AVersion]);
      Exit;
    end;
  Listed := '';
  for I := 0 to High(ARequirements) do
  begin
    if Listed <> '' then
      Listed := Listed + ', ';
    if ARequirements[I].MinimumVersion <> '' then
      Listed := Listed + ARequirements[I].Name + ' ' + ARequirements[I].MinimumVersion + ' or later'
    else
      Listed := Listed + ARequirements[I].Name;
  end;
  Result := Format('%s cannot be built with %s: it declares %s (<compilers> in project.xml)',
    [AProject, LowerCase(ACompiler), Listed]);
end;

static function TUtils.PackageCompilerVersionError(
  const APackage, ACompiler, AMinimum, AFound: string): string;
begin
  Result := '';
  if AMinimum = '' then
    Exit;
  if AFound = '' then
    Result := Format('Package "%s" requires %s %s or later, but %s could not be run ' +
      'to report its version: install it and put it on the PATH, or give its path ' +
      'in ~/.pasbuild/settings.xml (<compilers>) or with --compiler',
      [APackage, ACompiler, AMinimum, ACompiler])
  else if CompareVersions(AFound, AMinimum) < 0 then
    Result := Format('Package "%s" requires %s %s or later, but this is %s %s',
      [APackage, ACompiler, AMinimum, ACompiler, AFound]);
end;

static function TUtils.CompilerNotFoundError(const ACompiler, AProject: string): string;
begin
  Result := Format('%s needs %s, but %s could not be started: install it and put it ' +
    'on the PATH, or give its path in ~/.pasbuild/settings.xml (<compilers>), ' +
    'in PASBUILD_COMPILER or with --compiler',
    [AProject, ACompiler, ACompiler]);
end;

static function TUtils.ResolveStackContains(const AStack, AEntry: string): Boolean;
var
  Parts: TStringList;
begin
  Result := False;
  if (AStack = '') or (AEntry = '') then
    Exit;
  Parts := TStringList.Create();
  Parts.Text := ReplaceAll(AStack, ',', LineEnding);
  Result := Parts.IndexOf(AEntry) >= 0;
end;

static function TUtils.AppendToResolveStack(const AStack, AEntry: string): string;
begin
  if AStack = '' then
    Result := AEntry
  else
    Result := AStack + ',' + AEntry;
end;

static function TUtils.TailLines(const AText: string; ACount: Int): TStringList;
var
  AllLines: TStringList;
  I: Int;
begin
  Result := TStringList.Create();
  AllLines := TStringList.Create();
  AllLines.Text := AText;
  I := AllLines.Count - 1;
  while (I >= 0) and (Result.Count < ACount) do
  begin
    if Trim(AllLines[I]) <> '' then
      Result.Insert(0, TrimRight(AllLines[I]));
    I := I - 1;
  end;
end;

static function TUtils.ExecuteProcessWithLog(const ACommand: string; const ALogFile: string; AShowErrors: Boolean): Int;
const
  FailureTailLines = 20;
var
  Exe, FullOutput, Pending, Line: string;
  Args: TList<string>;
  ErrorsShown: Boolean;
  TailList: TStringList;
  I, NL: Int;
begin
  FullOutput := '';
  Pending := '';
  ErrorsShown := False;
  Args := TList<string>.Create();
  ShellCommand(ACommand, Exe, Args);
  try
    Result := RunProcess(Exe, Args, '', nil,
      procedure(const AChunk: string)
      begin
        FullOutput := FullOutput + AChunk;
        if not AShowErrors then
          Exit;
        // Show error lines on the console as they complete
        Pending := Pending + AChunk;
        NL := Pos(#10, Pending);
        while NL >= 0 do
        begin
          Line := TrimRight(Copy(Pending, 0, NL));
          Pending := Copy(Pending, NL + 1, Length(Pending) - NL - 1);
          if (Pos('Error:', Line) >= 0) or (Pos('Fatal:', Line) >= 0) then
          begin
            TUtils.LogError(Line);
            ErrorsShown := True;
          end;
          NL := Pos(#10, Pending);
        end;
      end);
  except
    on E: Exception do
    begin
      LogError('Failed to execute: ' + ACommand);
      LogError('Error: ' + E.Message);
      Result := 1;
    end;
  end;

  // The build command heads the log, then everything the compiler wrote
  try
    WriteFile(ALogFile, '# Build command:' + LineEnding + ACommand + LineEnding + LineEnding + FullOutput);
  except
    on E: Exception do
      LogWarning('Failed to write log file ' + ALogFile + ': ' + E.Message);
  end;

  // A failure that printed no line the filter recognises (Blaise diagnostics
  // have no 'Error:' prefix) shows the end of the output rather than leaving
  // only an exit code on the console
  if AShowErrors and (Result <> 0) and not ErrorsShown then
  begin
    TailList := TailLines(FullOutput, FailureTailLines);
    if TailList.Count > 0 then
    begin
      LogError('Compiler output (last ' + IntToStr(TailList.Count) + ' lines):');
      for I := 0 to TailList.Count - 1 do
        LogError('  ' + TailList[I]);
    end;
  end;
end;

static function TUtils.DetectCompilerVersion(): string;
begin
  Result := GetCompilerBackend().GetVersion();
end;

static function TUtils.DetectCompilerName(): string;
begin
  Result := LowerCase(GetCompilerBackend().Name());
end;

static function TUtils.DetectTargetCPU(): string;
begin
  Result := GetCompilerBackend().GetTargetCPU();
end;

static function TUtils.DetectTargetOS(): string;
begin
  Result := GetCompilerBackend().GetTargetOS();
end;

static function TUtils.GetTargetQuadruplet(): string;
begin
  Result := DetectCompilerName() + '-' + DetectTargetCPU() + '-' +
            DetectTargetOS() + '-' + DetectCompilerVersion();
end;

static function TUtils.GetPackagePlatformSuffix(): string;
begin
  Result := DetectTargetCPU() + '-' + DetectTargetOS();
end;

static function TUtils.IsCompilerAvailable(): Boolean;
begin
  Result := GetCompilerBackend().GetVersion() <> '';
end;

static procedure TUtils.MakeExecutable(const APath: string);
begin
  {$IFDEF UNIX}
  SetPermissions(APath, GetPermissions(APath) or &111);
  {$ENDIF}
end;

static function TUtils.QuotePath(const APath: string): string;
begin
  if (APath <> '') and (Pos(' ', APath) >= 0) then
    Result := '"' + APath + '"'
  else
    Result := APath;
end;

static function TUtils.XmlEscapeText(const AText: string): string;
begin
  Result := ReplaceAll(AText, '&', '&amp;');
  Result := ReplaceAll(Result, '<', '&lt;');
  Result := ReplaceAll(Result, '>', '&gt;');
end;

static function TUtils.GetPlatformExecutableSuffix(): string;
begin
  {$IFDEF WINDOWS}
  Result := '.exe';
  {$ELSE}
  Result := '';
  {$ENDIF}
end;

static function TUtils.SourceDateEpoch(): string;
begin
  if not FSourceDateEpochSet then
  begin
    FSourceDateEpoch := GetEnvironmentVariable('SOURCE_DATE_EPOCH');
    FSourceDateEpochSet := True;
  end;
  Result := FSourceDateEpoch;
end;

static procedure TUtils.SetSourceDateEpoch(const AValue: string);
begin
  FSourceDateEpoch := AValue;
  FSourceDateEpochSet := True;
end;

static function TUtils.IsValidSourceDateEpoch(const AValue: string): Boolean;
const
  { TInstant counts Int64 nanoseconds: up to 2262-04-11 }
  MAX_SECONDS = 9223372035;
var
  I: Int;
begin
  // At most 10 digits keeps StrToInt64 clear of overflow
  Result := (Length(AValue) > 0) and (Length(AValue) <= 10);
  for I := 0 to Length(AValue) - 1 do
    if (AValue[I] < Ord('0')) or (AValue[I] > Ord('9')) then
      Result := False;
  if Result then
    Result := StrToInt64(AValue) <= MAX_SECONDS;
end;

{ The SOURCE_DATE_EPOCH instant; raises EConvertError for an invalid value. }
function SourceDateEpochInstant(const AValue: string): TInstant;
begin
  if not TUtils.IsValidSourceDateEpoch(AValue) then
    raise EConvertError.Create('SOURCE_DATE_EPOCH must be a whole number of seconds since 1970-01-01 UTC, not "' + AValue + '"');
  Result := MakeInstantUnix(StrToInt64(AValue));
end;

static function TUtils.BuildDateTime(): DateUtils.TDateTime;
begin
  if SourceDateEpoch() = '' then
    Result := LocalNow(SystemOffset())
  else
    Result := SourceDateEpochInstant(SourceDateEpoch()).ToUtcDateTime();
end;

static function TUtils.BuildDateStamp(): string;
begin
  Result := BuildDateTime().Date.ToString();
end;

static function TUtils.BuildTimeOfDay(): string;
begin
  Result := BuildDateTime().Time.ToString();
end;

static function TUtils.BuildTimestamp(): string;
begin
  Result := BuildDateTime().ToString();
end;

static function TUtils.ZipEntryTime(AModifiedMillis: Int64): DateUtils.TDateTime;
var
  Modified, Epoch: TInstant;
begin
  Modified := MakeInstantUnixMillis(AModifiedMillis);
  if SourceDateEpoch() = '' then
    Result := Modified.ToLocalDateTime(SystemOffset())
  else
  begin
    Epoch := SourceDateEpochInstant(SourceDateEpoch());
    if Modified.IsAfter(Epoch) then
      Modified := Epoch;
    Result := Modified.ToUtcDateTime();
  end;
end;

static function TUtils.CurrentYear(): string;
begin
  Result := IntToStr(LocalNow(SystemOffset()).Date.Year);
end;

static function TUtils.UtcTimestamp(): string;
begin
  Result := LocalNow(MakeOffset(0, 0)).ToString() + 'Z';
end;

static procedure TUtils.LogInfo(const AMessage: string);
begin
  if not FQuietMode then
    LogTag('[INFO]', AMessage);
end;

static procedure TUtils.LogError(const AMessage: string);
begin
  LogTag('[ERROR]', AMessage, True);
end;

static procedure TUtils.LogWarning(const AMessage: string);
begin
  if not FQuietMode then
    LogTag('[WARNING]', AMessage);
end;

static procedure TUtils.NoteUnknownProfile(const AProfileId, AProjectName: string);
var
  I: Int;
  Projects: TStringList;
begin
  if FUnknownProfileIds = nil then
  begin
    FUnknownProfileIds := TStringList.Create();
    FUnknownProfileProjects := TList<TStringList>.Create();
  end;
  I := FUnknownProfileIds.IndexOf(AProfileId);
  if I < 0 then
  begin
    FUnknownProfileIds.Add(AProfileId);
    Projects := TStringList.Create();
    FUnknownProfileProjects.Add(Projects);
  end
  else
    Projects := FUnknownProfileProjects[I];
  if Projects.IndexOf(AProjectName) < 0 then
    Projects.Add(AProjectName);
end;

static function TUtils.UnknownProfileSummary(): TStringList;
var
  I, J: Int;
  Projects: TStringList;
  Line: string;
begin
  Result := TStringList.Create();
  if FUnknownProfileIds = nil then
    Exit;
  for I := 0 to FUnknownProfileIds.Count - 1 do
  begin
    Projects := FUnknownProfileProjects[I];
    Line := 'Profile "' + FUnknownProfileIds[I] + '" is not defined in: ';
    for J := 0 to Projects.Count - 1 do
    begin
      if J > 0 then
        Line := Line + ', ';
      Line := Line + Projects[J];
    end;
    Result.Add(Line + ' (ignored)');
  end;
end;

static procedure TUtils.LogUnknownProfiles();
var
  Line: string;
  Lines: TStringList;
begin
  Lines := UnknownProfileSummary();
  if Lines.Count = 0 then
    Exit;
  { a multi-module build already ended its reactor summary with one }
  if FLastLogMessage <> DupeString('-', 72) then
    LogSeparator();
  for Line in Lines do
    LogWarning(Line);
end;

static procedure TUtils.ClearUnknownProfiles();
begin
  FUnknownProfileIds := nil;
  FUnknownProfileProjects := nil;
end;

static procedure TUtils.LogTag(const ATag: string; const AMessage: string; AToStdErr: Boolean = False);
var
  Color: TSimpleColor;
begin
  if ATag = '[INFO]' then
    Color := scBlue
  else if ATag = '[WARNING]' then
    Color := scYellow
  else if ATag = '[ERROR]' then
    Color := scRed
  else
    Color := scWhite;
  FLastLogMessage := AMessage;
  WriteColor(Color, ATag + ' ', AToStdErr);
  if AToStdErr then
    WriteLn(StdErr, AMessage)
  else
    WriteLn(AMessage);
end;

static procedure TUtils.LogSeparator();
begin
  if not FQuietMode then
    LogInfo(DupeString('-', 72));
end;

static function TUtils.DirectoryContainsIncludeFiles(const ADirectory: string): Boolean;
var
  Found: TStringList;
begin
  Result := False;
  if not DirectoryExists(ADirectory) then
    Exit;
  Found := TStringList.Create();
  AddFilesWithExtensions(ExcludeTrailingPathDelimiter(ADirectory), ['.inc'], Found);
  Result := Found.Count > 0;
end;

static function TUtils.IsConditionMet(const ACondition: string; AActiveDefines: TStringList): Boolean;
var
  Condition: string;
begin
  // Empty condition means unconditional (always true)
  if ACondition = '' then
    Exit(True);

  Condition := UpperCase(ACondition);

  // Built-in platform defines
  if Condition = 'UNIX' then
    Result := {$IFDEF UNIX}True{$ELSE}False{$ENDIF}
  else if Condition = 'LINUX' then
    Result := {$IFDEF LINUX}True{$ELSE}False{$ENDIF}
  else if Condition = 'FREEBSD' then
    Result := {$IFDEF FREEBSD}True{$ELSE}False{$ENDIF}
  else if Condition = 'DARWIN' then
    Result := {$IFDEF DARWIN}True{$ELSE}False{$ENDIF}
  else if Condition = 'WINDOWS' then
    Result := {$IFDEF WINDOWS}True{$ELSE}False{$ENDIF}
  else if Condition = 'WIN32' then
    Result := False
  else if Condition = 'WIN64' then
    Result := {$IFDEF WINDOWS}True{$ELSE}False{$ENDIF}
  else
    // Unknown built-in define - check against active defines (global + profile)
    Result := (AActiveDefines <> nil) and (AActiveDefines.IndexOf(ACondition) >= 0);
end;

{ Whether a scanned directory (ARelativePath, relative to the base
  directory) is kept: when no conditional path covers it, or when the
  condition of any one that does holds.  A directory may be listed under
  several conditions (fpGUI lists corelib/x11 for LINUX and for FREEBSD). }
function ConditionalPathAllows(const ARelativePath: string;
  AConditionalPaths: TConditionalPathList; AActiveDefines: TStringList): Boolean;
var
  I: Int;
  Covered: Boolean;
begin
  if AConditionalPaths = nil then
    Exit(True);
  Covered := False;
  for I := 0 to AConditionalPaths.Count - 1 do
    if StartsStr(ForwardSlashes(AConditionalPaths[I].Path), ForwardSlashes(ARelativePath)) then
    begin
      if TUtils.IsConditionMet(AConditionalPaths[I].Condition, AActiveDefines) then
        Exit(True);
      Covered := True;
    end;
  Result := not Covered;
end;

static function TUtils.ScanForUnitPathsFiltered(const ABaseDir: string; AConditionalPaths: TConditionalPathList; AActiveDefines: TStringList): TStringList;
var
  AllPaths: TStringList;
  Path: string;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;

  AllPaths := ScanForUnitPaths(ABaseDir);
  for I := 0 to AllPaths.Count - 1 do
  begin
    Path := AllPaths[I];
    if ConditionalPathAllows(ExtractRelativePath(ABaseDir, Path), AConditionalPaths,
      AActiveDefines) then
      Result.Add(Path);
  end;
end;

static function TUtils.ScanForIncludePathsFiltered(const ABaseDir: string; AConditionalPaths: TConditionalPathList; AActiveDefines: TStringList): TStringList;
var
  DirList, UnitDirs: TStringList;
  Dir: string;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;

  // All directories, the base directory included
  DirList := TStringList.Create();
  DirList.Add(ExcludeTrailingPathDelimiter(ABaseDir));
  UnitDirs := ScanForUnitPaths(ABaseDir);
  DirList.AddStrings(UnitDirs);

  for I := 0 to DirList.Count - 1 do
  begin
    Dir := DirList[I];
    if not DirectoryContainsIncludeFiles(Dir) then
      Continue;
    if ConditionalPathAllows(ExtractRelativePath(ABaseDir, Dir), AConditionalPaths,
      AActiveDefines) then
      Result.Add(Dir);
  end;
end;

static function TUtils.GetCacheRoot(): string;
begin
  Result := GetUserDir() + '.pasbuild' + DirectorySeparator + 'cache';
end;

static function TUtils.GetDownloadCacheDir(): string;
begin
  Result := GetCacheRoot() + DirectorySeparator + 'downloads';
end;

static function TUtils.GetBuildCacheDir(): string;
begin
  Result := GetCacheRoot() + DirectorySeparator + 'builds';
end;

static function TUtils.EnsureCacheDir(const ASubDir: string): string;
begin
  Result := GetCacheRoot() + DirectorySeparator + ASubDir;
  if not ForceDirectories(Result) then
    raise Exception.CreateFmt('Failed to create cache directory: %s', [Result]);
end;

static function TUtils.CreateStatusDirectory(const AGoalName: string): string;
var
  StatusBaseDir: string;
begin
  StatusBaseDir := NormalizePath('target' + DirectorySeparator + 'pasbuild-status');
  Result := StatusBaseDir + DirectorySeparator + AGoalName;
  if not ForceDirectories(Result) then
    raise Exception.CreateFmt('Failed to create status directory: %s', [Result]);
end;

static function TUtils.CollectSourceFiles(const ABaseDir: string): TStringList;
var
  SubDirs: TStringList;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;
  if not DirectoryExists(ABaseDir) then
    Exit;

  AddFilesWithExtensions(ExcludeTrailingPathDelimiter(ABaseDir), ['.pas', '.pp', '.lpr'], Result);
  SubDirs := ScanForUnitPaths(ABaseDir);
  for I := 0 to SubDirs.Count - 1 do
    AddFilesWithExtensions(SubDirs[I], ['.pas', '.pp', '.lpr'], Result);
end;

static function TUtils.CollectIncludeFiles(const ABaseDir: string): TStringList;
var
  SubDirs: TStringList;
  I: Int;
begin
  Result := TStringList.Create();
  Result.Duplicates := dupIgnore;
  Result.Sorted := True;
  if not DirectoryExists(ABaseDir) then
    Exit;

  AddFilesWithExtensions(ExcludeTrailingPathDelimiter(ABaseDir), ['.inc'], Result);
  SubDirs := ScanForUnitPaths(ABaseDir);
  for I := 0 to SubDirs.Count - 1 do
    AddFilesWithExtensions(SubDirs[I], ['.inc'], Result);
end;

static procedure TUtils.WriteListFile(const AFilePath: string; AList: TStringList);
var
  Text: string;
  I: Int;
begin
  Text := '';
  for I := 0 to AList.Count - 1 do
    Text := Text + AList[I] + LineEnding;
  try
    WriteFile(AFilePath, Text);
  except
    on E: Exception do
      LogWarning('Failed to write list file ' + AFilePath + ': ' + E.Message);
  end;
end;

static procedure TUtils.WriteFileIfDifferent(const APath, AContent: string);
begin
  if (FileSize(APath) = Length(AContent)) and (ReadFile(APath) = AContent) then
    Exit;
  WriteFile(APath, AContent);
end;

static procedure TUtils.CopyFileIfDifferent(const ASource, ATarget: string);
begin
  { A link is replaced, as CopyFile does, whatever it points to. }
  if (GetFileKind(ATarget, False) = fkFile) and
     (FileSize(ATarget) = FileSize(ASource)) and
     (GetPermissions(ATarget) = GetPermissions(ASource)) and
     (ReadFile(ATarget) = ReadFile(ASource)) then
    Exit;
  CopyFile(ASource, ATarget, True);
end;

static function TUtils.ExecutableOnPath(const AName: string): string;
var
  Dir, Path, FileName: string;
  Separator: Byte;
begin
  Result := AName;
  if (Pos('/', AName) >= 0) or (Pos('\', AName) >= 0) then
    Exit;
  Separator := Ord(':');
  FileName := AName;
  {$IFDEF WINDOWS}
  Separator := Ord(';');
  if ExtractFileExt(FileName) = '' then
    FileName := FileName + '.exe';
  {$ENDIF}
  for Dir in SplitChar(GetEnvironmentVariable('PATH'), Separator) do
  begin
    if Dir = '' then
      Continue;
    Path := IncludeTrailingPathDelimiter(Dir) + FileName;
    if FileExists(Path) and IsExecutable(Path) then
      Exit(Path);
  end;
end;

static function TUtils.CurrentDir(): string;
begin
  Result := GetCurrentDir();
  while (Length(Result) > 1) and ((Result[Length(Result) - 1] = Ord('/')) or
        (Result[Length(Result) - 1] = Ord(DirectorySeparator[0]))) and
        not ((Length(Result) = 3) and (Result[1] = Ord(':'))) do
    Result := Copy(Result, 0, Length(Result) - 1);
end;


static function TUtils.ReadConsoleLine(): string;
begin
  { '' at the end of input, as before }
  ReadLn(Result);
end;

static function TUtils.TryDeleteFile(const APath: string): Boolean;
begin
  try
    DeleteFile(APath);
  except
  end;
  Result := not FileExists(APath);
end;

static function TUtils.ListNames(const ADir: string; AFolders: Boolean): TStringList;
var
  Entries: TList<TDirEntry>;
  E: TDirEntry;
  IsFolder: Boolean;
begin
  Result := TStringList.Create();
  try
    Entries := ListDirectory(ADir);
  except
    Exit;
  end;
  for E in Entries do
  begin
    IsFolder := (E.Kind = fkDirectory) or
      ((E.Kind = fkSymlink) and (GetFileKind(IncludeTrailingPathDelimiter(ADir) + E.Name, True) = fkDirectory));
    if IsFolder = AFolders then
      Result.Add(E.Name);
  end;
end;

constructor TZipBuilder.Create;
begin
  inherited Create();
  FDiskPaths := TList<string>.Create();
  FArchiveNames := TList<string>.Create();
end;

procedure TZipBuilder.Add(const ADiskPath, AArchiveName: string);
begin
  FDiskPaths.Add(ADiskPath);
  FArchiveNames.Add(AArchiveName);
end;

function TZipBuilder.Count(): Int;
begin
  Result := FDiskPaths.Count;
end;

procedure TZipBuilder.WriteTo(const AArchivePath: string);
var
  Zip: TZipWriter;
  I: Int;
begin
  Zip := TZipWriter.Create(AArchivePath);
  for I := 0 to FDiskPaths.Count - 1 do
    TUtils.ZipAddFile(Zip, FArchiveNames[I], FDiskPaths[I]);
  Zip.Close();
end;

static procedure TUtils.ZipAddFile(AZip: TZipWriter; const AArchiveName, ADiskPath: string);
begin
  AZip.ModifiedTime := ZipEntryTime(GetModifiedMillis(ADiskPath));
  AZip.AddFile(ReplaceAll(AArchiveName, '\', '/'), ADiskPath);
end;

end.
