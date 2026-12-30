{
  This file is part of PasBuild.

  Copyright (c) 2025-2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.ProcessResources;

interface

uses
  StrUtils,
  Classes, SysUtils, IO.Files, blaise.testing;

type
  { Test variable filtering in process-resources }
  TTestProcessResourcesFiltering = class(TTestCase)
  private
    FTempSrcDir: string;
    FTempTargetDir: string;
    function RunFiltering(const AContent: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { project.* tokens }
    procedure TestProjectNameToken;
    procedure TestProjectVersionToken;
    { build.* tokens }
    procedure TestBuildDateTokenReplaced;
    procedure TestBuildDateTokenISO8601Format;
    procedure TestBuildTimeTokenReplaced;
    procedure TestBuildTimeTokenHHNNSSFormat;
    procedure TestBuildTimestampTokenReplaced;
    procedure TestBuildTimestampTokenISO8601Format;
    procedure TestBuildTimestampContainsDateAndTime;
    procedure TestMultipleBuildTokensInOneFile;
    procedure TestUnknownTokenLeftUnchanged;
    procedure TestSameResult_KeepsTheFile;
  end;

implementation

uses
  PasBuild.Test.Files,
  PasBuild.Types,
  PasBuild.Command.ProcessResources;

procedure DeleteDirRecursive(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

{ TTestProcessResourcesFiltering }

procedure TTestProcessResourcesFiltering.SetUp;
begin
  FTempSrcDir := GetTempDir() + 'pasbuild_test_src_' + IntToStr(GetProcessID()) + DirectorySeparator;
  FTempTargetDir := GetTempDir() + 'pasbuild_test_tgt_' + IntToStr(GetProcessID()) + DirectorySeparator;
  ForceDirectories(FTempSrcDir);
  ForceDirectories(FTempTargetDir);
end;

procedure TTestProcessResourcesFiltering.TearDown;
begin
  if DirectoryExists(FTempSrcDir) then
    DeleteDirRecursive(FTempSrcDir);
  if DirectoryExists(FTempTargetDir) then
    DeleteDirRecursive(FTempTargetDir);
end;

function TTestProcessResourcesFiltering.RunFiltering(const AContent: string): string;
var
  Config: TProjectConfig;
  ResConfig: TResourcesConfig;
  Cmd: TProcessResourcesCommand;
  InputFile, OutputFile: string;
  FileContent: string;
begin
  InputFile := FTempSrcDir + 'test.txt';
  OutputFile := FTempTargetDir + 'test.txt';

  WriteFile(InputFile, AContent);

  Config := TProjectConfig.Create();
  try
    Config.Name := 'TestProject';
    Config.Version := '1.2.3';
    Config.Author := 'Test Author';
    Config.License := 'MIT';
    Config.ResourcesConfig.Directory := ExcludeTrailingPathDelimiter(FTempSrcDir);
    Config.ResourcesConfig.Filtering := True;
    Config.BuildConfig.OutputDirectory := ExcludeTrailingPathDelimiter(FTempTargetDir);

    Cmd := TProcessResourcesCommand.Create(Config, Config.ResourcesConfig, FTempTargetDir);
    try
      Cmd.Execute();
    finally
      Cmd.Free();
    end;
  finally
    Config.Free();
  end;

  FileContent := '';
  // The lines, joined without their line breaks
  if FileExists(OutputFile) then
    FileContent := ReplaceAll(ReplaceAll(ReadFile(OutputFile), #13, ''), #10, '');
  Result := FileContent;
end;

procedure TTestProcessResourcesFiltering.TestSameResult_KeepsTheFile;
begin
  RunFiltering('${project.name}');
  SetModifiedMillis(FTempTargetDir + 'test.txt', 1000000000000);
  RunFiltering('${project.name}');
  AssertEquals(Int64(1000000000000), GetModifiedMillis(FTempTargetDir + 'test.txt'));
  AssertEquals('1.2.3', RunFiltering('${project.version}'));
end;

{ project.* token tests }

procedure TTestProcessResourcesFiltering.TestProjectNameToken;
begin
  AssertEquals('${project.name} should be replaced with project name',
    'TestProject', RunFiltering('${project.name}'));
end;

procedure TTestProcessResourcesFiltering.TestProjectVersionToken;
begin
  AssertEquals('${project.version} should be replaced with project version',
    '1.2.3', RunFiltering('${project.version}'));
end;

{ build.* token tests }

procedure TTestProcessResourcesFiltering.TestBuildDateTokenReplaced;
var
  Result: string;
begin
  Result := RunFiltering('${build.date}');
  AssertTrue('${build.date} should not remain as the literal token',
    Result <> '${build.date}');
  AssertTrue('${build.date} result should not be empty', Result <> '');
end;

procedure TTestProcessResourcesFiltering.TestBuildDateTokenISO8601Format;
var
  DateStr: string;
begin
  DateStr := RunFiltering('${build.date}');
  AssertEquals('Date should be 10 characters (yyyy-mm-dd)', 10, Length(DateStr));
  AssertEquals('Year-month separator should be hyphen', Int32(Ord('-')), Int32(DateStr[4]));
  AssertEquals('Month-day separator should be hyphen', Int32(Ord('-')), Int32(DateStr[7]));
end;

procedure TTestProcessResourcesFiltering.TestBuildTimeTokenReplaced;
var
  Result: string;
begin
  Result := RunFiltering('${build.time}');
  AssertTrue('${build.time} should not remain as the literal token',
    Result <> '${build.time}');
  AssertTrue('${build.time} result should not be empty', Result <> '');
end;

procedure TTestProcessResourcesFiltering.TestBuildTimeTokenHHNNSSFormat;
var
  TimeStr: string;
begin
  TimeStr := RunFiltering('${build.time}');
  AssertEquals('Time should be 8 characters (hh:nn:ss)', 8, Length(TimeStr));
  AssertEquals('Hour-minute separator should be colon', Int32(Ord(':')), Int32(TimeStr[2]));
  AssertEquals('Minute-second separator should be colon', Int32(Ord(':')), Int32(TimeStr[5]));
end;

procedure TTestProcessResourcesFiltering.TestBuildTimestampTokenReplaced;
var
  Result: string;
begin
  Result := RunFiltering('${build.timestamp}');
  AssertTrue('${build.timestamp} should not remain as the literal token',
    Result <> '${build.timestamp}');
  AssertTrue('${build.timestamp} result should not be empty', Result <> '');
end;

procedure TTestProcessResourcesFiltering.TestBuildTimestampTokenISO8601Format;
var
  TsStr: string;
begin
  TsStr := RunFiltering('${build.timestamp}');
  AssertEquals('Timestamp should be 19 characters (yyyy-mm-ddThh:nn:ss)', 19, Length(TsStr));
  AssertEquals('Date-time separator should be T', Int32(Ord('T')), Int32(TsStr[10]));
end;

procedure TTestProcessResourcesFiltering.TestBuildTimestampContainsDateAndTime;
var
  TsStr, DateStr, TimeBefore, TimeAfter, TsTime: string;
begin
  // Each filtering run reads the clock afresh: the timestamp's time must
  // match the build time read just before or just after it (a slow machine
  // can cross a second between the runs)
  TimeBefore := RunFiltering('${build.time}');
  TsStr  := RunFiltering('${build.timestamp}');
  TimeAfter := RunFiltering('${build.time}');
  DateStr := RunFiltering('${build.date}');
  AssertEquals('Timestamp date part should match ${build.date}',
    DateStr, Copy(TsStr, 0, 10));
  TsTime := Copy(TsStr, 11, 8);
  AssertTrue('Timestamp time part (' + TsTime + ') should match ${build.time} ('
    + TimeBefore + ' or ' + TimeAfter + ')',
    (TsTime = TimeBefore) or (TsTime = TimeAfter));
end;

procedure TTestProcessResourcesFiltering.TestMultipleBuildTokensInOneFile;
var
  Output: string;
begin
  Output := RunFiltering('date=${build.date} time=${build.time}');
  AssertTrue('Both tokens should be replaced — no literal ${build.date}',
    Pos('${build.date}', Output) < 0);
  AssertTrue('Both tokens should be replaced — no literal ${build.time}',
    Pos('${build.time}', Output) < 0);
end;

procedure TTestProcessResourcesFiltering.TestUnknownTokenLeftUnchanged;
begin
  AssertEquals('Unknown token should be left as-is',
    '${unknown.token}', RunFiltering('${unknown.token}'));
end;

initialization
  RegisterTest(TTestProcessResourcesFiltering);

end.
