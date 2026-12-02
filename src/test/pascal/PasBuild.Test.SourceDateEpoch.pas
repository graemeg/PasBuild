{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.SourceDateEpoch;

{ SOURCE_DATE_EPOCH (https://reproducible-builds.org/docs/source-date-epoch/):
  when set, every time PasBuild writes into build output is that time, in
  UTC, so rebuilding the same sources gives the same output.  Blaise has no
  setenv, so the tests set the value through TUtils.SetSourceDateEpoch. }

interface

uses
  StrUtils,
  Classes, SysUtils, DateUtils, IO.Files, Compression.Zip, blaise.testing;

type
  TTestSourceDateEpoch = class(TTestCase)
  private
    FTempDir: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestValidValues;
    procedure TestInvalidValues;
    procedure TestBuildStampsUseEpochInUtc;
    procedure TestBuildTimestampRaisesForInvalidEpoch;
    procedure TestBuildStampsUseClockWhenUnset;
    procedure TestZipEntryTimeClampedToEpoch;
    procedure TestZipEntryTimeKeepsOlderFileTimeInUtc;
    procedure TestZipArchiveEntriesClampedToEpoch;
    procedure TestResourceFilteringUsesEpoch;
  end;

implementation

uses
  PasBuild.Test.Files,
  PasBuild.Types,
  PasBuild.Utils,
  PasBuild.Command.ProcessResources;

const
  { 2023-11-14T22:13:20Z }
  EPOCH = '1700000000';
  EPOCH_TIMESTAMP = '2023-11-14T22:13:20';
  { 2020-09-13T12:26:40Z, before EPOCH }
  OLDER_MILLIS = 1600000000000;

procedure TTestSourceDateEpoch.SetUp;
begin
  FTempDir := GetTempDir() + 'pasbuild_test_sde_' + IntToStr(GetProcessID()) + DirectorySeparator;
  ForceDirectories(FTempDir);
end;

procedure TTestSourceDateEpoch.TearDown;
begin
  TUtils.SetSourceDateEpoch('');
  RemoveTreeIfExists(FTempDir);
end;

procedure TTestSourceDateEpoch.TestValidValues;
begin
  AssertTrue('0', TUtils.IsValidSourceDateEpoch('0'));
  AssertTrue(EPOCH, TUtils.IsValidSourceDateEpoch(EPOCH));
  AssertTrue('Year 2262', TUtils.IsValidSourceDateEpoch('9000000000'));
end;

procedure TTestSourceDateEpoch.TestInvalidValues;
begin
  AssertFalse('Empty', TUtils.IsValidSourceDateEpoch(''));
  AssertFalse('Letters', TUtils.IsValidSourceDateEpoch('abc'));
  AssertFalse('Negative', TUtils.IsValidSourceDateEpoch('-5'));
  AssertFalse('Fraction', TUtils.IsValidSourceDateEpoch('1.5'));
  AssertFalse('Leading space', TUtils.IsValidSourceDateEpoch(' 1700000000'));
  AssertFalse('Date string', TUtils.IsValidSourceDateEpoch('2023-11-14'));
  AssertFalse('Too large', TUtils.IsValidSourceDateEpoch('99999999999999999999'));
end;

procedure TTestSourceDateEpoch.TestBuildStampsUseEpochInUtc;
begin
  TUtils.SetSourceDateEpoch(EPOCH);
  AssertEquals('Date', '2023-11-14', TUtils.BuildDateStamp());
  AssertEquals('Time', '22:13:20', TUtils.BuildTimeOfDay());
  AssertEquals('Timestamp', EPOCH_TIMESTAMP, TUtils.BuildTimestamp());
end;

procedure TTestSourceDateEpoch.TestBuildTimestampRaisesForInvalidEpoch;
var
  Raised: Boolean;
begin
  TUtils.SetSourceDateEpoch('yesterday');
  Raised := False;
  try
    TUtils.BuildTimestamp();
  except
    Raised := True;
  end;
  AssertTrue('An invalid SOURCE_DATE_EPOCH should raise', Raised);
end;

procedure TTestSourceDateEpoch.TestBuildStampsUseClockWhenUnset;
begin
  TUtils.SetSourceDateEpoch('');
  AssertEquals('Today', LocalNow(SystemOffset()).Date.ToString(), TUtils.BuildDateStamp());
end;

procedure TTestSourceDateEpoch.TestZipEntryTimeClampedToEpoch;
begin
  TUtils.SetSourceDateEpoch(EPOCH);
  AssertEquals('A file newer than the epoch gets the epoch',
    EPOCH_TIMESTAMP, TUtils.ZipEntryTime(InstantNow().ToUnixMillis()).ToString());
end;

procedure TTestSourceDateEpoch.TestZipEntryTimeKeepsOlderFileTimeInUtc;
begin
  TUtils.SetSourceDateEpoch(EPOCH);
  AssertEquals('A file older than the epoch keeps its time, in UTC',
    '2020-09-13T12:26:40', TUtils.ZipEntryTime(OLDER_MILLIS).ToString());
end;

procedure TTestSourceDateEpoch.TestZipArchiveEntriesClampedToEpoch;
var
  Builder: TZipBuilder;
  Reader: TZipReader;
  FilePath, ZipPath: string;
begin
  FilePath := FTempDir + 'unit.pas';
  ZipPath := FTempDir + 'out.zip';
  WriteFile(FilePath, 'unit u; end.');
  TUtils.SetSourceDateEpoch(EPOCH);
  Builder := TZipBuilder.Create();
  Builder.Add(FilePath, 'src/unit.pas');
  Builder.WriteTo(ZipPath);
  Reader := TZipReader.Create(ZipPath);
  try
    AssertEquals('Entry time', EPOCH_TIMESTAMP,
      Reader.Find('src/unit.pas').ModifiedTime.ToString());
  finally
    Reader.Close();
  end;
end;

procedure TTestSourceDateEpoch.TestResourceFilteringUsesEpoch;
var
  Config: TProjectConfig;
  Cmd: TProcessResourcesCommand;
  SrcDir, TargetDir: string;
begin
  SrcDir := FTempDir + 'res';
  TargetDir := FTempDir + 'target' + DirectorySeparator;
  ForceDirectories(SrcDir);
  ForceDirectories(TargetDir);
  WriteFile(SrcDir + DirectorySeparator + 'stamp.txt',
    '${build.date}|${build.time}|${build.timestamp}');
  TUtils.SetSourceDateEpoch(EPOCH);
  Config := TProjectConfig.Create();
  Config.ResourcesConfig.Directory := SrcDir;
  Config.ResourcesConfig.Filtering := True;
  Cmd := TProcessResourcesCommand.Create(Config, Config.ResourcesConfig, TargetDir);
  Cmd.Execute();
  AssertEquals('Filtered stamps', '2023-11-14|22:13:20|' + EPOCH_TIMESTAMP,
    Trim(ReadFile(TargetDir + 'stamp.txt')));
end;

initialization
  RegisterTest(TTestSourceDateEpoch);

end.
