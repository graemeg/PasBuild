{
  This file is part of PasBuild.

  Copyright (c) 2026 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.UpToDate;

{ When a compilation has to be done again (docs/up-to-date-builds-design.adoc). }

interface

uses
  Classes, SysUtils, StrUtils, IO.Files, blaise.testing,
  PasBuild.UpToDate, PasBuild.Test.Files;

type
  { A pretended compilation: it reads src.pas, uses unit.o from another
    module, searches units/, did not find blaise.cfg, and writes prog. }
  TTestBuildStamp = class(TTestCase)
  private
    FDir: string;
    FCommand: string;
    function Path(const AName: string): string;
    { Write a file that was last changed long ago. }
    procedure Put(const AName, AContent: string);
    function Stamp(): TBuildStamp;
    function ListText(): string;
    procedure Compile();
    procedure AssertUpToDate(const AMessage: string);
    procedure AssertReason(const AReason: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestNothingChanged_IsUpToDate;
    procedure TestNoEarlierBuild;
    procedure TestSettingChanged;
    procedure TestSettingAdded;
    procedure TestInputChanged;
    procedure TestInputChanged_SameSize;
    procedure TestInputMissing;
    procedure TestInputRewrittenAlike_IsUpToDate;
    procedure TestInputRewrittenAlike_IsReadOnlyOnce;
    procedure TestOutputMissing;
    procedure TestOutputReplaced;
    procedure TestAbsentFileAppears;
    procedure TestUnitAddedToASearchedDirectory;
    procedure TestOtherFileInASearchedDirectory_IsUpToDate;
    procedure TestEnvironmentChanged;
    procedure TestFailedCompilation_LeavesNoRecord;
    procedure TestCompilerWithoutAList_LeavesNoRecord;
    procedure TestSavedDuringTheCompilation;
    procedure TestReadTwiceDifferently;
    { The time of a file saved again at once may stay the same. }
    procedure TestSavedAgainWithinTheClockTick;
    procedure TestListNotUnderstood_LeavesNoRecord;
    procedure TestStampDamaged;
    procedure TestStampOfAnotherFormat;
    procedure TestNothingElseIsLeftBehind;
  end;

  TTestStampHashes = class(TTestCase)
  published
    { As Blaise's TBuildInputsTests: both sides must agree. }
    procedure TestHashBytes;
    procedure TestUnitNames;
  end;

implementation

const
  LongAgo = 1000000000000;   { milliseconds: September 2001 }
  Variable = 'PASBUILD_TEST_NOT_SET';

function TTestBuildStamp.Path(const AName: string): string;
begin
  Result := FDir + DirectorySeparator + AName;
end;

procedure TTestBuildStamp.Put(const AName, AContent: string);
begin
  WriteFile(Path(AName), AContent);
  SetModifiedMillis(Path(AName), LongAgo);
end;

procedure TTestBuildStamp.SetUp;
begin
  FDir := ExcludeTrailingPathDelimiter(GetTempDir()) + DirectorySeparator +
    'pasbuild_test_stamp_' + IntToStr(GetProcessID());
  RemoveTreeIfExists(FDir);
  ForceDirectories(Path('status'));
  ForceDirectories(Path('units'));
  Put('src.pas', 'program one;');
  Put('unit.o', 'object');
  Put('units' + DirectorySeparator + 'a.o', '');
  FCommand := 'blaise --source src.pas';
end;

procedure TTestBuildStamp.TearDown;
begin
  RemoveTreeIfExists(FDir);
end;

function TTestBuildStamp.Stamp(): TBuildStamp;
begin
  Result := TBuildStamp.Create(Path('status'));
  Result.Describe('the compiler', '/usr/bin/blaise');
  Result.Describe('the command line', FCommand);
end;

{ As the compiler lists it, in Blaise's order. }
function TTestBuildStamp.ListText(): string;
begin
  Result := 'in'#9 + HashBytes(ReadFile(Path('src.pas'))) + #9 + Path('src.pas') + LineEnding +
    'in'#9 + HashBytes(ReadFile(Path('unit.o'))) + #9 + Path('unit.o') + LineEnding +
    'absent'#9'-'#9 + Path('blaise.cfg') + LineEnding +
    'dir'#9 + HashOfUnitNames(Path('units')) + #9 + Path('units') + LineEnding +
    'env'#9'-'#9 + Variable + LineEnding +
    'out'#9'-'#9 + Path('prog') + LineEnding;
end;

procedure TTestBuildStamp.Compile();
var
  S: TBuildStamp;
begin
  S := Stamp();
  S.Starting();
  Put('prog', 'executable');
  WriteFile(S.ListFile, ListText());
  AssertTrue('recorded', S.Finished());
end;

procedure TTestBuildStamp.AssertUpToDate(const AMessage: string);
begin
  AssertEquals(AMessage, '', Stamp().ReasonToCompile());
end;

procedure TTestBuildStamp.AssertReason(const AReason: string);
begin
  AssertEquals(AReason, Stamp().ReasonToCompile());
end;

procedure TTestBuildStamp.TestNothingChanged_IsUpToDate;
begin
  Compile();
  AssertUpToDate('the first time');
  AssertUpToDate('and again');
end;

procedure TTestBuildStamp.TestNoEarlierBuild;
begin
  AssertReason('no record of an earlier build');
end;

procedure TTestBuildStamp.TestSettingChanged;
begin
  Compile();
  FCommand := FCommand + ' --define DEBUG';
  AssertReason('the command line has changed');
end;

procedure TTestBuildStamp.TestSettingAdded;
var
  S: TBuildStamp;
begin
  Compile();
  S := Stamp();
  S.Describe('the set of source files', 'src.pas');
  AssertEquals('the set of source files has changed', S.ReasonToCompile());
end;

procedure TTestBuildStamp.TestInputChanged;
begin
  Compile();
  Put('src.pas', 'program three;');
  AssertReason(Path('src.pas') + ' has changed');
end;

procedure TTestBuildStamp.TestInputChanged_SameSize;
begin
  Compile();
  WriteFile(Path('src.pas'), 'program two;');
  AssertReason(Path('src.pas') + ' has changed');
end;

procedure TTestBuildStamp.TestInputMissing;
begin
  Compile();
  DeleteFile(Path('unit.o'));
  AssertReason(Path('unit.o') + ' is missing');
end;

procedure TTestBuildStamp.TestInputRewrittenAlike_IsUpToDate;
begin
  Compile();
  WriteFile(Path('src.pas'), 'program one;');
  AssertUpToDate('just now');
  SetModifiedMillis(Path('src.pas'), LongAgo + 5000);
  AssertUpToDate('with another time');
end;

{ The new time is noted: a change that keeps it is then not seen, which
  shows that the content was not read again. }
procedure TTestBuildStamp.TestInputRewrittenAlike_IsReadOnlyOnce;
begin
  Compile();
  SetModifiedMillis(Path('src.pas'), LongAgo + 5000);
  AssertUpToDate('content compared');
  WriteFile(Path('src.pas'), 'program two;');
  SetModifiedMillis(Path('src.pas'), LongAgo + 5000);
  AssertUpToDate('size and time compared');
end;

procedure TTestBuildStamp.TestOutputMissing;
begin
  Compile();
  DeleteFile(Path('prog'));
  AssertReason(Path('prog') + ' is missing');
end;

procedure TTestBuildStamp.TestOutputReplaced;
begin
  Compile();
  WriteFile(Path('prog'), 'EXECUTABLE');
  AssertReason(Path('prog') + ' has changed');
end;

procedure TTestBuildStamp.TestAbsentFileAppears;
begin
  Compile();
  Put('blaise.cfg', '');
  AssertReason(Path('blaise.cfg') + ' is new');
end;

procedure TTestBuildStamp.TestUnitAddedToASearchedDirectory;
begin
  Compile();
  Put('units' + DirectorySeparator + 'b.pas', '');
  AssertReason('units were added to or removed from ' + Path('units'));
end;

procedure TTestBuildStamp.TestOtherFileInASearchedDirectory_IsUpToDate;
begin
  Compile();
  Put('units' + DirectorySeparator + 'notes.txt', '');
  AssertUpToDate('no unit');
end;

procedure TTestBuildStamp.TestEnvironmentChanged;
var
  S: TBuildStamp;
begin
  { Recorded with a value that it does not have now }
  S := Stamp();
  S.Starting();
  Put('prog', 'executable');
  WriteFile(S.ListFile, ReplaceAll(ListText(), 'env'#9'-', 'env'#9 + HashBytes('x')));
  AssertTrue(S.Finished());
  AssertReason('the environment variable ' + Variable + ' has changed');
end;

procedure TTestBuildStamp.TestFailedCompilation_LeavesNoRecord;
begin
  Compile();
  Stamp().Starting();
  AssertReason('no record of an earlier build');
end;

procedure TTestBuildStamp.TestCompilerWithoutAList_LeavesNoRecord;
var
  S: TBuildStamp;
begin
  Compile();
  S := Stamp();
  S.Starting();
  AssertFalse(S.Finished());
  AssertReason('no record of an earlier build');
end;

procedure TTestBuildStamp.TestSavedDuringTheCompilation;
var
  S: TBuildStamp;
  List: string;
begin
  S := Stamp();
  S.Starting();
  Put('prog', 'executable');
  List := ListText();
  WriteFile(Path('src.pas'), 'program two;');
  WriteFile(S.ListFile, List);
  AssertFalse(S.Finished());
  AssertReason('no record of an earlier build');
end;

procedure TTestBuildStamp.TestReadTwiceDifferently;
var
  S: TBuildStamp;
begin
  S := Stamp();
  S.Starting();
  Put('prog', 'executable');
  WriteFile(S.ListFile, ReplaceAll(ListText(),
    HashBytes(ReadFile(Path('src.pas'))), 'changed'));
  AssertFalse(S.Finished());
end;

procedure TTestBuildStamp.TestSavedAgainWithinTheClockTick;
var
  Saved: Int64;
begin
  WriteFile(Path('src.pas'), 'program one;');
  Saved := GetModifiedMillis(Path('src.pas'));
  Compile();
  AssertUpToDate('before');
  WriteFile(Path('src.pas'), 'program two;');
  SetModifiedMillis(Path('src.pas'), Saved);
  AssertReason(Path('src.pas') + ' has changed');
end;

procedure TTestBuildStamp.TestListNotUnderstood_LeavesNoRecord;
const
  Bad: array[0..3] of string = ('', 'in', 'library'#9'-'#9'/x', 'nonsense');
var
  S: TBuildStamp;
  I: Int;
begin
  for I := Low(Bad) to High(Bad) do
  begin
    S := Stamp();
    S.Starting();
    Put('prog', 'executable');
    if Bad[I] = '' then
      WriteFile(S.ListFile, '')
    else
      WriteFile(S.ListFile, ListText() + Bad[I] + LineEnding);
    AssertFalse(Bad[I], S.Finished());
  end;
end;

procedure TTestBuildStamp.TestStampDamaged;
var
  StampFile: string;
begin
  Compile();
  StampFile := Path('status') + DirectorySeparator + 'build.stamp';
  WriteFile(StampFile, ReadFile(StampFile) + 'in'#9'half a li');
  AssertReason('the record of the earlier build cannot be read');
end;

procedure TTestBuildStamp.TestStampOfAnotherFormat;
var
  StampFile: string;
begin
  Compile();
  StampFile := Path('status') + DirectorySeparator + 'build.stamp';
  WriteFile(StampFile, ReplaceAll(ReadFile(StampFile), 'pasbuild-stamp'#9'1', 'pasbuild-stamp'#9'0'));
  AssertReason('the earlier build was recorded by another version of PasBuild');
end;

procedure TTestBuildStamp.TestNothingElseIsLeftBehind;
begin
  Compile();
  AssertEquals('build.stamp', Trim(ListDir(Path('status'))));
end;

{ TTestStampHashes }

procedure TTestStampHashes.TestHashBytes;
begin
  AssertEquals('cbf29ce484222325', HashBytes(''));
  AssertEquals('af63dc4c8601ec8c', HashBytes('a'));
  AssertEquals('85944171f73967e8', HashBytes('foobar'));
end;

procedure TTestStampHashes.TestUnitNames;
begin
  AssertEquals('-', HashOfUnitNames('no such directory'));
end;

initialization
  RegisterTest(TTestBuildStamp);
  RegisterTest(TTestStampHashes);

end.
