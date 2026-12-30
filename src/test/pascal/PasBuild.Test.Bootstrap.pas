{
  This file is part of PasBuild.

  Copyright (c) 2025 Graeme Geldenhuys <graemeg@gmail.com>

  SPDX-License-Identifier: BSD-3-Clause

  See LICENSE file in the project root for full license terms.
}

unit PasBuild.Test.Bootstrap;

interface

uses
  Classes, SysUtils, StrUtils, IO.Files, blaise.testing,
  PasBuild.Types,
  PasBuild.Bootstrap;

type
  { Test TBootstrapGenerator.ParseUnitName }
  TTestParseUnitName = class(TTestCase)
  private
    FTempDir: string;
    function CreateTempFile(const AFileName, AContent: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStandardSingleLine;
    procedure TestMultiLineUnitDeclaration;
    procedure TestMultiLineWithLeadingComments;
    procedure TestBraceCommentBeforeUnit;
    procedure TestParenCommentBeforeUnit;
    procedure TestLineCommentBeforeUnit;
    procedure TestDottedUnitName;
    procedure TestDottedUnitNameMultiLine;
    procedure TestNonExistentFile;
    procedure TestEmptyFile;
    procedure TestFileWithOnlyComments;
    procedure TestMultiLineBraceCommentThenUnit;
    procedure TestUnitKeywordInComment;
    procedure TestUnitWithTrailingSpaces;
    procedure TestUnitWithLeadingSpaces;
    procedure TestUnitWithLeadingAndTrailingSpaces;
    procedure TestUnitWithTrailingSpacesMultiLine;
  end;

  { Test unit discovery for the generated bootstrap program: FPC's .pp
    extension is a unit source just as .pas is }
  TTestBootstrapDiscovery = class(TTestCase)
  private
    FTempDir: string;
    procedure WriteUnit(const ARelativePath, AUnitName: string);
    function GenerateFor(const ASourceDir: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDiscoversPPUnits;
    procedure TestDiscoversPasAndPPUnitsTogether;
    procedure TestSameUnits_KeepsTheProgram;
  end;

implementation

uses
  PasBuild.Test.Files;

{ Helper to recursively delete a directory }
procedure RemoveDirTree(const ADir: string);
begin
  RemoveTreeIfExists(ADir);
end;

{ TTestParseUnitName }

procedure TTestParseUnitName.SetUp;
begin
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-test-bootstrap-' + IntToStr(GetProcessID());
  ForceDirectories(FTempDir);
end;

procedure TTestParseUnitName.TearDown;
begin
  RemoveDirTree(FTempDir);
end;

function TTestParseUnitName.CreateTempFile(const AFileName, AContent: string): string;
var
begin
  Result := IncludeTrailingPathDelimiter(FTempDir) + AFileName;
  WriteFile(Result, AContent);
end;

procedure TTestParseUnitName.TestStandardSingleLine;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('MyUnit.pas',
    'unit MyUnit;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('MyUnit', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestMultiLineUnitDeclaration;
var
  FilePath: string;
begin
  // This is the aggpas pattern: "unit" on one line, name on the next
  FilePath := CreateTempFile('agg_arrowhead.pas',
    'unit' + LineEnding +
    '  agg_arrowhead;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('agg_arrowhead', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestMultiLineWithLeadingComments;
var
  FilePath: string;
begin
  // Comment block followed by multi-line unit declaration
  FilePath := CreateTempFile('agg_basics.pas',
    '{ AggPas graphics library }' + LineEnding +
    '{ Copyright (c) 2006 }' + LineEnding +
    '' + LineEnding +
    'unit' + LineEnding +
    '  agg_basics;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('agg_basics', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestBraceCommentBeforeUnit;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('Commented.pas',
    '{' + LineEnding +
    '  Multi-line brace comment' + LineEnding +
    '  spanning several lines' + LineEnding +
    '}' + LineEnding +
    'unit Commented;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('Commented', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestParenCommentBeforeUnit;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('ParenComment.pas',
    '(*' + LineEnding +
    '  Old-style comment' + LineEnding +
    '*)' + LineEnding +
    'unit ParenComment;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('ParenComment', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestLineCommentBeforeUnit;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('LineComment.pas',
    '// This is a line comment' + LineEnding +
    '// Another line comment' + LineEnding +
    'unit LineComment;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('LineComment', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestDottedUnitName;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('PasBuild.Utils.pas',
    'unit PasBuild.Utils;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('PasBuild.Utils', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestDottedUnitNameMultiLine;
var
  FilePath: string;
begin
  // Dotted name with multi-line declaration
  FilePath := CreateTempFile('My.Dotted.Unit.pas',
    'unit' + LineEnding +
    '  My.Dotted.Unit;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('My.Dotted.Unit', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestNonExistentFile;
begin
  AssertEquals('', TBootstrapGenerator.ParseUnitName('/tmp/does-not-exist-12345.pas'));
end;

procedure TTestParseUnitName.TestEmptyFile;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('Empty.pas', '');
  AssertEquals('', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestFileWithOnlyComments;
var
  FilePath: string;
begin
  FilePath := CreateTempFile('OnlyComments.pas',
    '{ Just a comment }' + LineEnding +
    '// Another comment' + LineEnding +
    '(* And another *)' + LineEnding);

  AssertEquals('', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestMultiLineBraceCommentThenUnit;
var
  FilePath: string;
begin
  // Multi-line brace comment followed by multi-line unit declaration
  FilePath := CreateTempFile('agg_color.pas',
    '{' + LineEnding +
    '  AggPas 2.4 RM3' + LineEnding +
    '  Copyright (c) 2006' + LineEnding +
    '}' + LineEnding +
    '' + LineEnding +
    'unit' + LineEnding +
    '  agg_color;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('agg_color', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestUnitKeywordInComment;
var
  FilePath: string;
begin
  // The word "unit" appears in a comment — should not be picked up
  FilePath := CreateTempFile('Tricky.pas',
    '{ This unit provides utility functions }' + LineEnding +
    'unit Tricky;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('Tricky', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestUnitWithTrailingSpaces;
var
  FilePath: string;
begin
  // "unit  " with trailing spaces — should be treated as standalone keyword
  FilePath := CreateTempFile('TrailingSpaces.pas',
    'unit  ' + LineEnding +
    '  TrailingSpaces;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('TrailingSpaces', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestUnitWithLeadingSpaces;
var
  FilePath: string;
begin
  // "  unit MyUnit;" with leading spaces
  FilePath := CreateTempFile('LeadingSpaces.pas',
    '  unit LeadingSpaces;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('LeadingSpaces', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestUnitWithLeadingAndTrailingSpaces;
var
  FilePath: string;
begin
  // "  unit  MyUnit;  " with spaces everywhere
  FilePath := CreateTempFile('Spaces.pas',
    '  unit  Spaces;  ' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('Spaces', TBootstrapGenerator.ParseUnitName(FilePath));
end;

procedure TTestParseUnitName.TestUnitWithTrailingSpacesMultiLine;
var
  FilePath: string;
begin
  // "  unit  " (with leading and trailing spaces) then name on next line
  FilePath := CreateTempFile('SpacesMultiLine.pas',
    '  unit  ' + LineEnding +
    '  SpacesMultiLine;' + LineEnding +
    '' + LineEnding +
    'interface' + LineEnding +
    '' + LineEnding +
    'implementation' + LineEnding +
    '' + LineEnding +
    'end.' + LineEnding);

  AssertEquals('SpacesMultiLine', TBootstrapGenerator.ParseUnitName(FilePath));
end;

{ TTestBootstrapDiscovery }

procedure TTestBootstrapDiscovery.SetUp;
begin
  FTempDir := IncludeTrailingPathDelimiter(GetTempDir()) + 'pasbuild-test-discovery-' + IntToStr(GetProcessID());
  ForceDirectories(FTempDir);
end;

procedure TTestBootstrapDiscovery.TearDown;
begin
  RemoveDirTree(FTempDir);
end;

procedure TTestBootstrapDiscovery.WriteUnit(const ARelativePath, AUnitName: string);
var
  FilePath: string;
begin
  FilePath := IncludeTrailingPathDelimiter(FTempDir) + NativePath(ARelativePath);
  ForceDirectories(ExtractFileDir(FilePath));
  WriteFile(FilePath,
    'unit ' + AUnitName + ';' + LineEnding +
    'interface' + LineEnding +
    'implementation' + LineEnding +
    'end.' + LineEnding);
end;

{ The generated bootstrap program for a library whose sources are in
  ASourceDir (relative to FTempDir); '' when generation fails. }
function TTestBootstrapDiscovery.GenerateFor(const ASourceDir: string): string;
var
  Config: TProjectConfig;
  OutputPath: string;
  Defines: TStringList;
begin
  Result := '';
  Config := TProjectConfig.Create();
  Config.Name := 'discovery';
  Config.BuildConfig.ProjectType := ptLibrary;
  Config.BuildConfig.SourceDirectory := IncludeTrailingPathDelimiter(FTempDir) + ASourceDir;
  OutputPath := IncludeTrailingPathDelimiter(FTempDir) + 'bootstrap_program.pas';
  Defines := TStringList.Create();
  if TBootstrapGenerator.GenerateBootstrapProgram(Config, OutputPath, Defines) then
    Result := ReadFile(OutputPath);
end;

procedure TTestBootstrapDiscovery.TestDiscoversPPUnits;
var
  Program_: string;
begin
  // The layout from a library that uses only FPC's .pp extension
  WriteUnit('src/alpha.pp', 'Alpha');
  WriteUnit('src/sub/beta.pp', 'Beta');

  Program_ := GenerateFor('src');

  AssertTrue('a bootstrap program is generated', Program_ <> '');
  AssertTrue('Alpha (.pp) is used', Pos('  Alpha', Program_) >= 0);
  AssertTrue('Beta (.pp, subdirectory) is used', Pos('  Beta', Program_) >= 0);
end;

procedure TTestBootstrapDiscovery.TestSameUnits_KeepsTheProgram;
var
  Path: string;
begin
  Path := IncludeTrailingPathDelimiter(FTempDir) + 'bootstrap_program.pas';
  WriteUnit('src/alpha.pas', 'Alpha');
  GenerateFor('src');
  SetModifiedMillis(Path, 1000000000000);
  GenerateFor('src');
  AssertEquals('not rewritten', Int64(1000000000000), GetModifiedMillis(Path));
  WriteUnit('src/beta.pas', 'Beta');
  AssertTrue('a new unit is added', Pos('  Beta', GenerateFor('src')) >= 0);
end;

procedure TTestBootstrapDiscovery.TestDiscoversPasAndPPUnitsTogether;
var
  Program_: string;
begin
  WriteUnit('src/gamma.pas', 'Gamma');
  WriteUnit('src/delta.pp', 'Delta');
  // Neither a program nor an include file is a unit
  WriteUnit('src/notes.txt', 'NotAUnit');
  WriteUnit('src/shared.inc', 'NotAUnitEither');

  Program_ := GenerateFor('src');

  AssertTrue('Gamma (.pas) is used', Pos('  Gamma', Program_) >= 0);
  AssertTrue('Delta (.pp) is used', Pos('  Delta', Program_) >= 0);
  AssertTrue('a .txt file is not scanned', Pos('NotAUnit', Program_) < 0);
end;

initialization
  RegisterTest(TTestParseUnitName);
  RegisterTest(TTestBootstrapDiscovery);

end.
