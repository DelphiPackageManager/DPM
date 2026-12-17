{***************************************************************************}
{                                                                           }
{           Delphi Package Manager - DPM                                    }
{                                                                           }
{           Copyright � 2019 Vincent Parrett and contributors               }
{                                                                           }
{           vincent@finalbuilder.com                                        }
{           https://www.finalbuilder.com                                    }
{                                                                           }
{                                                                           }
{***************************************************************************}
{                                                                           }
{  Licensed under the Apache License, Version 2.0 (the "License");          }
{                                                                           }
{***************************************************************************}

// Exercises the install-time package-project generator: rendering the dpk/dproj from the
// embedded resource templates, kind inference, exclude filtering, and deterministic GUIDs.

unit DPM.Core.Tests.PackageGenerator;

interface

uses
  DUnitX.TestFramework;

type
  {$M+}
  [TestFixture]
  TPackageGeneratorTests = class
  private
    FRoot : string;
    procedure WriteFile(const relPath, content : string);
    function ReadGenerated(const relPath : string) : string;
    function MakeSpec(const packageDefsYaml : string) : IInterface;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
  published
    procedure Runtime_Generates_Dpk_And_Dproj;
    procedure Runtime_Excludes_Matching_Files;
    //an exclude is matched against the whole file name - 'Test.Foo' (no extension) excludes nothing, and says so.
    procedure Exclude_That_Matches_No_File_Warns;
    procedure Excludes_That_Match_A_File_Do_Not_Warn;
    //the installer builds one platform at a time - a definition that is not for that platform is left alone,
    //its files not even gathered. One that is lists all its platforms, whichever of them is being built.
    procedure Definition_For_Another_Platform_Is_Not_Generated;
    procedure Definition_Is_Generated_For_A_Platform_It_Names;
    procedure Design_Kind_Inferred_From_Designide;
    procedure Explicit_Kind_Overrides_Inference;
    procedure Generated_Dproj_Guid_Is_Deterministic;
    procedure Empty_Files_Match_Fails;
    //the generator writes the dpk and dproj - never anywhere but inside the package folder.
    procedure Project_Outside_The_Package_Fails_And_Writes_Nothing;
  end;

implementation

uses
  Winapi.ActiveX,
  System.SysUtils,
  System.IOUtils,
  VSoft.CancellationToken,
  TestLogger,
  DPM.Core.Types,
  DPM.Core.Logging,
  DPM.Core.Diagnostics,
  DPM.Core.Spec.Interfaces,
  DPM.Core.Spec.Reader,
  DPM.Core.Project.PackageGenerator;

const
  cSpecPrefix =
    'min dpm client version: 1.0.0'#13#10 +
    'metadata:'#13#10 +
    '  id: Test.Gen'#13#10 +
    '  version: 1.0.0'#13#10 +
    '  description: package generator test'#13#10 +
    '  authors:'#13#10 +
    '    - Vincent Parrett'#13#10 +
    'targetPlatforms:'#13#10 +
    '  - compiler: 12.0'#13#10 +
    '    platforms: [Win32, Win64]'#13#10 +
    '    template: default'#13#10 +
    'templates:'#13#10 +
    '  - name: default'#13#10 +
    '    source:'#13#10 +
    '      - src: ./src/*.pas'#13#10 +
    '    package definitions:'#13#10;

procedure TPackageGeneratorTests.Setup;
begin
  CoInitialize(nil);
  FRoot := TPath.Combine(TPath.GetTempPath, 'dpm_gen_' + TPath.GetGUIDFileName);
  TDirectory.CreateDirectory(TPath.Combine(FRoot, 'src'));
  //runtime + design source units; Test.Foo is a candidate for exclude testing.
  WriteFile('src\Foo.pas', 'unit Foo;'#13#10'interface'#13#10'implementation'#13#10'end.'#13#10);
  WriteFile('src\Bar.pas', 'unit Bar;'#13#10'interface'#13#10'implementation'#13#10'end.'#13#10);
  WriteFile('src\Test.Foo.pas', 'unit Test.Foo;'#13#10'interface'#13#10'implementation'#13#10'end.'#13#10);
end;

procedure TPackageGeneratorTests.TearDown;
begin
  try
    if (FRoot <> '') and TDirectory.Exists(FRoot) then
      TDirectory.Delete(FRoot, true);
  except
    //best effort cleanup
  end;
  CoUninitialize;
end;

procedure TPackageGeneratorTests.WriteFile(const relPath, content : string);
var
  fullPath : string;
begin
  fullPath := TPath.Combine(FRoot, relPath);
  TDirectory.CreateDirectory(ExtractFilePath(fullPath));
  TFile.WriteAllText(fullPath, content, TEncoding.UTF8);
end;

function TPackageGeneratorTests.ReadGenerated(const relPath : string) : string;
begin
  result := TFile.ReadAllText(TPath.Combine(FRoot, relPath));
end;

function TPackageGeneratorTests.MakeSpec(const packageDefsYaml : string) : IInterface;
var
  reader : IPackageSpecReader;
  spec : IPackageSpec;
begin
  reader := TPackageSpecReader.Create(TTestLogger.Create);
  spec := reader.ReadSpecString(cSpecPrefix + packageDefsYaml);
  Assert.IsNotNull(spec, 'failed to parse test spec');
  Assert.IsTrue(spec.IsValid, 'test spec is not valid');
  result := spec;
end;

//generates for the spec's targetPlatform (Win32 + Win64) while buildPlatform is being built.
function RunGenerator(const spec : IPackageSpec; const root : string; const logger : ILogger; const buildPlatform : TDPMPlatform) : boolean; overload;
var
  generator : IPackageProjectGenerator;
  token : ICancellationToken;
  template : ISpecTemplate;
begin
  generator := TPackageProjectGenerator.Create(logger);
  token := TCancellationTokenSourceFactory.Create.Token;
  template := spec.FindTemplate('default');
  result := generator.Generate(token, spec, template, root, TCompilerVersion.Delphi12_0,
                               [TDPMPlatform.Win32, TDPMPlatform.Win64], buildPlatform);
end;

function RunGenerator(const spec : IPackageSpec; const root : string; const logger : ILogger) : boolean; overload;
begin
  result := RunGenerator(spec, root, logger, TDPMPlatform.Win32);
end;

function RunGenerator(const spec : IPackageSpec; const root : string) : boolean; overload;
var
  logger : ILogger;
begin
  logger := TTestLogger.Create;
  result := RunGenerator(spec, root, logger);
end;

procedure TPackageGeneratorTests.Runtime_Generates_Dpk_And_Dproj;
var
  spec : IPackageSpec;
  dpk, dproj : string;
begin
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        requires: [vcl]'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot), 'generator should succeed');

  Assert.IsTrue(TFile.Exists(TPath.Combine(FRoot, 'pkg\GenR.dpk')), 'dpk not generated');
  Assert.IsTrue(TFile.Exists(TPath.Combine(FRoot, 'pkg\GenR.dproj')), 'dproj not generated');

  dpk := ReadGenerated('pkg\GenR.dpk');
  Assert.IsTrue(Pos('{$RUNONLY}', dpk) > 0, 'runtime dpk must be {$RUNONLY}');
  Assert.IsTrue(Pos('package GenR;', dpk) > 0, 'dpk package name');
  Assert.IsTrue(Pos('Foo in', dpk) > 0, 'Foo unit included');
  Assert.IsTrue(Pos('Bar in', dpk) > 0, 'Bar unit included');
  Assert.IsTrue(Pos('vcl', dpk) > 0, 'vcl in requires');

  dproj := ReadGenerated('pkg\GenR.dproj');
  Assert.IsTrue(Pos('<RuntimeOnlyPackage>true</RuntimeOnlyPackage>', dproj) > 0, 'runtime dproj flag');
  Assert.IsTrue(Pos('Win32', dproj) > 0, 'Win32 platform present');
  Assert.IsTrue(Pos('Win64', dproj) > 0, 'Win64 platform present');
end;

procedure TPackageGeneratorTests.Runtime_Excludes_Matching_Files;
var
  spec : IPackageSpec;
  dpk : string;
begin
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10 +
    '        exclude: ["Test*.pas"]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot), 'generator should succeed');
  dpk := ReadGenerated('pkg\GenR.dpk');
  Assert.IsTrue(Pos('Foo in', dpk) > 0, 'Foo included');
  Assert.IsTrue(Pos('Test.Foo in', dpk) = 0, 'Test.Foo must be excluded');
end;

procedure TPackageGeneratorTests.Exclude_That_Matches_No_File_Warns;
var
  spec : IPackageSpec;
  logger : TTestLogger;
  loggerIntf : ILogger;
  dpk : string;
begin
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10 +
    '        exclude: ["Test.Foo"]'#13#10) as IPackageSpec;
  logger := TTestLogger.Create;
  loggerIntf := logger;

  Assert.IsTrue(RunGenerator(spec, FRoot, loggerIntf), 'an exclude that matches nothing is not a failure');
  Assert.IsTrue(logger.HasWarning(TWarningCode.W6104_PatternMatchedNoFiles), logger.Messages.Text);
  Assert.Contains(logger.Messages.Text, '[Test.Foo]', true, 'the warning names the exclude');
  Assert.Contains(logger.Messages.Text, 'pkg/GenR.dproj', true, 'and its package definition : ' + logger.Messages.Text);
  dpk := ReadGenerated('pkg\GenR.dpk');
  Assert.IsTrue(Pos('Test.Foo in', dpk) > 0, 'Test.Foo is still in the package - the exclude did not match it');
end;

procedure TPackageGeneratorTests.Excludes_That_Match_A_File_Do_Not_Warn;
var
  spec : IPackageSpec;
  logger : TTestLogger;
  loggerIntf : ILogger;
begin
  //both entries match Test.Foo.pas - the second must not be reported because the first matched it too.
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10 +
    '        exclude: ["Test*.pas", "Test.Foo.pas"]'#13#10) as IPackageSpec;
  logger := TTestLogger.Create;
  loggerIntf := logger;

  Assert.IsTrue(RunGenerator(spec, FRoot, loggerIntf), 'generator should succeed');
  Assert.IsFalse(logger.HasWarning(TWarningCode.W6104_PatternMatchedNoFiles), logger.Messages.Text);
end;

procedure TPackageGeneratorTests.Definition_For_Another_Platform_Is_Not_Generated;
var
  spec : IPackageSpec;
  logger : TTestLogger;
  loggerIntf : ILogger;
begin
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10 +
    '        platforms: [Win64]'#13#10) as IPackageSpec;
  logger := TTestLogger.Create;
  loggerIntf := logger;

  Assert.IsTrue(RunGenerator(spec, FRoot, loggerIntf, TDPMPlatform.Win32), 'nothing to generate is not a failure');
  Assert.IsFalse(TFile.Exists(TPath.Combine(FRoot, 'pkg\GenR.dproj')), 'a Win64 only definition is not generated for Win32');
  Assert.IsFalse(TFile.Exists(TPath.Combine(FRoot, 'pkg\GenR.dpk')), 'nor its dpk');
  Assert.DoesNotContain(logger.Messages.Text, 'Source pattern', true, 'its files are not gathered : ' + logger.Messages.Text);
  Assert.AreEqual(0, logger.WarningCount, 'Win64 is one of the targetPlatform''s platforms - nothing to warn about : ' + logger.Messages.Text);
end;

procedure TPackageGeneratorTests.Definition_Is_Generated_For_A_Platform_It_Names;
var
  spec : IPackageSpec;
  logger : ILogger;
  dproj : string;
  first : string;
begin
  //a local - created inline into RunGenerator's const parameter it would never be released.
  logger := TTestLogger.Create;
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10 +
    '        platforms: [Win64]'#13#10 +
    '      - project: ./pkg/GenAll.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot, logger, TDPMPlatform.Win64), 'generator should succeed');
  dproj := ReadGenerated('pkg\GenR.dproj');
  Assert.IsTrue(Pos('<Platform value="Win64">true</Platform>', dproj) > 0, 'Win64 platform present');
  Assert.IsTrue(Pos('<Platform value="Win32">true</Platform>', dproj) = 0, 'Win32 is not one of the definition''s platforms');

  //no override - every targetPlatform platform, though only Win32 is being built.
  Assert.IsTrue(RunGenerator(spec, FRoot, logger, TDPMPlatform.Win32), 'generator should succeed');
  first := ReadGenerated('pkg\GenAll.dproj');
  Assert.IsTrue(Pos('<Platform value="Win32">true</Platform>', first) > 0, 'Win32 platform present');
  Assert.IsTrue(Pos('<Platform value="Win64">true</Platform>', first) > 0, 'Win64 platform present');
  //and the same project whichever platform triggered it.
  Assert.IsTrue(RunGenerator(spec, FRoot, logger, TDPMPlatform.Win64), 'generator should succeed');
  Assert.AreEqual(first, ReadGenerated('pkg\GenAll.dproj'), 'generated the same for Win32 and Win64');
end;

procedure TPackageGeneratorTests.Design_Kind_Inferred_From_Designide;
var
  spec : IPackageSpec;
  dpk, dproj : string;
begin
  //no explicit kind, but designide in requires => inferred design.
  spec := MakeSpec(
    '      - project: ./pkg/GenD.dproj'#13#10 +
    '        requires: [designide]'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot), 'generator should succeed');
  dpk := ReadGenerated('pkg\GenD.dpk');
  dproj := ReadGenerated('pkg\GenD.dproj');
  Assert.IsTrue(Pos('{$DESIGNONLY}', dpk) > 0, 'inferred design dpk must be {$DESIGNONLY}');
  Assert.IsTrue(Pos('designide', dpk) > 0, 'designide in requires');
  Assert.IsTrue(Pos('<DesignOnlyPackage>true</DesignOnlyPackage>', dproj) > 0, 'design dproj flag');
end;

procedure TPackageGeneratorTests.Explicit_Kind_Overrides_Inference;
var
  spec : IPackageSpec;
  dpk : string;
begin
  //requires designide would infer design, but explicit kind: runtime wins.
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        requires: [designide]'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot), 'generator should succeed');
  dpk := ReadGenerated('pkg\GenR.dpk');
  Assert.IsTrue(Pos('{$RUNONLY}', dpk) > 0, 'explicit runtime must win over designide inference');
end;

procedure TPackageGeneratorTests.Generated_Dproj_Guid_Is_Deterministic;
var
  spec : IPackageSpec;
  first, second : string;
begin
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;

  Assert.IsTrue(RunGenerator(spec, FRoot), 'first run');
  first := ReadGenerated('pkg\GenR.dproj');
  //regenerate (always-overwrite) - output must be byte-identical, including the GUID.
  Assert.IsTrue(RunGenerator(spec, FRoot), 'second run');
  second := ReadGenerated('pkg\GenR.dproj');
  Assert.AreEqual(first, second, 'regenerated dproj must be byte-identical (deterministic GUID)');
end;

procedure TPackageGeneratorTests.Empty_Files_Match_Fails;
var
  spec : IPackageSpec;
begin
  //a glob that matches nothing must fail the definition (no usable bpl).
  spec := MakeSpec(
    '      - project: ./pkg/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.nonexistent]'#13#10) as IPackageSpec;

  Assert.IsFalse(RunGenerator(spec, FRoot), 'generator must fail when no files match');
end;

procedure TPackageGeneratorTests.Project_Outside_The_Package_Fails_And_Writes_Nothing;
var
  spec : IPackageSpec;
  outsideFolder : string;
  logger : TTestLogger;
  loggerIntf : ILogger;
  generator : IPackageProjectGenerator;
begin
  //a sibling of the package folder - '..\' out of it.
  outsideFolder := FRoot + '_outside';
  spec := MakeSpec(
    '      - project: ../' + ExtractFileName(FRoot) + '_outside/GenR.dproj'#13#10 +
    '        kind: runtime'#13#10 +
    '        files: [./src/*.pas]'#13#10) as IPackageSpec;
  logger := TTestLogger.Create;
  loggerIntf := logger;
  generator := TPackageProjectGenerator.Create(loggerIntf);
  try
    Assert.IsFalse(generator.Generate(TCancellationTokenSourceFactory.Create.Token, spec, spec.FindTemplate('default'), FRoot,
                                      TCompilerVersion.Delphi12_0, [TDPMPlatform.Win32, TDPMPlatform.Win64], TDPMPlatform.Win32),
                   'generator must refuse a project outside the package');
    Assert.IsFalse(TDirectory.Exists(outsideFolder), 'nothing may be written outside the package folder');
    Assert.IsTrue(logger.HasError(TErrorCode.E5008_PackageProjectGenerationFailed), logger.Messages.Text);
  finally
    if TDirectory.Exists(outsideFolder) then
      TDirectory.Delete(outsideFolder, true);
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TPackageGeneratorTests);

end.
