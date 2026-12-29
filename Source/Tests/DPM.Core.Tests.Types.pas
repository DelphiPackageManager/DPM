unit DPM.Core.Tests.Types;

interface

uses
  DPM.Core.Types,
  DUnitX.TestFramework;

type
  {$M+}
  [TestFixture]
  TCoreTypesTests = class

  public
    //    [SetupFixture]
    //    procedure FixtureSetup;
    //
    //    [TearDownFixture]
    //    procedure FixtureTearDown;
    [Test]
    [NamedTestCase('XE2', 'XE2')]
    [NamedTestCase('XE3', 'XE3')]
    [NamedTestCase('XE4', 'XE4')]
    [NamedTestCase('XE5', 'XE5')]
    [NamedTestCase('XE6', 'XE6')]
    [NamedTestCase('XE7', 'XE7')]
    [NamedTestCase('XE8', 'XE8')]
    [NamedTestCase('delphiXE8', 'XE8')]
    [NamedTestCase('10.0', '10.0')]
    [NamedTestCase('10.1', '10.1')]
    [NamedTestCase('10.2', '10.2')]
    [NamedTestCase('10.3', '10.3')]
    [NamedTestCase('10.4', '10.4')]
    [NamedTestCase('delphi10.4', '10.4')]
    procedure TestStringToCompiler(const value :string);

    [Test]
    [NamedTestCase('11', '11,Delphi11_0')]
    [NamedTestCase('12', '12,Delphi12_0')]
    [NamedTestCase('13', '13,Delphi13_0')]
    [NamedTestCase('10', '10,Delphi10_0')]
    [NamedTestCase('10', '10,Delphi10_0')]
    [NamedTestCase('delphi10', 'delphi10,Delphi10_0')]
    [NamedTestCase('11.0', '11.0,Delphi11_0')]
    [NamedTestCase('DELPHI12', 'DELPHI12,Delphi12_0')]
    [NamedTestCase('12.3', '12.3,Delphi12_0')]
    [NamedTestCase('11.2', '11.2,Delphi11_0')]
    [NamedTestCase('13.1', '13.1,Delphi13_0')]
    procedure TestStringToCompilerMajorOnly(const value : string; const expected : string);

    [Test]
    [NamedTestCase('XE2', 'XE2,XE2')]
    [NamedTestCase('10.0', '10.0,100')]
    [NamedTestCase('10.1', '10.1,101')]
    [NamedTestCase('10.2', '10.2,102')]
    [NamedTestCase('10.3', '10.3,103')]
    [NamedTestCase('10.4', '10.4,104')]
    [NamedTestCase('11.0', '11.0,110')]
    [NamedTestCase('12.0', '12.0,120')]
    [NamedTestCase('13.0', '13.0,130')]
    procedure TestCompilerToShortVersion(const value : string; const expected : string);

    //Win64x ("Windows 64-bit (Modern)", 12.1+) - distinct platform, binary-compatible with Win64.
    [Test]
    procedure Win64x_Parses_To_Distinct_Platform;
    [Test]
    procedure Win64x_Round_Trips_Through_String;
    [Test]
    procedure Win64x_Is_64_Bit;
    [Test]
    procedure Win64x_Has_Display_String;
    [Test]
    [NamedTestCase('Delphi12_0', 'Delphi12_0')]
    [NamedTestCase('Delphi13_0', 'Delphi13_0')]
    procedure AllPlatforms_Includes_Win64x(const compiler : string);
    [Test]
    procedure Win64_Package_Satisfies_Win64x_Target;
    [Test]
    procedure Win64x_Package_Satisfies_Win64_Target;
    [Test]
    procedure ResolveCompatiblePlatform_Prefers_Direct_Match;
    [Test]
    procedure ResolveCompatiblePlatform_Falls_Back_To_Counterpart;
    [Test]
    procedure PlatformSatisfiedBy_False_When_No_Compatible_Platform;

    //a ProjectVersion DPM can't map is an unknown compiler for the caller to report - not an exception.
    [Test]
    [NamedTestCase('TooOld', '12.0')]
    [NamedTestCase('TooNew', '21.1')]
    [NamedTestCase('Blank', '   ')]
    [NamedTestCase('NotANumber', 'abc')]
    procedure ProjectVersion_It_Cannot_Map_Is_Unknown(const value : string);
    [Test]
    procedure ProjectVersion_Maps_A_Known_Version;
  end;

implementation

uses
  System.TypInfo;

{ TCoreTypesTests }

procedure TCoreTypesTests.TestStringToCompiler(const value :string);
var
  compilerVersion :TCompilerVersion;
begin
  //Round-trip via the short (user-facing) form. CompilerToString returns the prefixed
  //internal form ('delphixe2', 'delphi10.0') used for on-disk paths and is intentionally
  //asymmetric with the input; CompilerNoPrefix is the public-facing inverse.
  compilerVersion := StringToCompilerVersion(value);
  Assert.AreEqual(value, CompilerNoPrefix(compilerVersion));
end;

procedure TCoreTypesTests.TestStringToCompilerMajorOnly(const value : string; const expected : string);
var
  compilerVersion : TCompilerVersion;
  expectedVersion : TCompilerVersion;
begin
  //Lenient parsing: bare majors (11/12/13/10) and 11+ point/update forms (12.3 = 12.0 Update 3)
  //collapse to the major's _0 enum. CompilerNoPrefix can't round-trip these (it returns the
  //point form), so assert the resulting enum directly.
  expectedVersion := TCompilerVersion(GetEnumValue(TypeInfo(TCompilerVersion), expected));
  compilerVersion := StringToCompilerVersion(value);
  Assert.AreEqual(Ord(expectedVersion), Ord(compilerVersion));
end;

procedure TCoreTypesTests.TestCompilerToShortVersion(const value : string; const expected : string);
var
  compilerVersion : TCompilerVersion;
begin
  //CompilerToShortVersion drops the prefix and the point: "10.4" -> "104", "11.0" -> "110",
  //"XE2" -> "XE2". Used by the $compilershortversion$ token for D100/D104/D110 folder schemes.
  compilerVersion := StringToCompilerVersion(value);
  Assert.AreEqual(expected, CompilerToShortVersion(compilerVersion));
end;

procedure TCoreTypesTests.Win64x_Parses_To_Distinct_Platform;
begin
  //Win64x must parse to its own enum value, not be collapsed to Win64 - the project's platform
  //identity has to survive so DPM writes the correct $(Platform)=='Win64x' search-path condition.
  Assert.AreEqual(Ord(TDPMPlatform.Win64x), Ord(StringToDPMPlatform('Win64x')));
  Assert.AreNotEqual(Ord(TDPMPlatform.Win64), Ord(StringToDPMPlatform('Win64x')));
end;

procedure TCoreTypesTests.Win64x_Round_Trips_Through_String;
begin
  Assert.AreEqual(Ord(TDPMPlatform.Win64x), Ord(StringToDPMPlatform(DPMPlatformToString(TDPMPlatform.Win64x))));
end;

procedure TCoreTypesTests.Win64x_Is_64_Bit;
begin
  Assert.AreEqual('64', DPMPlatformBitness(TDPMPlatform.Win64x));
end;

procedure TCoreTypesTests.Win64x_Has_Display_String;
begin
  //Must not raise (the case statement previously had no Win64x entry).
  Assert.AreEqual('Windows 64-bit (Modern)', DPMPlatformToDisplayString(TDPMPlatform.Win64x));
end;

procedure TCoreTypesTests.AllPlatforms_Includes_Win64x(const compiler : string);
var
  compilerVersion : TCompilerVersion;
begin
  compilerVersion := TCompilerVersion(GetEnumValue(TypeInfo(TCompilerVersion), compiler));
  Assert.IsTrue(TDPMPlatform.Win64x in AllPlatforms(compilerVersion));
end;

procedure TCoreTypesTests.Win64_Package_Satisfies_Win64x_Target;
begin
  //A Win64-only package can satisfy a Win64x project target (binaries are interchangeable).
  Assert.IsTrue(PlatformSatisfiedBy(TDPMPlatform.Win64x, [TDPMPlatform.Win32, TDPMPlatform.Win64]));
end;

procedure TCoreTypesTests.Win64x_Package_Satisfies_Win64_Target;
begin
  Assert.IsTrue(PlatformSatisfiedBy(TDPMPlatform.Win64, [TDPMPlatform.Win32, TDPMPlatform.Win64x]));
end;

procedure TCoreTypesTests.ResolveCompatiblePlatform_Prefers_Direct_Match;
begin
  //When the wanted platform is directly available it must be returned as-is, not remapped.
  Assert.AreEqual(Ord(TDPMPlatform.Win64x),
    Ord(ResolveCompatiblePlatform(TDPMPlatform.Win64x, [TDPMPlatform.Win64, TDPMPlatform.Win64x])));
end;

procedure TCoreTypesTests.ResolveCompatiblePlatform_Falls_Back_To_Counterpart;
begin
  Assert.AreEqual(Ord(TDPMPlatform.Win64),
    Ord(ResolveCompatiblePlatform(TDPMPlatform.Win64x, [TDPMPlatform.Win32, TDPMPlatform.Win64])));
  Assert.AreEqual(Ord(TDPMPlatform.Win64x),
    Ord(ResolveCompatiblePlatform(TDPMPlatform.Win64, [TDPMPlatform.Win32, TDPMPlatform.Win64x])));
end;

procedure TCoreTypesTests.PlatformSatisfiedBy_False_When_No_Compatible_Platform;
begin
  //The compatibility rule is Win64<->Win64x only - it must not bridge unrelated platforms.
  Assert.IsFalse(PlatformSatisfiedBy(TDPMPlatform.Win64x, [TDPMPlatform.Win32, TDPMPlatform.Linux64]));
end;

procedure TCoreTypesTests.ProjectVersion_It_Cannot_Map_Is_Unknown(const value : string);
var
  compiler : TCompilerVersion;
  versions : string;
begin
  compiler := ProjectVersionToCompilerVersion(value);
  Assert.IsTrue(compiler = TCompilerVersion.UnknownVersion, '[' + value + '] gave ' + CompilerToString(compiler));
  Assert.IsFalse(IsAmbigousProjectVersion(value, versions));
end;

procedure TCoreTypesTests.ProjectVersion_Maps_A_Known_Version;
begin
  Assert.IsTrue(ProjectVersionToCompilerVersion('20.1') = TCompilerVersion.Delphi12_0);
  Assert.IsTrue(ProjectVersionToCompilerVersion('13.4') = TCompilerVersion.DelphiXE2);
end;

initialization
  TDUnitX.RegisterTestFixture(TCoreTypesTests);

end.

