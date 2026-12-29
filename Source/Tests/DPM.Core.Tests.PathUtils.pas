unit DPM.Core.Tests.PathUtils;

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TPathUtilsTests = class
  public
    [Test]
    [NamedTestCase('Simple', 'c:\test\foo\..\bar,c:\test\bar')]
    [NamedTestCase('SimpleDot', 'c:\test\foo\.\bar,c:\test\foo\bar')]
    [NamedTestCase('UNC', '\\test\foo\..\bar,\\test\bar')]
    [NamedTestCase('Unrooted', 'test\foo\..\bar,test\bar')]
    [NamedTestCase('ForwardSlashDot', 'c:\test\.\foo\bar,c:\test\foo\bar')]
    [NamedTestCase('MixedSlashesDot', 'c:\test\.\packages/Rad Studio 12/X.dproj,c:\test\packages\Rad Studio 12\X.dproj')]
    [NamedTestCase('AllForwardDot', 'c:/test/./foo/bar,c:\test\foo\bar')]
    //a one character last segment used to be dropped - 'dpm restore C:\work\A' restored all of C:\work.
    [NamedTestCase('OneCharLastSegment', 'c:\src\A,c:\src\A')]
    [NamedTestCase('OneCharFolder', 'c:\a,c:\a')]
    [NamedTestCase('LoneStarKept', 'c:\src\bpl\Win32\*,c:\src\bpl\Win32\*')]
    [NamedTestCase('DotDotRooted', 'c:\x\..\y,c:\y')]
    [NamedTestCase('TrailingDotDot', 'c:\x\y\..\,c:\x\')]
    [NamedTestCase('RootedCantClimbAboveDrive', 'c:\..\x,c:\x')]
    //a relative path keeps the '..'s it can't resolve.
    [NamedTestCase('RelativeLeadingDotDot', '..\a,..\a')]
    [NamedTestCase('RelativeTwoDotDots', '..\..\a,..\..\a')]
    [NamedTestCase('RelativeClimbsPastStart', 'a\..\..\b,..\b')]
    procedure TestCompressRelativePath(const input, expected : string);

    [Test]
    [NamedTestCase('UNCBase1', '\\test,\foo\..\bar,\\test\bar')]
    [NamedTestCase('UNCBase2', '\\test,foo\..\bar,\\test\bar')]
    [NamedTestCase('UNCBase3', '\\test\,foo\..\bar,\\test\bar')]
    [NamedTestCase('UNCBase4', '\\test\,\foo\..\bar,\\test\bar')]
    [NamedTestCase('Rooted', 'c:\test\,foo\..\bar,c:\test\bar')]
    [NamedTestCase('PosixRelative', 'c:\test\,./foo/bar,c:\test\foo\bar')]
    [NamedTestCase('BaseOneCharLast', 'c:\work,A,c:\work\A')]
    [NamedTestCase('DotDotFromDspecFolder', 'c:\work\dpm,..\src\X.dproj,c:\work\src\X.dproj')]
    //a rooted path is not joined to a unc base, any more than to a drive one.
    [NamedTestCase('UNCBaseDrivePath', '\\srv\share,d:\x\y,d:\x\y')]
    [NamedTestCase('UNCBaseUncPathInside', '\\srv\share,\\srv\share\a\..\b,\\srv\share\b')]
    procedure TestCompressRelativePathWithBase(const base, input, expected : string);

    [Test]
    [NamedTestCase('Drive', 'c:\x,true')]
    [NamedTestCase('DriveForwardSlash', 'c:/x,true')]
    [NamedTestCase('Unc', '\\srv\share,true')]
    [NamedTestCase('DoubleBackslashInside', 'x\\y,false')]
    [NamedTestCase('LeadingBackslash', '\x,false')]
    [NamedTestCase('Bare', 'x,false')]
    [NamedTestCase('NotADriveLetter', '[:\x,false')]
    [NamedTestCase('DriveRelative', 'c:x,false')]
    procedure TestIsPathRooted(const value : string; const expected : boolean);

    [Test]
    procedure TestIsRelativePath;

    [Test]
    [NamedTestCase('Subfolder', './source/*.pas,source')]
    [NamedTestCase('Recursive', './source/**/*.pas,source')]
    [NamedTestCase('Nested', './a/b/*.pas,a\b')]
    [NamedTestCase('BackslashInput', '.\src\*.pas,src')]
    [NamedTestCase('NoDotSlash', 'source/*.pas,source')]
    [NamedTestCase('PartialFileName', './source/Test*.pas,source')]
    [NamedTestCase('Question', './source/test?.pas,source')]
    procedure TestGlobBaseDir(const input, expected : string);

    //cases whose expected result is '' (root / single file) - kept out of TestCase
    //to avoid trailing-empty-value parsing differences.
    [Test]
    procedure TestGlobBaseDir_RootOrFile_ReturnsEmpty;

    [Test]
    [NamedTestCase('NewExt', 'foo.dspec,True')]
    [NamedTestCase('LegacyExt', 'foo.dspec.yaml,True')]
    [NamedTestCase('NewExtWithPath', 'c:\packages\MyLib.dspec,True')]
    [NamedTestCase('LegacyExtWithPath', 'c:\packages\MyLib.dspec.yaml,True')]
    [NamedTestCase('PlainYaml', 'foo.yaml,False')]
    [NamedTestCase('UnrelatedExt', 'foo.txt,False')]
    [NamedTestCase('StrayPrefix', 'foo.dspecbak,False')]
    procedure TestIsDspecFile(const fileName : string; const expected : boolean);

    [Test]
    [NamedTestCase('RelativeForwardSlash', 'c:\proj,sub/x.dproj,c:\proj\sub\x.dproj')]
    [NamedTestCase('RelativeParentForwardSlash', 'c:\proj\build,../Source/X.dproj,c:\proj\Source\X.dproj')]
    [NamedTestCase('RelativeDotSlash', 'c:\proj,./X.dproj,c:\proj\X.dproj')]
    [NamedTestCase('RelativeBackslash', 'c:\proj,sub\x.dproj,c:\proj\sub\x.dproj')]
    [NamedTestCase('RootedBackslash', 'c:\proj,d:\abs\X.dproj,d:\abs\X.dproj')]
    //the case that broke `dpm sbom --outdir` - a rooted path written with posix separators
    //is not matched by IsPathRooted, so it used to get appended to the base.
    [NamedTestCase('RootedForwardSlash', 'c:\proj,d:/other/X.dproj,d:\other\X.dproj')]
    [NamedTestCase('BaseTrailingDelimiter', 'c:\proj\,sub/x.dproj,c:\proj\sub\x.dproj')]
    [NamedTestCase('UNCBase', '\\srv\share,sub/x.dproj,\\srv\share\sub\x.dproj')]
    procedure TestToAbsolutePath(const base, input, expected : string);

    [Test]
    procedure TestToAbsolutePath_Empty_ReturnsEmpty;

    //the case that broke `dpm restore <group>` when the group path used posix separators -
    //ExtractFilePath returned 'c:' so every member dproj was looked for under the drive root.
    [Test]
    [NamedTestCase('GroupForwardSlash', 'c:/src/all.groupproj,IDE/App.dproj,c:\src\IDE\App.dproj')]
    [NamedTestCase('GroupBackslash', 'c:\src\all.groupproj,IDE\App.dproj,c:\src\IDE\App.dproj')]
    [NamedTestCase('GroupMixed', 'c:/src/all.groupproj,IDE\App.dproj,c:\src\IDE\App.dproj')]
    [NamedTestCase('MemberParentRelative', 'c:/src/build/all.groupproj,../IDE/App.dproj,c:\src\IDE\App.dproj')]
    [NamedTestCase('MemberDotSlash', 'c:/src/all.groupproj,./App.dproj,c:\src\App.dproj')]
    [NamedTestCase('MemberRootedBackslash', 'c:/src/all.groupproj,d:\abs\App.dproj,d:\abs\App.dproj')]
    [NamedTestCase('MemberRootedForwardSlash', 'c:/src/all.groupproj,d:/abs/App.dproj,d:\abs\App.dproj')]
    [NamedTestCase('UNCGroup', '\\srv\share\all.groupproj,IDE/App.dproj,\\srv\share\IDE\App.dproj')]
    procedure TestResolveRelativeToFile(const baseFile, path, expected : string);

    [Test]
    procedure TestResolveRelativeToFile_EmptyPath_ReturnsEmpty;

    //Paths in a package spec (build/design projects, search paths, copy patterns) must stay inside the
    //package folder - the folder itself counts, a sibling that merely shares its name as a prefix doesn't.
    [Test]
    [NamedTestCase('Child', 'c:\cache\pkg,c:\cache\pkg\src\a.pas,True')]
    [NamedTestCase('FolderItself', 'c:\cache\pkg,c:\cache\pkg,True')]
    [NamedTestCase('FolderTrailingDelimiter', 'c:\cache\pkg\,c:\cache\pkg,True')]
    [NamedTestCase('PathTrailingDelimiter', 'c:\cache\pkg,c:\cache\pkg\src\,True')]
    [NamedTestCase('IgnoresCase', 'c:\cache\pkg,C:\CACHE\PKG\Src\A.pas,True')]
    [NamedTestCase('DotDotStaysInside', 'c:\cache\pkg,c:\cache\pkg\src\..\lib\a.dcu,True')]
    [NamedTestCase('ForwardSlashes', 'c:\cache\pkg,c:/cache/pkg/src/a.pas,True')]
    [NamedTestCase('SiblingWithSamePrefix', 'c:\cache\pkg,c:\cache\pkg2\a.pas,False')]
    [NamedTestCase('Parent', 'c:\cache\pkg,c:\cache,False')]
    [NamedTestCase('DotDotEscapes', 'c:\cache\pkg,c:\cache\pkg\..\other\a.pas,False')]
    [NamedTestCase('DotDotEscapesFromDeep', 'c:\cache\pkg,c:\cache\pkg\src\..\..\..\Windows\a.dll,False')]
    [NamedTestCase('OtherDrive', 'c:\cache\pkg,d:\cache\pkg\a.pas,False')]
    [NamedTestCase('Unc', 'c:\cache\pkg,\\server\share\a.pas,False')]
    procedure TestIsPathInFolder(const folder, path : string; const expected : boolean);

    [Test]
    procedure TestIsPathInFolder_Empty_IsFalse;

    //A spec path is relative to the package folder, '/' or '\' separated, and may start with one separator
    //for the package root ('/packages/X.dproj').
    [Test]
    [NamedTestCase('LeadingSlash', 'c:\cache\pkg,/packages/X.dproj,c:\cache\pkg\packages\X.dproj')]
    [NamedTestCase('LeadingBackslash', 'c:\cache\pkg,\packages\X.dproj,c:\cache\pkg\packages\X.dproj')]
    [NamedTestCase('DotSlash', 'c:\cache\pkg,.\source\Pkg.dproj,c:\cache\pkg\source\Pkg.dproj')]
    [NamedTestCase('Bare', 'c:\cache\pkg,source\Pkg.dproj,c:\cache\pkg\source\Pkg.dproj')]
    [NamedTestCase('DotDotStaysInside', 'c:\cache\pkg,source/../packages/X.dproj,c:\cache\pkg\packages\X.dproj')]
    [NamedTestCase('FolderTrailingDelimiter', 'c:\cache\pkg\,/packages/X.dproj,c:\cache\pkg\packages\X.dproj')]
    [NamedTestCase('Folder', 'c:\cache\pkg,source/,c:\cache\pkg\source\')]
    procedure TestTryResolveInFolder_Inside(const folder, path, expected : string);

    [Test]
    [NamedTestCase('Parent', 'c:\cache\pkg,../Evil.dproj')]
    [NamedTestCase('LeadingSlashParent', 'c:\cache\pkg,/../../Evil.dproj')]
    [NamedTestCase('DeepParent', 'c:\cache\pkg,source/../../../../Windows/System32/Evil.dproj')]
    [NamedTestCase('SiblingWithSamePrefix', 'c:\cache\pkg,../pkg2/Evil.dproj')]
    //absolute paths are refused even when they point inside the package
    [NamedTestCase('AbsoluteInside', 'c:\cache\pkg,c:\cache\pkg\Pkg.dproj')]
    [NamedTestCase('AbsoluteForwardSlash', 'c:\cache\pkg,c:/Windows/Evil.dproj')]
    [NamedTestCase('DriveRelative', 'c:\cache\pkg,c:Evil.dproj')]
    [NamedTestCase('UncForwardSlash', 'c:\cache\pkg,//server/share/Evil.dproj')]
    [NamedTestCase('Unc', 'c:\cache\pkg,\\server\share\Evil.dproj')]
    [NamedTestCase('LongPathPrefix', 'c:\cache\pkg,\\?\c:\cache\pkg\Pkg.dproj')]
    procedure TestTryResolveInFolder_Refused(const folder, path : string);
  end;

implementation

uses
  System.SysUtils,
  DPM.Core.Utils.Path;

{ TPathUtilsTests }

procedure TPathUtilsTests.TestCompressRelativePath(const input,  expected: string);
var
  actual : string;
begin
  actual := TPathUtils.CompressRelativePath(input);
  Assert.AreEqual(expected, actual);
end;

procedure TPathUtilsTests.TestIsPathRooted(const value : string; const expected : boolean);
begin
  Assert.AreEqual(expected, TPathUtils.IsPathRooted(value), value);
end;

procedure TPathUtilsTests.TestCompressRelativePathWithBase(const base, input, expected: string);
var
  actual : string;
begin
  actual := TPathUtils.CompressRelativePath(Trim(base), Trim(input));
  Assert.AreEqual(Trim(expected), actual);
end;

function IsRelativePath2(const Path: string): Boolean;
var
  L: Integer;
begin
  L := Length(Path);
  Result := (L > 0) and (Path[1] <> PathDelim)
    {$IFDEF MSWINDOWS}and (L > 1) and (Path[2] <> ':'){$ENDIF MSWINDOWS};
end;

procedure TPathUtilsTests.TestIsRelativePath;
begin
//  Assert.IsTrue((IsRelativePath2('\\..\test')));
    Assert.IsFalse((TPathUtils.IsRelativePath('\\..\test')));
end;

procedure TPathUtilsTests.TestGlobBaseDir(const input, expected : string);
begin
  Assert.AreEqual(Trim(expected), TPathUtils.GlobBaseDir(Trim(input)));
end;

procedure TPathUtilsTests.TestGlobBaseDir_RootOrFile_ReturnsEmpty;
begin
  Assert.AreEqual('', TPathUtils.GlobBaseDir('./*.pas'));
  Assert.AreEqual('', TPathUtils.GlobBaseDir('*.pas'));
  Assert.AreEqual('', TPathUtils.GlobBaseDir('./LICENSE'));
end;

procedure TPathUtilsTests.TestToAbsolutePath(const base, input, expected : string);
begin
  Assert.AreEqual(Trim(expected), TPathUtils.ToAbsolutePath(Trim(input), Trim(base)));
end;

procedure TPathUtilsTests.TestToAbsolutePath_Empty_ReturnsEmpty;
begin
  Assert.AreEqual('', TPathUtils.ToAbsolutePath('', 'c:\proj'));
  Assert.AreEqual('', TPathUtils.ToAbsolutePath('   ', 'c:\proj'));
end;

procedure TPathUtilsTests.TestResolveRelativeToFile(const baseFile, path, expected : string);
begin
  Assert.AreEqual(Trim(expected), TPathUtils.ResolveRelativeToFile(Trim(baseFile), Trim(path)), false);
end;

procedure TPathUtilsTests.TestResolveRelativeToFile_EmptyPath_ReturnsEmpty;
begin
  Assert.AreEqual('', TPathUtils.ResolveRelativeToFile('c:\src\all.groupproj', ''), false);
  Assert.AreEqual('', TPathUtils.ResolveRelativeToFile('c:\src\all.groupproj', '   '), false);
end;

procedure TPathUtilsTests.TestIsDspecFile(const fileName : string; const expected : boolean);
begin
  Assert.AreEqual(expected, TPathUtils.IsDspecFile(Trim(fileName)));
end;

procedure TPathUtilsTests.TestIsPathInFolder(const folder, path : string; const expected : boolean);
begin
  Assert.AreEqual(expected, TPathUtils.IsPathInFolder(folder, path), folder + ' / ' + path);
end;

procedure TPathUtilsTests.TestIsPathInFolder_Empty_IsFalse;
begin
  Assert.IsFalse(TPathUtils.IsPathInFolder('', 'c:\cache\pkg\a.pas'), 'no folder');
  Assert.IsFalse(TPathUtils.IsPathInFolder('c:\cache\pkg', ''), 'no path');
end;

procedure TPathUtilsTests.TestTryResolveInFolder_Inside(const folder, path, expected : string);
var
  resolved : string;
begin
  Assert.IsTrue(TPathUtils.TryResolveInFolder(folder, path, resolved), path);
  Assert.AreEqual(expected, resolved, true, path);
end;

procedure TPathUtilsTests.TestTryResolveInFolder_Refused(const folder, path : string);
var
  resolved : string;
begin
  Assert.IsFalse(TPathUtils.TryResolveInFolder(folder, path, resolved), path + ' resolved to ' + resolved);
  Assert.AreEqual('', resolved, 'nothing to use when refused');
end;

initialization
  TDUnitX.RegisterTestFixture(TPathUtilsTests);

end.
