unit DPM.Core.Tests.IDE.Types;

// Tests for the parts of the package list that need no IDE.

interface

uses
  DUnitX.TestFramework;

type
  {$M+}
  [TestFixture]
  TInstalledPackageMatchesTests = class
  published
    procedure Everything_Matches_Without_Search_Text;
    procedure The_Id_May_Contain_The_Text;
    //the server also finds packages by their description, tags and readme.
    procedure A_Package_The_Search_Found_Matches_Whatever_Its_Id;
    procedure Other_Packages_Do_Not_Match;
    //the list is shown before the search has an answer.
    procedure Only_The_Id_Counts_Until_The_Search_Has_An_Answer;
  end;

implementation

uses
  Spring.Collections,
  DPM.IDE.Types;

{ TInstalledPackageMatchesTests }

function Found(const ids : array of string) : ISet<string>;
var
  i : integer;
begin
  result := CreatePackageIdSet;
  for i := Low(ids) to High(ids) do
    result.Add(ids[i]);
end;

procedure TInstalledPackageMatchesTests.Everything_Matches_Without_Search_Text;
begin
  Assert.IsTrue(InstalledPackageMatches('VSoft.YAML', '', nil));
  Assert.IsTrue(InstalledPackageMatches('VSoft.YAML', '', Found(['Other.Package'])));
end;

procedure TInstalledPackageMatchesTests.The_Id_May_Contain_The_Text;
begin
  Assert.IsTrue(InstalledPackageMatches('VSoft.JsonDataObjects', 'json', Found([])));
end;

procedure TInstalledPackageMatchesTests.A_Package_The_Search_Found_Matches_Whatever_Its_Id;
begin
  Assert.IsTrue(InstalledPackageMatches('VSoft.YAML', 'json', Found(['NesLib.Json', 'VSoft.YAML'])));
  Assert.IsTrue(InstalledPackageMatches('vsoft.yaml', 'json', Found(['VSoft.YAML'])), 'ids ignore case');
end;

procedure TInstalledPackageMatchesTests.Other_Packages_Do_Not_Match;
begin
  Assert.IsFalse(InstalledPackageMatches('VSoft.Uri', 'json', Found(['NesLib.Json', 'VSoft.YAML'])));
end;

procedure TInstalledPackageMatchesTests.Only_The_Id_Counts_Until_The_Search_Has_An_Answer;
begin
  Assert.IsTrue(InstalledPackageMatches('VSoft.JsonDataObjects', 'json', nil));
  Assert.IsFalse(InstalledPackageMatches('VSoft.YAML', 'json', nil));
end;

initialization
  TDUnitX.RegisterTestFixture(TInstalledPackageMatchesTests);

end.
