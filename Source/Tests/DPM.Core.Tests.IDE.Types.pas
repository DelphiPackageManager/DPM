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

  [TestFixture]
  TComparePackageRanksTests = class
  published
    procedure The_Order_Of_The_Search_Results_Counts;
    procedure Packages_The_Search_Did_Not_Find_Come_Last_By_Id;
  end;

implementation

uses
  Spring.Collections,
  DPM.IDE.Types;

{ TInstalledPackageMatchesTests }

function Found(const ids : array of string) : IDictionary<string, integer>;
var
  i : integer;
begin
  result := CreatePackageRanks;
  for i := Low(ids) to High(ids) do
    result.Add(ids[i], i);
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

{ TComparePackageRanksTests }

function Sorted(const ids : array of string; const ranks : IDictionary<string, integer>) : string;
var
  list : IList<string>;
  id : string;
begin
  list := TCollections.CreateList<string>;
  for id in ids do
    list.Add(id);
  list.Sort(
    function(const Left, Right : string) : integer
    begin
      result := ComparePackageRanks(Left, Right, ranks);
    end);
  result := '';
  for id in list do
    result := result + id + ' ';
end;

procedure TComparePackageRanksTests.The_Order_Of_The_Search_Results_Counts;
begin
  Assert.AreEqual('VSoft.JsonDataObjects vsoft.yaml VSoft.HttpClient ',
    Sorted(['VSoft.HttpClient', 'VSoft.JsonDataObjects', 'vsoft.yaml'],
      Found(['NesLib.Json', 'VSoft.JsonDataObjects', 'VSoft.YAML', 'VSoft.HttpClient'])), false);
end;

procedure TComparePackageRanksTests.Packages_The_Search_Did_Not_Find_Come_Last_By_Id;
begin
  Assert.AreEqual('VSoft.YAML A.Json B.Json ',
    Sorted(['B.Json', 'VSoft.YAML', 'A.Json'], Found(['VSoft.YAML'])), false);
end;

initialization
  TDUnitX.RegisterTestFixture(TInstalledPackageMatchesTests);
  TDUnitX.RegisterTestFixture(TComparePackageRanksTests);

end.
