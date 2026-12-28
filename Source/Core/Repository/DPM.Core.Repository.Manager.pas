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
{  you may not use this file except in compliance with the License.         }
{  You may obtain a copy of the License at                                  }
{                                                                           }
{      http://www.apache.org/licenses/LICENSE-2.0                           }
{                                                                           }
{  Unless required by applicable law or agreed to in writing, software      }
{  distributed under the License is distributed on an "AS IS" BASIS,        }
{  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. }
{  See the License for the specific language governing permissions and      }
{  limitations under the License.                                           }
{                                                                           }
{***************************************************************************}

unit DPM.Core.Repository.Manager;

interface

uses
  System.Generics.Defaults,
  Spring.Collections,
  VSoft.CancellationToken,
  DPM.Core.Types,
  DPM.Core.Dependency.Version,
  DPM.Core.Logging,
  DPM.Core.Options.Search,
  DPM.Core.Options.Push,
  DPM.Core.Configuration.Interfaces,
  DPM.Core.Package.Interfaces,
  DPM.Core.Repository.Interfaces,
  DPM.Core.Repository.RequestCache,
  System.SyncObjs;

type
  //The IDE asks the manager from many threads at once (TAsync), so : the repository list is built afresh when
  //the configuration changes and published under FLock - never changed once published, and a repository in it
  //never reconfigured, so a query can use the list it took while another rebuilds it. What a query found
  //(unavailable sources, each repository's LastError) belongs to the thread that ran it.
  TPackageRepositoryManager = class(TInterfacedObject, IPackageRepositoryManager)
  private
    FLogger : ILogger;
    FLock : TCriticalSection;
    FConfiguration : IConfiguration;
    FRepositories : IList<IPackageRepository>;
    //what each repository in FRepositories was configured from (by lowercase name), and the whole configuration.
    FRepositoryFingerprints : IDictionary<string, string>;
    FConfigurationFingerprint : string;
    FConfigured : boolean;
    FRepoFactory : IPackageRepositoryFactory;
    FRequestCache : TRepositoryRequestCache;
    //the sources the current query could not use, by thread - see UnavailableSources.
    FUnavailable : IDictionary<Cardinal, string>;
    //the published repository list - a query iterates what it took, whatever happens to FRepositories meanwhile.
    function CurrentRepositories : IList<IPackageRepository>;
    //starts a query : forgets which sources failed this thread's last one.
    procedure BeginRequest;
    //after asking a repository : a source that failed a query is a warning - another source may have the
    //answer, and the caller decides whether finding nothing is an error.
    procedure NoteUnavailable(const repo : IPackageRepository);
  protected
    function Initialize(const configuration : IConfiguration) : boolean;
    function HasSources: Boolean;
    function UnavailableSources : string;

//    function InternalGetLatestVersions(const cancellationToken : ICancellationToken; const installedPackages : IList<IPackageId>; const platform : TDPMPlatform; const compilerVersion : TCompilerVersion) : IDictionary<string, IPackageLatestVersionInfo>;


    function GetRepositories : IList<IPackageRepository>;
    function GetRepositoryByName(const value : string) : IPackageRepository;

    //report : Initialize says why a source is not valid - every other caller just stops.
    function UpdateRepositories(const report : boolean = false) : boolean;


    //UI specific stuff
    //TODO : Implement skip/take!
    function GetPackageFeed(const cancelToken : ICancellationToken; const options : TSearchOptions; const compilerVersion : TCompilerVersion) : IPackageSearchResult;
    function GetInstalledPackageFeed(const cancelToken : ICancellationToken; const options : TSearchOptions; const installedPackages : IList<IPackageIdentity>) : IList<IPackageSearchResultItem>;
    //
    function GetPackageMetaData(const cancellationToken : ICancellationToken; const packageId : string; const packageVersion : string; const compilerVersion : TCompilerVersion; const sources : string = '') : IPackageSearchResultItem;


    function FindLatestVersion(const cancellationToken : ICancellationToken; const id : string; const compilerVersion : TCompilerVersion; const version : TPackageVersion; const includePrerelease : boolean; const sources : string) : IPackageInfo;



    function DownloadPackage(const cancellationToken : ICancellationToken; const packageIdentity : IPackageInfo; const localFolder : string; var fileName : string) : boolean;
    function TryGetSourceType(const sourceName : string; out sourceType : TSourceType) : boolean;
    function InstallPackageInPlace(const cancellationToken : ICancellationToken; const packageInfo : IPackageInfo; const targetDir : string) : boolean;
    function GetPackageInfo(const cancellationToken : ICancellationToken; const packageId : IPackageIdentity) : IPackageInfo;
    function GetPackageIcon(const cancelToken : ICancellationToken; const source : string; const packageId : string; const packageVersion : string; const compilerVersion : TCompilerVersion; out noIcon : boolean) : IPackageIcon;
    function GetPackageReadMe(const cancellationToken : ICancellationToken; const source : string; const packageId : string; const packageVersion : string; const compilerVersion : TCompilerVersion) : string;
    function GetPackageVersions(const cancellationToken : ICancellationToken; const compilerVersion : TCompilerVersion; const packageId : string; const includePrerelease : boolean; const sources : string = '') : IList<TPackageVersion>; overload;

    function GetPackageVersionsWithDependencies(const cancellationToken : ICancellationToken; const compilerVersion : TCompilerVersion;
                                                const packageId : string; const versionRange : TVersionRange; const includePrerelease : boolean ) : IList<IPackageInfo>;

    procedure BeginRequestCache;
    procedure EndRequestCache;

    //commands
    function Push(const cancellationToken : ICancellationToken; const pushOptions : TPushOptions) : Boolean;
    function List(const cancellationToken : ICancellationToken; const options : TSearchOptions) : IList<IPackageListItem>;

  public
    constructor Create(const logger : ILogger; const repoFactory : IPackageRepositoryFactory);
    destructor Destroy; override;
  end;

implementation

uses
  System.Classes,
  System.SysUtils,
  System.StrUtils,
  Spring.Collections.Extensions,
  VSoft.URI,
  DPM.Core.Diagnostics,
  DPM.Core.Constants,
  WinApi.Windows,
  DPM.Core.Utils.System,
  DPM.Core.Utils.Strings,
  DPM.Core.Package.SearchResults;

//The source names a --sources value lists (comma separated, trimmed), for IndexOf - which is case insensitive,
//like source names. A name may contain a space, so the list is not split on spaces.
function SourceNameList(const sources : string) : TStringList;
var
  names : TArray<string>;
  i : integer;
begin
  result := TStringList.Create;
  names := TStringUtils.SplitTrimmed(sources, ',');
  for i := 0 to High(names) do
    result.Add(names[i]);
end;

function FindRepository(const repositories : IList<IPackageRepository>; const name : string) : IPackageRepository;
var
  candidate : IPackageRepository;
begin
  result := nil;
  for candidate in repositories do
  begin
    if SameText(candidate.Name, name) then
      exit(candidate);
  end;
end;

{ TRespositoryManager }

constructor TPackageRepositoryManager.Create(const logger : ILogger; const repoFactory : IPackageRepositoryFactory);
begin
  inherited Create;
  FLogger := logger;
  FLock := TCriticalSection.Create;
  FRepoFactory := repoFactory;
  FRepositories := TCollections.CreateList<IPackageRepository>;
  FRepositoryFingerprints := TCollections.CreateDictionary<string, string>;
  FUnavailable := TCollections.CreateDictionary<Cardinal, string>;
  FRequestCache := TRepositoryRequestCache.Create;
end;

destructor TPackageRepositoryManager.Destroy;
begin
  FRequestCache.Free;
  FLock.Free;
  inherited;
end;

function TPackageRepositoryManager.CurrentRepositories : IList<IPackageRepository>;
begin
  FLock.Enter;
  try
    result := FRepositories;
  finally
    FLock.Leave;
  end;
end;

procedure TPackageRepositoryManager.BeginRequestCache;
begin
  FRequestCache.BeginScope;
end;

procedure TPackageRepositoryManager.EndRequestCache;
begin
  FRequestCache.EndScope;
end;

function TPackageRepositoryManager.DownloadPackage(const cancellationToken : ICancellationToken; const packageIdentity : IPackageInfo; const localFolder : string; var fileName : string) : boolean;
var
  repo : IPackageRepository;
  failures : string;
  failureCode : TErrorCode;
begin
  FLogger.Debug('TPackageRepositoryManager.DownloadPackage');
  result := false;
  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if packageIdentity.SourceName <> '' then
  begin
    repo := GetRepositoryByName(packageIdentity.SourceName);
    if repo = nil then
    begin
      FLogger.Error(TErrorCode.E1003_UnknownSource, 'Unable to download [' + packageIdentity.ToString + '] - its source [' + packageIdentity.SourceName + '] is not configured.');
      exit;
    end;
    result := repo.DownloadPackage(cancellationToken, packageIdentity, localFolder, fileName);
    if result or cancellationToken.IsCancelled then
      exit;
    if repo.LastError <> '' then
      FLogger.Error(repo.LastErrorCode, 'Unable to download [' + packageIdentity.ToString + '] - source [' + repo.Name + '] ' + repo.LastError)
    else
      FLogger.Error(TErrorCode.E1201_PackageDownloadFailed, 'Unable to download [' + packageIdentity.ToString + '] - it was not found on source [' + repo.Name + '].');
    exit;
  end;

  //try each source - one that fails only matters if no other has the package.
  failures := '';
  failureCode := TErrorCode.E1201_PackageDownloadFailed;
  for repo in CurrentRepositories do
  begin
    if not repo.Enabled then
      continue;
    if cancellationToken.IsCancelled then
      exit;
    result := repo.DownloadPackage(cancellationToken, packageIdentity, localFolder, fileName);
    if result then
      break;
    if repo.LastError <> '' then
    begin
      if failures <> '' then
        failures := failures + '; ';
      failures := failures + 'source [' + repo.Name + '] ' + repo.LastError;
      failureCode := repo.LastErrorCode;
    end;
  end;
  if cancellationToken.IsCancelled then
    exit;
  if result then
  begin
    if failures <> '' then
      FLogger.Warning(TWarningCode.W1004_SourceUnavailable, 'Downloaded [' + packageIdentity.ToString + '], but ' + failures);
    exit;
  end;
  if failures <> '' then
    FLogger.Error(failureCode, 'Unable to download [' + packageIdentity.ToString + '] - ' + failures)
  else
    FLogger.Error(TErrorCode.E1201_PackageDownloadFailed, 'Unable to download [' + packageIdentity.ToString + '] - it was not found on any source.');
end;

function TPackageRepositoryManager.FindLatestVersion(const cancellationToken: ICancellationToken; const id: string; const compilerVersion: TCompilerVersion; const version: TPackageVersion; const includePrerelease : boolean; const sources : string): IPackageInfo;
var
  repo : IPackageRepository;
  sourcesList : TStringList;
//  i : integer;
  packages : IList<IPackageInfo>;
  package : IPackageInfo;
  currentPackage : IPackageInfo;

begin
  Assert(FConfiguration <> nil);

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if sources <> '' then
  begin
    sourcesList := SourceNameList(sources);
  end
  else
    sourcesList := nil;

  currentPackage := nil;
  packages := TCollections.CreateList<IPackageInfo>;
  try
    for repo in CurrentRepositories do
    begin
      if cancellationToken.IsCancelled then
        exit;
      if not repo.Enabled then
        continue;

      if sourcesList <> nil then
      begin
        if sourcesList.IndexOf(repo.Name) = -1 then
          continue;
      end;
      package := repo.FindLatestVersion(cancellationToken, id, compilerVersion, version, includePrerelease);
      NoteUnavailable(repo);
      if cancellationToken.IsCancelled then
        exit;

      if package <> nil then
      begin

        if not version.IsEmpty then
        begin
          if package.Version = version then //we found what we are looking for
            exit(package);
        end;
        if currentPackage <> nil then
        begin
          if package.Version > currentPackage.Version then
            currentPackage := package;
        end
        else
          currentPackage := package;
      end;

      result := currentPackage;
    end;
  finally
    if sourcesList <> nil then
      sourcesList.Free;
  end;


end;

function TPackageRepositoryManager.GetInstalledPackageFeed(const cancelToken : ICancellationToken; const options : TSearchOptions; const installedPackages : IList<IPackageIdentity>) : IList<IPackageSearchResultItem>;
var
  packageResults : IPackageSearchResult;
  packages : IDictionary<string, IPackageSearchResultItem>;
  package : IPackageSearchResultItem;
  repo : IPackageRepository;
  i : integer;
  id : string;
begin
  Assert(FConfiguration <> nil);
  Assert(installedPackages <> nil);
  result := TCollections.CreateList<IPackageSearchResultItem>;
  //nothing to do so justr return empty list.
  if not installedPackages.Any then
    exit;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if installedPackages.Count = 0 then
    exit;

  packages := TCollections.CreateDictionary<string, IPackageSearchResultItem>;

  //loop through enabled repo and get the feed.. then combine to get latest versions
  for repo in CurrentRepositories do
  begin
    if not repo.Enabled then
      continue;
    if cancelToken.IsCancelled then
      exit;
      
    packageResults := repo.GetPackageFeedByIds(cancelToken, installedPackages, options.CompilerVersion );
    NoteUnavailable(repo);
    for i := 0 to packageResults.Results.Count -1 do
    begin
      if cancelToken.IsCancelled then
        exit;

      id := LowerCase(packageResults.Results[i].Id);
      if packages.ContainsKey(id) then
      begin
        package := packages[id]; //don't use extract!
        //if we already have this package from another repo then compare versions
        if packageResults.Results[i].LatestVersion > package.LatestVersion then
          package.LatestVersion := packageResults.Results[i].LatestVersion;
        if packageResults.Results[i].LatestStableVersion > package.LatestStableVersion then
          package.LatestStableVersion := packageResults.Results[i].LatestStableVersion;
      end
      else
        packages[id] := packageResults.Results[i];
    end;
  end;

  result := TCollections.CreateList<IPackageSearchResultItem>;
  result.AddRange(packages.Values);
  result.Sort(
    function(const left, right : IPackageSearchResultItem) : integer
    begin
      result := CompareText(left.Id, right.id);
    end);

end;


//Every package once, at its highest version, sorted by id.
function MergeById(const feeds : IList<IPackageSearchResult>) : IList<IPackageSearchResultItem>;
var
  all : IList<IPackageSearchResultItem>;
  feed : IPackageSearchResult;
  item : IPackageSearchResultItem;
  last : integer;
begin
  all := TCollections.CreateList<IPackageSearchResultItem>;
  for feed in feeds do
    all.AddRange(feed.Results);
  all.Sort(
    function(const Left, Right : IPackageSearchResultItem) : integer
    begin
      result := CompareText(Left.Id, Right.Id);
    end);

  result := TCollections.CreateList<IPackageSearchResultItem>;
  for item in all do
  begin
    last := result.Count - 1;
    if (last < 0) or (not SameText(result[last].Id, item.Id)) then
      result.Add(item)
    else if item.Version > result[last].Version then
      result[last] := item;
  end;
end;

//Every package once, at its highest version, in the order of the sources : the first result of each source, then
//the second of each, and so on. Asking the sources for more only adds to the end, so pages cut from this join up.
function MergeByPosition(const feeds : IList<IPackageSearchResult>) : IList<IPackageSearchResultItem>;
var
  indexes : IDictionary<string, integer>;
  feed : IPackageSearchResult;
  item : IPackageSearchResultItem;
  position : integer;
  longest : integer;
  index : integer;
begin
  result := TCollections.CreateList<IPackageSearchResultItem>;
  indexes := TCollections.CreateDictionary<string, integer>;
  longest := 0;
  for feed in feeds do
    if feed.Results.Count > longest then
      longest := feed.Results.Count;

  for position := 0 to longest - 1 do
  begin
    for feed in feeds do
    begin
      if position >= feed.Results.Count then
        continue;
      item := feed.Results[position];
      if not indexes.TryGetValue(LowerCase(item.Id), index) then
      begin
        indexes[LowerCase(item.Id)] := result.Count;
        result.Add(item);
      end
      else if item.Version > result[index].Version then
        result[index] := item;
    end;
  end;
end;

function TPackageRepositoryManager.GetPackageFeed(const cancelToken : ICancellationToken; const options : TSearchOptions; const compilerVersion : TCompilerVersion) : IPackageSearchResult;
var
  repo : IPackageRepository;
  sources : TStringList;
  searchResult : IPackageSearchResult;
  feeds : IList<IPackageSearchResult>;
  distinctResults : IList<IPackageSearchResultItem>;
  queried : IList<IPackageRepository>;
  sourceOptions : TSearchOptions;
  totalCount : Int64;
  sourceTotal : Int64;
  received : Int64;
  skip : integer;
  page : IEnumerable<IPackageSearchResultItem>;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageFeed');

  Assert(FConfiguration <> nil);
  result := TDPMPackageSearchResult.Create(options.Skip, 0);

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if options.Sources <> '' then
  begin
    sources := SourceNameList(options.Sources);
  end
  else
    sources := nil;

  feeds := TCollections.CreateList<IPackageSearchResult>;

  queried := TCollections.CreateList<IPackageRepository>;
  try
    for repo in CurrentRepositories do
    begin
      if not repo.Enabled then
        continue;
      if sources <> nil then
      begin
        if sources.IndexOf(repo.Name) = -1 then
          continue;
      end;
      queried.Add(repo);
    end;
  finally
    if sources <> nil then
      sources.Free;
  end;

  //One source pages itself - a server asked for a page sends just that page, and says how many there are in all.
  //With several, the page is of the merged list : each is asked for everything up to the end of the page, and the
  //page is cut from what they sent between them.
  if queried.Count > 1 then
  begin
    sourceOptions := options.Clone;
    sourceOptions.Skip := 0;
    if options.Take > 0 then
      sourceOptions.Take := options.Skip + options.Take;
    skip := options.Skip;
  end
  else
  begin
    sourceOptions := options;
    skip := 0;
  end;
  totalCount := 0;
  received := 0;
  try
    for repo in queried do
    begin
      if cancelToken.IsCancelled then
        exit;
      searchResult := repo.GetPackageFeed(cancelToken, sourceOptions, compilerVersion);
      NoteUnavailable(repo);
      //a source that doesn't say still has at least what it sent.
      sourceTotal := searchResult.TotalCount;
      if sourceTotal < sourceOptions.Skip + searchResult.Results.Count then
        sourceTotal := sourceOptions.Skip + searchResult.Results.Count;
      Inc(totalCount, sourceTotal);
      Inc(received, searchResult.Results.Count);
      if searchResult.PartialMatch and searchResult.Results.Any then
        result.PartialMatch := true;
      feeds.Add(searchResult);
    end;
  finally
    if sourceOptions <> options then
      sourceOptions.Free;
  end;

  //a search is ranked by each source - anything else is a list of packages, by id.
  if Trim(options.SearchTerms) <> '' then
    distinctResults := MergeByPosition(feeds)
  else
    distinctResults := MergeById(feeds);

  page := distinctResults;
  if skip > 0 then
    page := page.Skip(skip);
  if options.Take > 0 then
    page := page.Take(options.Take);
  result.Results.AddRange(page);

  //a package in several sources is in each one's total - take off the ones seen.
  result.TotalCount := totalCount - (received - distinctResults.Count);
end;

function TPackageRepositoryManager.GetPackageIcon(const cancelToken : ICancellationToken; const source, packageId, packageVersion : string;
                                                  const compilerVersion : TCompilerVersion; out noIcon : boolean) : IPackageIcon;
var
  repo : IPackageRepository;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageIcon');
  Assert(FConfiguration <> nil);
  result := nil;
  noIcon := false;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  repo := GetRepositoryByName(source);
  if repo = nil then
  begin
    FLogger.Debug('No repository for source [' + source + '] - no icon.');
    exit;
  end;
  if cancelToken.IsCancelled then
    exit;

  result := repo.GetPackageIcon(cancelToken, packageId, packageVersion, compilerVersion);
  //the source answered without an icon, rather than failing to answer - the caller may remember that.
  noIcon := (result = nil) and (repo.LastError = '') and (not cancelToken.IsCancelled);
  //Icon requests each run on a thread of their own, so a failure noted here would never be cleared by a later
  //request on this thread - and a failed icon is not a reason to tell the user the source is unavailable.
  repo.ClearLastError;
end;

function TPackageRepositoryManager.GetPackageReadMe(const cancellationToken : ICancellationToken; const source, packageId, packageVersion : string;
                                                    const compilerVersion : TCompilerVersion) : string;
var
  repo : IPackageRepository;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageReadMe');
  Assert(FConfiguration <> nil);
  result := '';

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  repo := GetRepositoryByName(source);
  if repo = nil then
  begin
    FLogger.Debug('No repository for source [' + source + '] - no readme.');
    exit;
  end;
  if cancellationToken.IsCancelled then
    exit;

  result := repo.GetPackageReadMe(cancellationToken, packageId, packageVersion, compilerVersion);
  NoteUnavailable(repo);
end;

function TPackageRepositoryManager.GetPackageInfo(const cancellationToken : ICancellationToken; const packageId : IPackageIdentity) : IPackageInfo;
var
  repo : IPackageRepository;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageInfo');
  result := nil;
  Assert(FConfiguration <> nil);

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;
  //asked once per operation - the installer asks again for packages a resolve already found.
  if FRequestCache.TryGetPackageInfo(packageId, result) then
    exit;

  for repo in CurrentRepositories do
  begin
    if cancellationToken.IsCancelled then
      exit;
    if not repo.Enabled then
      continue;

    result := repo.GetPackageInfo(cancellationToken, packageId);
    NoteUnavailable(repo);
    if result <> nil then
    begin
      FRequestCache.AddPackageInfo(packageId, result);
      exit;
    end;
    if cancellationToken.IsCancelled then
      exit;
  end;
end;


function TPackageRepositoryManager.GetPackageMetaData(const cancellationToken: ICancellationToken; const packageId, packageVersion: string; const compilerVersion: TCompilerVersion; const sources : string): IPackageSearchResultItem;
var
  repo : IPackageRepository;
  sourcesList : TStringList;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageMetaData');
  result := nil;
  Assert(FConfiguration <> nil);


  if compilerVersion = TCompilerVersion.UnknownVersion then
  begin
    FLogger.Error(TErrorCode.E0003_InternalError, 'No compiler version was given for the package query.');
    exit;
  end;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if sources <> '' then
    sourcesList := SourceNameList(sources)
  else
    sourcesList := nil;
  try
    for repo in CurrentRepositories do
    begin
      if cancellationToken.IsCancelled then
        exit;
      if not repo.Enabled then
        continue;
      if (sourcesList <> nil) and (sourcesList.IndexOf(repo.Name) = -1) then
        continue;

      result := repo.GetPackageMetaData(cancellationToken, packageId, packageVersion, compilerVersion);
      NoteUnavailable(repo);
      if result <> nil then
        exit;
    end;
  finally
    sourcesList.Free;
  end;
end;

function TPackageRepositoryManager.GetPackageVersions(const cancellationToken : ICancellationToken; const compilerVersion : TCompilerVersion;
                                                      const packageId : string; const includePrerelease : boolean; const sources : string) : IList<TPackageVersion>;
var
  repo : IPackageRepository;
  searchResult : IList<TPackageVersion>;
  unfilteredResults : IList<TPackageVersion>;
  distinctResults : IEnumerable<TPackageVersion>;
  comparer : IEqualityComparer<TPackageVersion>;
  sourcesList : TStringList;
begin
  FLogger.Debug('TPackageRepositoryManager.GetPackageVersions');
  result := TCollections.CreateList<TPackageVersion>;
  Assert(FConfiguration <> nil);
  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  unfilteredResults := TCollections.CreateList<TPackageVersion>;

  if compilerVersion = TCompilerVersion.UnknownVersion then
  begin
    FLogger.Error(TErrorCode.E0003_InternalError, 'No compiler version was given for the package query.');
    exit;
  end;

  //the cache is of every source's answer - not what some of them say.
  if (sources = '') and FRequestCache.TryGetVersions(packageId, compilerVersion, includePrerelease, searchResult) then
    exit(searchResult);

  if sources <> '' then
    sourcesList := SourceNameList(sources)
  else
    sourcesList := nil;
  try
    for repo in CurrentRepositories do
    begin
      if cancellationToken.IsCancelled then
        exit;
      if not repo.Enabled then
        continue;
      if (sourcesList <> nil) and (sourcesList.IndexOf(repo.Name) = -1) then
        continue;

      searchResult := repo.GetPackageVersions(cancellationToken, packageId, compilerVersion, includePrerelease);
      NoteUnavailable(repo);
      unfilteredResults.AddRange(searchResult);
    end;
  finally
    sourcesList.Free;
  end;

  comparer := TPackageVersionComparer.Create;

  //dedupe
  distinctResults := TDistinctIterator<TPackageVersion>.Create(unfilteredResults, comparer);

  result.AddRange(distinctResults);
  //todo :// which order is this?  want descending.
  result.Sort(function(const Left, Right : TPackageVersion) : Integer
    begin
      result := right.CompareTo(left);
    end);
  //a cancelled query may be partial - don't remember it.
  if (sources = '') and (not cancellationToken.IsCancelled) and (UnavailableSources = '') then
    FRequestCache.AddVersions(packageId, compilerVersion, includePrerelease, result);
end;

//function TPackageRepositoryManager.InternalGetLatestVersions(const cancellationToken : ICancellationToken; const installedPackages : IList<IPackageId>; const platform : TDPMPlatform; const compilerVersion : TCompilerVersion) : IDictionary<string, IPackageLatestVersionInfo>;
//var
//  repo : IPackageRepository;
//  repoResult : IDictionary<string, IPackageLatestVersionInfo>;
//  i: Integer;
//  repoVersion : IPackageLatestVersionInfo;
//  resultVersion : IPackageLatestVersionInfo;
//begin
//  result := TCollections.CreateDictionary<string, IPackageLatestVersionInfo>;
//
//  for repo in CurrentRepositories do
//  begin
//    if cancellationToken.IsCancelled then
//      exit;
//    if not repo.Enabled then
//      continue;
//
//    repoResult := repo.GetPackageLatestVersions(cancellationToken, installedPackages, platform, compilerVersion);
//    if cancellationToken.IsCancelled then
//      exit;
//
//    if repoResult.Any then
//    begin
//      for i := 0 to installedPackages.Count -1 do
//      begin
//        if repoResult.TryGetValue(installedPackages.Items[i].Id, repoVersion) then
//        begin
//          if result.TryExtract(installedPackages.Items[i].Id, resultVersion) then
//          begin
//            if repoVersion.LatestVersion > resultVersion.LatestVersion then
//              resultVersion.LatestVersion := repoVersion.LatestVersion;
//            if repoVersion.LatestStableVersion > resultVersion.LatestStableVersion then
//              resultVersion.LatestStableVersion := repoVersion.LatestStableVersion;
//          end
//          else
//            result[installedPackages.Items[i].Id] := repoVersion
//        end;
//      end;
//    end;
//  end;
//
//end;


function TPackageRepositoryManager.GetPackageVersionsWithDependencies(const cancellationToken : ICancellationToken; const compilerVersion : TCompilerVersion;
                                                                      const packageId : string; const versionRange : TVersionRange;
                                                                      const includePrerelease : boolean) : IList<IPackageInfo>;
var
  repo : IPackageRepository;
  searchResult : IList<IPackageInfo>;
  unfilteredResults : IList<IPackageInfo>;
  distinctResults : IEnumerable<IPackageInfo>;
  comparer : IEqualityComparer<IPackageInfo>;
begin
  result := TCollections.CreateList<IPackageInfo>;
  unfilteredResults := TCollections.CreateList<IPackageInfo>;
  Assert(FConfiguration <> nil);

  if compilerVersion = TCompilerVersion.UnknownVersion then
  begin
    FLogger.Error(TErrorCode.E0003_InternalError, 'No compiler version was given for the package query.');
    exit;
  end;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if FRequestCache.TryGetVersionsWithDependencies(packageId, compilerVersion, versionRange, includePrerelease, searchResult) then
    exit(searchResult);

  for repo in CurrentRepositories do
  begin
    if cancellationToken.IsCancelled then
      exit;
    if not repo.Enabled then
      continue;

    searchResult := repo.GetPackageVersionsWithDependencies(cancellationToken, packageId, compilerVersion, versionRange, includePrerelease);
    NoteUnavailable(repo);
    unfilteredResults.AddRange(searchResult);
  end;

  comparer := TPackageInfoComparer.Create;

  //dedupe
  distinctResults := TDistinctIterator<IPackageInfo>.Create(unfilteredResults, comparer);

  result.AddRange(distinctResults);
  //todo :// which order is this?  want descending.
  result.Sort(function(const Left, Right : IPackageInfo) : Integer
    begin
      result := right.Version.CompareTo(left.Version); ;
    end);
  //a cancelled query may be partial - don't remember it.
  if (not cancellationToken.IsCancelled) and (UnavailableSources = '') then
    FRequestCache.AddVersionsWithDependencies(packageId, compilerVersion, versionRange, includePrerelease, result);
end;


function TPackageRepositoryManager.GetRepositories : IList<IPackageRepository>;
begin
  //a copy - the published list is never changed.
  result := TCollections.CreateList<IPackageRepository>;
  result.AddRange(CurrentRepositories);
end;

function TPackageRepositoryManager.GetRepositoryByName(const value : string) : IPackageRepository;
begin
  result := FindRepository(CurrentRepositories, value);
end;


function TPackageRepositoryManager.HasSources: Boolean;
begin
  result := CurrentRepositories.Any;
end;

function TPackageRepositoryManager.Initialize(const configuration : IConfiguration) : boolean;
begin
  FLock.Enter;
  try
    FConfiguration := configuration;
  finally
    FLock.Leave;
  end;
  result := UpdateRepositories(true);
end;

function TPackageRepositoryManager.UnavailableSources : string;
begin
  FLock.Enter;
  try
    if not FUnavailable.TryGetValue(GetCurrentThreadId, result) then
      result := '';
  finally
    FLock.Leave;
  end;
end;

procedure TPackageRepositoryManager.BeginRequest;
var
  repo : IPackageRepository;
begin
  FLock.Enter;
  try
    FUnavailable.Remove(GetCurrentThreadId);
  finally
    FLock.Leave;
  end;
  //each repository's LastError is this thread's too - another thread's query is left alone.
  for repo in CurrentRepositories do
    repo.ClearLastError;
end;

procedure TPackageRepositoryManager.NoteUnavailable(const repo : IPackageRepository);
var
  names : string;
begin
  if repo.LastError = '' then
    exit;
  FLogger.Warning(TWarningCode.W1004_SourceUnavailable, 'Source [' + repo.Name + '] ' + repo.LastError);
  FLock.Enter;
  try
    if FUnavailable.TryGetValue(GetCurrentThreadId, names) and (names <> '') then
      names := names + ', ' + repo.Name
    else
      names := repo.Name;
    FUnavailable[GetCurrentThreadId] := names;
  finally
    FLock.Leave;
  end;
  repo.ClearLastError;
end;

function TPackageRepositoryManager.List(const cancellationToken : ICancellationToken; const options : TSearchOptions) : IList<IPackageListItem>;
var
  repo : IPackageRepository;

  searchResult : IList<IPackageListItem>;
  unfilteredResults : IList<IPackageListItem>;
  sortFunc : TComparison<IPackageListItem>;
  sources : TStringList;
  item, currentItem : IPackageListItem;
  i : integer;
begin
  Assert(FConfiguration <> nil);

  result := TCollections.CreateList<IPackageListItem>;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  if options.Sources <> '' then
  begin
    sources := SourceNameList(options.Sources);
  end
  else
    sources := nil;

  unfilteredResults := TCollections.CreateList<IPackageListItem>;
  //create the list here as if there are no repos it will be nil.
  searchResult := TCollections.CreateList<IPackageListItem>;

  try
    for repo in CurrentRepositories do
    begin
      if cancellationToken.IsCancelled then
        exit;
      if not repo.Enabled then
        continue;

      if sources <> nil then
      begin
        if sources.IndexOf(repo.Name) = -1 then
          continue;
      end;
      searchResult := repo.List(cancellationToken, options);
      NoteUnavailable(repo);
      unfilteredResults.AddRange(searchResult);
      if cancellationToken.IsCancelled then
        exit;
    end;
  finally
    if sources <> nil then
      sources.Free;
  end;
  if cancellationToken.IsCancelled then
    exit;

  sortFunc := function(const Left, Right : IPackageListItem) : Integer
  begin
    result := CompareText(left.Id, right.Id);
    if result = 0 then
    begin
      result := Ord(left.CompilerVersion) - Ord(right.CompilerVersion);
      if result = 0 then
      begin
        result := right.Version.CompareTo(left.Version);
        if result = 0 then
          result := CompareText(DPMPlatformsToString(left.Platforms), DPMPlatformsToString(right.Platforms));
      end;
    end;
  end;

  unfilteredResults.Sort(sortFunc);
  searchResult.Clear;

  //we need to dedupe here.
  currentItem := nil;
  for i := 0 to unfilteredResults.Count -1  do
  begin
    item := unfilteredResults[i];
    if (currentItem <> nil) then
    begin
      if currentItem.IsSamePackageVersion(item) then
        currentItem := currentItem.MergeWith(item)
      else if currentItem.IsSamePackageId(item) then
      begin
        //not the same version but same compiler/packageid, so take highest version
        if item.Version > currentItem.Version then
          currentItem := item;
      end
      else
      begin //different package or compiler verison.
        searchResult.Add(currentItem);
        currentItem := item;
      end;
    end
    else
      currentItem := item;
  end;
  if currentItem <> nil then
    searchResult.Add(currentItem);

  //Sort by id, version, platform.
  searchResult.Sort(sortFunc);
  result.AddRange(searchResult);
end;

function TPackageRepositoryManager.Push(const cancellationToken: ICancellationToken; const pushOptions: TPushOptions): Boolean;
var
  repo : IPackageRepository;
begin
  Assert(FConfiguration <> nil);
  result := false;
  if cancellationToken.IsCancelled then
    exit;

  //Initialize reported why.
  if not UpdateRepositories then
    exit;
  BeginRequest;

  repo := CurrentRepositories.Where(
    function(const repository : IPackageRepository) : Boolean
    begin
      result := SameText(pushOptions.Source, repository.Name);
    end).FirstOrDefault;

  if repo = nil then
  begin
    FLogger.Error(TErrorCode.E1003_UnknownSource, 'Unable to push - the source [' + pushOptions.Source + '] is not configured.');
    exit;
  end;

  if not repo.Enabled then
  begin
    FLogger.Error(TErrorCode.E6203_PushSourceDisabled, 'Unable to push - the source [' + pushOptions.Source + '] is disabled. Enable it with `dpm sources enable`.');
    exit;
  end;

  result := repo.Push(cancellationToken, pushOptions);
  //the repository reports a push the server rejected - a request that could not be made is reported here.
  if (not result) and (not cancellationToken.IsCancelled) and (repo.LastError <> '') then
    FLogger.Error(TErrorCode.E1209_PackagePushFailed, 'Unable to push [' + ExtractFileName(pushOptions.PackagePath) + '] - source [' + repo.Name + '] ' + repo.LastError);
end;

function TPackageRepositoryManager.TryGetSourceType(const sourceName : string; out sourceType : TSourceType) : boolean;
var
  repo : IPackageRepository;
begin
  result := false;
  if not UpdateRepositories then
    exit;
  repo := GetRepositoryByName(sourceName);
  if repo = nil then
    exit;
  sourceType := repo.RepositoryType;
  result := true;
end;

function TPackageRepositoryManager.InstallPackageInPlace(const cancellationToken : ICancellationToken; const packageInfo : IPackageInfo; const targetDir : string) : boolean;
var
  repo : IPackageRepository;
  gitRepo : IGitRegistryRepository;
begin
  result := false;
  if cancellationToken.IsCancelled then
    exit;
  if not UpdateRepositories then
    exit;
  repo := GetRepositoryByName(packageInfo.SourceName);
  if repo = nil then
  begin
    FLogger.Error(TErrorCode.E1003_UnknownSource, 'Unable to install [' + packageInfo.ToString + '] - its source [' + packageInfo.SourceName + '] is not configured.');
    exit;
  end;
  if not Supports(repo, IGitRegistryRepository, gitRepo) then
  begin
    FLogger.Error(TErrorCode.E0003_InternalError, 'The source [' + packageInfo.SourceName + '] is not a git registry source.');
    exit;
  end;
  result := gitRepo.InstallPackageInPlace(cancellationToken, packageInfo, targetDir);
end;

//Everything a repository is configured from - one whose fingerprint is unchanged is kept as it is.
function SourceFingerprint(const source : ISourceConfig; const refreshIntervalMinutes : integer) : string;
begin
  result := source.Name + #1 + IntToStr(Ord(source.SourceType)) + #1 + source.Source + #1 + source.UserName + #1 +
            source.Password + #1 + BoolToStr(source.IsEnabled, true);
  //the global git registry refresh interval is configured into every git repository.
  if source.SourceType = TSourceType.GitRegistry then
    result := result + #1 + IntToStr(refreshIntervalMinutes);
end;

function TPackageRepositoryManager.UpdateRepositories(const report : boolean) : boolean;
var
  uri : IUri;
  error : string;
  source : ISourceConfig;
  repo : IPackageRepository;
  gitRepo : IGitRegistryRepository;
  repositories : IList<IPackageRepository>;
  fingerprints : IDictionary<string, string>;
  fingerprint : string;
  previous : string;
  configurationFingerprint : string;
  invalidReason : string;
begin
  //FLogger.Debug('TPackageRepositoryManager.UpdateRepositories');
  result := false;
  FLock.Enter;
  try
    configurationFingerprint := '';
    for source in FConfiguration.Sources do
      configurationFingerprint := configurationFingerprint + SourceFingerprint(source, FConfiguration.RegistryRefreshIntervalMinutes) + #2;
    //every query comes through here - nothing has changed, so there is nothing to do.
    if FConfigured and (configurationFingerprint = FConfigurationFingerprint) then
      exit(true);

    //A new list, so a query iterating the published one is undisturbed. A repository whose source is unchanged
    //carries over as it is (with what it has fetched, a service index say); any other is created afresh rather
    //than reconfigured, as a query on another thread may be using it.
    repositories := TCollections.CreateList<IPackageRepository>;
    fingerprints := TCollections.CreateDictionary<string, string>;
    for source in FConfiguration.Sources do
    begin
      //the first of two sources with the same name wins, as it always has.
      if fingerprints.ContainsKey(LowerCase(source.Name)) then
        continue;
      fingerprint := SourceFingerprint(source, FConfiguration.RegistryRefreshIntervalMinutes);
      repo := FindRepository(FRepositories, source.Name);
      if (repo = nil) or (not FRepositoryFingerprints.TryGetValue(LowerCase(source.Name), previous)) or (previous <> fingerprint) then
      begin
        //git registry sources can be a git url (including git@/ssh forms) or a local
        //folder, so the strict file/http/https scheme check does not apply to them.
        if source.SourceType <> TSourceType.GitRegistry then
        begin
          if not TUriFactory.TryParseWithError(source.Source, false, uri, error) then
            invalidReason := '[' + source.Source + '] is not a valid uri : ' + error
          else if not MatchText(uri.Scheme, ['file', 'http', 'https']) then
            invalidReason := '[' + uri.Scheme + '] is not a supported scheme (file, http or https).'
          else
            invalidReason := '';
          if invalidReason <> '' then
          begin
            //nothing uses a disabled source - it doesn't stop the others being used. It has no repository; its
            //name is still taken, so a later source of the same name doesn't stand in for it.
            if not source.IsEnabled then
            begin
              if report then
                FLogger.Warning(TWarningCode.W1006_DisabledSourceInvalid, 'The disabled source [' + source.Name + '] is not valid - ' + invalidReason);
              fingerprints[LowerCase(source.Name)] := fingerprint;
              continue;
            end;
            if report then
              FLogger.Error(TErrorCode.E1002_InvalidSource, 'The source [' + source.Name + '] is not valid - ' + invalidReason);
            exit;
          end;
        end;

        repo := FRepoFactory.CreateRepository(source.SourceType);
        repo.Configure(source);
        //apply the global git-registry refresh interval (from app config).
        if Supports(repo, IGitRegistryRepository, gitRepo) then
          gitRepo.SetRefreshIntervalMinutes(FConfiguration.RegistryRefreshIntervalMinutes);
      end;
      repositories.Add(repo);
      fingerprints[LowerCase(source.Name)] := fingerprint;
    end;

    FRepositories := repositories;
    FRepositoryFingerprints := fingerprints;
    FConfigurationFingerprint := configurationFingerprint;
    FConfigured := true;
    result := true;
  finally
    FLock.Leave;
  end;
end;

end.

