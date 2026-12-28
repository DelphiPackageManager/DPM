unit DPM.Core.Tests.Repository.Http;

// What a DPM server sends that isn't what DPM hoped for - a package it doesn't have, results it can't all read -
// is not the source failing. Served from a local Indy server, so the repository's own http client makes the
// requests.

interface

uses
  DUnitX.TestFramework,
  Spring.Collections,
  IdContext,
  IdCustomHTTPServer,
  IdHTTPServer,
  DPM.Core.Types,
  DPM.Core.Package.Interfaces;

type
  [TestFixture]
  THttpRepositoryTests = class
  private
    FServer : TIdHTTPServer;
    FPort : integer;
    //lowercase path -> the json answered; anything else is a 404.
    FRoutes : IDictionary<string, string>;
    //what the last search request asked for.
    FSearchSort : string;
    FSearchPlatforms : string;
    //the last readme request, as it was sent : 'GET <path> HTTP/1.1'.
    FReadMeRequest : string;
    procedure HandleRequest(AContext : TIdContext; ARequestInfo : TIdHTTPRequestInfo; AResponseInfo : TIdHTTPResponseInfo);
    function Url(const path : string) : string;
    //a service index with the PackageReadme resource.
    procedure OfferReadMes;
    function Search(const searchTerms : string; const platforms : TDPMPlatforms; const response : string) : IPackageSearchResult;
  public
    [SetupFixture]
    procedure FixtureSetup;
    [TearDownFixture]
    procedure FixtureTearDown;
    [Setup]
    procedure Setup;

    //a server without the package (it is on another source, say) - the source has answered, it hasn't failed.
    [Test]
    procedure Metadata_Of_A_Package_The_Server_Does_Not_Have_Is_Not_A_Source_Error;
    //one result DPM can't read made the whole page fail.
    [Test]
    procedure Search_Result_That_Cannot_Be_Read_Is_Skipped;
    [Test]
    procedure Search_By_Ids_Result_That_Cannot_Be_Read_Is_Skipped;
    [Test]
    procedure List_Entry_That_Cannot_Be_Read_Is_Skipped;
    //a dependency whose range DPM can't read was dropped without a word - the result is not one to rely on.
    [Test]
    procedure Search_Result_With_An_Unreadable_Dependency_Is_Skipped;
    //older servers don't send it.
    [Test]
    procedure Search_Result_Without_A_Latest_Version_Uses_Its_Version;
    [Test]
    procedure Search_With_Terms_Asks_For_Relevance;
    [Test]
    procedure Search_Without_Terms_Keeps_The_Server_Order;
    [Test]
    procedure Search_Sends_The_Platforms;
    [Test]
    procedure Search_Match_Mode_Any_Is_A_Partial_Match;
    //older servers don't send it.
    [Test]
    procedure Search_Without_A_Match_Mode_Is_Not_A_Partial_Match;
    [Test]
    procedure ReadMe_Is_Returned_As_Text;
    [Test]
    procedure ReadMe_That_The_Server_Does_Not_Have_Is_Not_A_Source_Error;
    //older servers don't offer the resource.
    [Test]
    procedure ReadMe_From_A_Server_Without_The_Resource_Is_Empty;
    [Test]
    procedure ReadMe_Request_That_Fails_Is_A_Source_Error;
    [Test]
    procedure ReadMe_From_A_Source_Without_A_Service_Index_Is_A_Source_Error;
    //the service index is there, and the server it sends the client to is not.
    [Test]
    procedure ReadMe_From_A_Server_That_Cannot_Be_Reached_Is_A_Source_Error;
    //the gallery doesn't keep one over 1 MB - a server that sends more is not left to fill the memory.
    [Test]
    procedure ReadMe_That_Is_Too_Large_Is_A_Source_Error;
    [Test]
    procedure Largest_ReadMe_Is_Returned;
    //the gallery sends the client on to its cdn.
    [Test]
    procedure ReadMe_Redirect_Is_Followed;
    [Test]
    procedure ReadMe_Request_Names_The_Package_As_The_Other_Requests_Do;
    [Test]
    procedure ReadMe_Bom_Is_Not_Part_Of_The_Text;
    [Test]
    procedure ReadMe_That_Is_Not_Utf8_Is_Read_As_Ansi;
    [Test]
    procedure Empty_ReadMe_Is_Empty;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  IdSocketHandle,
  VSoft.CancellationToken,
  DPM.Core.Diagnostics,
  DPM.Core.Logging,
  DPM.Core.Dependency.Version,
  DPM.Core.Options.Search,
  DPM.Core.Configuration.Interfaces,
  DPM.Core.Configuration.Classes,
  DPM.Core.Package.Classes,
  DPM.Core.Repository.Interfaces,
  DPM.Core.Repository.Base,
  DPM.Core.Repository.Http,
  TestLogger;

const
  //routes that are not just a body to send.
  cServerError = '!500';
  cRedirect = '!302 ';
  cReadMeRoute = '/api/v1/package/good.pkg/delphi12.0/1.0.0/readme';
  cGoodItem = '{"id":"Good.Pkg","version":"1.0.0","compiler":"12.0","latestVersion":"1.0.0","platforms":"Win32"}';
  cOtherItem = '{"id":"Other.Pkg","version":"2.0.0","compiler":"12.0","latestVersion":"2.0.0","platforms":"Win32"}';
  cBadVersionItem = '{"id":"Bad.Pkg","version":"not a version","compiler":"12.0","latestVersion":"1.0.0"}';
  cBadDependencyItem = '{"id":"Dep.Pkg","version":"1.0.0","compiler":"12.0","latestVersion":"1.0.0",' +
                       '"dependencies":[{"packageId":"Some.Dependency","versionRange":"[1.0.0,"}]}';

function ResultIds(const results : IList<IPackageSearchResultItem>) : string;
var
  item : IPackageSearchResultItem;
begin
  result := '';
  for item in results do
  begin
    if result <> '' then
      result := result + ',';
    result := result + item.Id;
  end;
end;

function UnreadableEntryWarnings(const logger : TTestLogger) : integer;
var
  i : integer;
begin
  result := 0;
  for i := 0 to logger.Diagnostics.Count - 1 do
    if logger.Diagnostics[i] = 'warning ' + WarningCodeToString(TWarningCode.W1207_PackageEntryUnreadable) then
      Inc(result);
end;

function NewRepository(const indexUrl : string; const logger : ILogger) : IPackageRepository;
var
  source : ISourceConfig;
begin
  result := TDPMServerPackageRepository.Create(logger);
  source := TSourceConfig.Create('gallery', indexUrl, TSourceType.DPMServer, '', '', true);
  result.Configure(source);
end;

function SearchOptions : TSearchOptions;
begin
  result := TSearchOptions.Create;
  result.CompilerVersion := TCompilerVersion.Delphi12_0;
end;

{ THttpRepositoryTests }

procedure THttpRepositoryTests.FixtureSetup;
var
  binding : TIdSocketHandle;
begin
  FRoutes := TCollections.CreateDictionary<string, string>;
  FServer := TIdHTTPServer.Create(nil);
  FServer.OnCommandGet := HandleRequest;
  binding := FServer.Bindings.Add;
  binding.IP := '127.0.0.1';
  //any free port - read back once it is listening.
  binding.Port := 0;
  FServer.Active := true;
  FPort := FServer.Bindings[0].Port;
end;

procedure THttpRepositoryTests.FixtureTearDown;
begin
  FServer.Active := false;
  FServer.Free;
end;

procedure THttpRepositoryTests.Setup;
begin
  FRoutes.Clear;
  FRoutes['/index.json'] :=
    '{"version":"1.0.0","resources":[' +
    '{"@id":"' + Url('/api/v1/package') + '","@type":"PackageMetadata"},' +
    '{"@id":"' + Url('/api/v1/search') + '","@type":"PackageSearch"},' +
    '{"@id":"' + Url('/api/v1/searchbyids') + '","@type":"PackageSearchIds"},' +
    '{"@id":"' + Url('/api/v1/list') + '","@type":"PackageList"}]}';
end;

function THttpRepositoryTests.Url(const path : string) : string;
begin
  result := 'http://127.0.0.1:' + IntToStr(FPort) + path;
end;

procedure THttpRepositoryTests.HandleRequest(AContext : TIdContext; ARequestInfo : TIdHTTPRequestInfo; AResponseInfo : TIdHTTPResponseInfo);
var
  body : string;
begin
  if SameText(ARequestInfo.Document, '/api/v1/search') then
  begin
    FSearchSort := ARequestInfo.Params.Values['sort'];
    FSearchPlatforms := ARequestInfo.Params.Values['platforms'];
  end;
  if Pos('/readme ', ARequestInfo.RawHTTPCommand) > 0 then
    FReadMeRequest := ARequestInfo.RawHTTPCommand;
  AResponseInfo.ContentType := 'application/json';
  AResponseInfo.CharSet := 'utf-8';
  if FRoutes.TryGetValue(LowerCase(ARequestInfo.Document), body) then
  begin
    if body = cServerError then
    begin
      AResponseInfo.ResponseNo := 500;
      AResponseInfo.ContentText := '{"error":"Storage error"}';
      exit;
    end;
    if Copy(body, 1, Length(cRedirect)) = cRedirect then
    begin
      AResponseInfo.Redirect(Url(Copy(body, Length(cRedirect) + 1, MaxInt)));
      exit;
    end;
    AResponseInfo.ResponseNo := 200;
    AResponseInfo.ContentText := body;
  end
  else
  begin
    AResponseInfo.ResponseNo := 404;
    AResponseInfo.ContentText := '{"error":"not found"}';
  end;
end;

procedure THttpRepositoryTests.Metadata_Of_A_Package_The_Server_Does_Not_Have_Is_Not_A_Source_Error;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.IsNull(repository.GetPackageMetaData(TCancellationTokenSourceFactory.Create.Token, 'Missing.Pkg', '1.0.0', TCompilerVersion.Delphi12_0));
  Assert.AreEqual('', repository.LastError, 'the source answered');
  Assert.AreEqual(0, logger.WarningCount, logger.Messages.Text);
end;

procedure THttpRepositoryTests.Search_Result_That_Cannot_Be_Read_Is_Skipped;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
  options : TSearchOptions;
  feed : IPackageSearchResult;
begin
  FRoutes['/api/v1/search'] := '{"totalHits":4,"results":[' + cGoodItem + ',' + cBadVersionItem + ',42,' + cOtherItem + ']}';
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  options := SearchOptions;
  try
    feed := repository.GetPackageFeed(TCancellationTokenSourceFactory.Create.Token, options, TCompilerVersion.Delphi12_0);
  finally
    options.Free;
  end;
  Assert.AreEqual('Good.Pkg,Other.Pkg', ResultIds(feed.Results));
  Assert.AreEqual(2, UnreadableEntryWarnings(logger), 'one for each it skipped : ' + logger.Messages.Text);
  Assert.AreEqual('', repository.LastError, 'the source answered');
end;

procedure THttpRepositoryTests.Search_By_Ids_Result_That_Cannot_Be_Read_Is_Skipped;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
  ids : IList<IPackageIdentity>;
  feed : IPackageSearchResult;
begin
  FRoutes['/api/v1/searchbyids'] := '{"totalHits":4,"results":[' + cGoodItem + ',' + cBadVersionItem + ',42,' + cOtherItem + ']}';
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  ids := TCollections.CreateList<IPackageIdentity>;
  ids.Add(TPackageIdentity.Create('gallery', 'Good.Pkg', TPackageVersion.Parse('1.0.0'), TCompilerVersion.Delphi12_0));
  feed := repository.GetPackageFeedByIds(TCancellationTokenSourceFactory.Create.Token, ids, TCompilerVersion.Delphi12_0);
  Assert.AreEqual('Good.Pkg,Other.Pkg', ResultIds(feed.Results));
  Assert.AreEqual(2, UnreadableEntryWarnings(logger), logger.Messages.Text);
end;

procedure THttpRepositoryTests.List_Entry_That_Cannot_Be_Read_Is_Skipped;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
  options : TSearchOptions;
  items : IList<IPackageListItem>;
begin
  FRoutes['/api/v1/list'] := '{"results":[' +
    '{"id":"Good.Pkg","compiler":"12.0","version":"1.0.0","platforms":"Win32"},' +
    '{"id":"Bad.Pkg","compiler":"not a compiler","version":"1.0.0","platforms":"Win32"},' +
    '42,' +
    '{"id":"Other.Pkg","compiler":"12.0","version":"2.0.0","platforms":"Win32"}]}';
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  options := SearchOptions;
  try
    items := repository.List(TCancellationTokenSourceFactory.Create.Token, options);
  finally
    options.Free;
  end;
  Assert.AreEqual(2, items.Count, logger.Messages.Text);
  Assert.AreEqual('Other.Pkg', items[1].Id);
  Assert.AreEqual(2, UnreadableEntryWarnings(logger), logger.Messages.Text);
end;

procedure THttpRepositoryTests.Search_Result_With_An_Unreadable_Dependency_Is_Skipped;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
  options : TSearchOptions;
  feed : IPackageSearchResult;
begin
  FRoutes['/api/v1/search'] := '{"totalHits":2,"results":[' + cBadDependencyItem + ',' + cGoodItem + ']}';
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  options := SearchOptions;
  try
    feed := repository.GetPackageFeed(TCancellationTokenSourceFactory.Create.Token, options, TCompilerVersion.Delphi12_0);
  finally
    options.Free;
  end;
  Assert.AreEqual('Good.Pkg', ResultIds(feed.Results));
  Assert.AreEqual(1, UnreadableEntryWarnings(logger), logger.Messages.Text);
  Assert.IsTrue(logger.Logged('warning', 'Some.Dependency'), 'it says which dependency : ' + logger.Messages.Text);
end;

procedure THttpRepositoryTests.Search_Result_Without_A_Latest_Version_Uses_Its_Version;
var
  logger : TTestLogger;
  loggerIntf : ILogger;
  repository : IPackageRepository;
  options : TSearchOptions;
  feed : IPackageSearchResult;
begin
  FRoutes['/api/v1/search'] := '{"totalHits":1,"results":[{"id":"Old.Pkg","version":"1.2.0","compiler":"12.0","platforms":"Win32"}]}';
  logger := TTestLogger.Create;
  loggerIntf := logger;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  options := SearchOptions;
  try
    feed := repository.GetPackageFeed(TCancellationTokenSourceFactory.Create.Token, options, TCompilerVersion.Delphi12_0);
  finally
    options.Free;
  end;
  Assert.AreEqual('Old.Pkg', ResultIds(feed.Results), logger.Messages.Text);
  Assert.AreEqual('1.2.0', feed.Results[0].LatestVersion.ToStringNoMeta);
end;

function THttpRepositoryTests.Search(const searchTerms : string; const platforms : TDPMPlatforms; const response : string) : IPackageSearchResult;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
  options : TSearchOptions;
begin
  FSearchSort := '';
  FSearchPlatforms := '';
  FRoutes['/api/v1/search'] := response;
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  options := SearchOptions;
  try
    options.SearchTerms := searchTerms;
    options.Platforms := platforms;
    result := repository.GetPackageFeed(TCancellationTokenSourceFactory.Create.Token, options, TCompilerVersion.Delphi12_0);
  finally
    options.Free;
  end;
end;

procedure THttpRepositoryTests.Search_With_Terms_Asks_For_Relevance;
begin
  Search('json', [], '{"totalHits":1,"results":[' + cGoodItem + ']}');
  Assert.AreEqual('relevance', FSearchSort);
  Assert.AreEqual('', FSearchPlatforms, 'no platform filter was asked for');
end;

procedure THttpRepositoryTests.Search_Without_Terms_Keeps_The_Server_Order;
begin
  Search('', [], '{"totalHits":1,"results":[' + cGoodItem + ']}');
  Assert.AreEqual('', FSearchSort);
end;

procedure THttpRepositoryTests.Search_Sends_The_Platforms;
begin
  Search('json', [TDPMPlatform.Win64, TDPMPlatform.Win64x], '{"totalHits":1,"results":[' + cGoodItem + ']}');
  Assert.AreEqual('Win64,Win64x', FSearchPlatforms);
end;

procedure THttpRepositoryTests.Search_Match_Mode_Any_Is_A_Partial_Match;
var
  feed : IPackageSearchResult;
begin
  feed := Search('json yaml', [], '{"totalHits":1,"matchMode":"any","results":[' + cGoodItem + ']}');
  Assert.IsTrue(feed.PartialMatch);
  feed := Search('json yaml', [], '{"totalHits":1,"matchMode":"all","results":[' + cGoodItem + ']}');
  Assert.IsFalse(feed.PartialMatch);
end;

procedure THttpRepositoryTests.Search_Without_A_Match_Mode_Is_Not_A_Partial_Match;
var
  feed : IPackageSearchResult;
begin
  feed := Search('json', [], '{"totalHits":1,"results":[' + cGoodItem + ']}');
  Assert.IsFalse(feed.PartialMatch);
end;

function ReadMeFrom(const repository : IPackageRepository; const packageVersion : string = '1.0.0') : string;
begin
  result := repository.GetPackageReadMe(TCancellationTokenSourceFactory.Create.Token, 'Good.Pkg', packageVersion, TCompilerVersion.Delphi12_0);
end;

procedure THttpRepositoryTests.OfferReadMes;
begin
  FRoutes['/index.json'] := '{"version":"1.0.0","resources":[{"@id":"' + Url('/api/v1/package') + '","@type":"PackageReadme"}]}';
end;

procedure THttpRepositoryTests.ReadMe_Is_Returned_As_Text;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FRoutes[cReadMeRoute] := '# Good' + #10 + 'Gr' + #$00F6 + #$00DF + 'e';
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('# Good' + #10 + 'Gr' + #$00F6 + #$00DF + 'e', ReadMeFrom(repository), false);
  Assert.AreEqual('', repository.LastError);
end;

procedure THttpRepositoryTests.ReadMe_That_The_Server_Does_Not_Have_Is_Not_A_Source_Error;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FReadMeRequest := '';
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('', ReadMeFrom(repository));
  Assert.IsTrue(FReadMeRequest <> '', 'the server was asked');
  Assert.AreEqual('', repository.LastError, 'the source answered');
end;

procedure THttpRepositoryTests.ReadMe_From_A_Server_Without_The_Resource_Is_Empty;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('', ReadMeFrom(repository));
  Assert.AreEqual('', repository.LastError, 'an older server is not a failed one');
end;

procedure THttpRepositoryTests.ReadMe_Request_That_Fails_Is_A_Source_Error;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FRoutes[cReadMeRoute] := cServerError;
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('', ReadMeFrom(repository), 'the error is not the readme');
  Assert.IsTrue(Pos('500', repository.LastError) > 0, repository.LastError);
end;

procedure THttpRepositoryTests.ReadMe_From_A_Source_Without_A_Service_Index_Is_A_Source_Error;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/nothing-here.json'), loggerIntf);
  Assert.AreEqual('', ReadMeFrom(repository));
  Assert.IsTrue(repository.LastError <> '', 'no service index');
end;

procedure THttpRepositoryTests.ReadMe_From_A_Server_That_Cannot_Be_Reached_Is_A_Source_Error;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
  listener : TIdHTTPServer;
  binding : TIdSocketHandle;
  closedPort : integer;
begin
  //a port that was free a moment ago, so nothing is listening on it.
  listener := TIdHTTPServer.Create(nil);
  try
    binding := listener.Bindings.Add;
    binding.IP := '127.0.0.1';
    binding.Port := 0;
    listener.Active := true;
    closedPort := listener.Bindings[0].Port;
    listener.Active := false;
  finally
    listener.Free;
  end;
  FRoutes['/index.json'] := '{"version":"1.0.0","resources":[{"@id":"http://127.0.0.1:' + IntToStr(closedPort) + '/api/v1/package","@type":"PackageReadme"}]}';
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('', ReadMeFrom(repository));
  Assert.IsTrue(Pos('request failed', repository.LastError) > 0, '[' + repository.LastError + ']');
end;

procedure THttpRepositoryTests.ReadMe_That_Is_Too_Large_Is_A_Source_Error;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FRoutes[cReadMeRoute] := StringOfChar('x', 1024 * 1024 + 1);
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual(0, Length(ReadMeFrom(repository)));
  Assert.IsTrue(Pos('larger than 1 MB', repository.LastError) > 0, '[' + repository.LastError + ']');
end;

procedure THttpRepositoryTests.Largest_ReadMe_Is_Returned;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FRoutes[cReadMeRoute] := StringOfChar('x', 1024 * 1024);
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual(1024 * 1024, Length(ReadMeFrom(repository)));
  Assert.AreEqual('', repository.LastError);
end;

procedure THttpRepositoryTests.ReadMe_Redirect_Is_Followed;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  FRoutes[cReadMeRoute] := cRedirect + '/cdn/good.readme';
  FRoutes['/cdn/good.readme'] := '# From the cdn';
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  Assert.AreEqual('# From the cdn', ReadMeFrom(repository), false);
  Assert.AreEqual('', repository.LastError);
end;

procedure THttpRepositoryTests.ReadMe_Request_Names_The_Package_As_The_Other_Requests_Do;
var
  loggerIntf : ILogger;
  repository : IPackageRepository;
begin
  OfferReadMes;
  loggerIntf := TTestLogger.Create;
  repository := NewRepository(Url('/index.json'), loggerIntf);
  ReadMeFrom(repository, '1.0.0-Beta.1+build.5');
  //the server lower cases the id itself. The version is compared as it is, and a '+' in a path means a '+'.
  Assert.AreEqual('GET /api/v1/package/Good.Pkg/delphi12.0/1.0.0-Beta.1+build.5/readme HTTP/1.1', FReadMeRequest, false);
end;

procedure THttpRepositoryTests.ReadMe_Bom_Is_Not_Part_Of_The_Text;
begin
  Assert.AreEqual('Gr' + #$00F6, DecodeReadMe(TBytes.Create($EF, $BB, $BF, $47, $72, $C3, $B6)), false);
  Assert.AreEqual('Gr' + #$00F6, DecodeReadMe(TBytes.Create($FF, $FE, $47, $00, $72, $00, $F6, $00)), false, 'UTF-16');
end;

procedure THttpRepositoryTests.ReadMe_That_Is_Not_Utf8_Is_Read_As_Ansi;
var
  bytes : TBytes;
begin
  //$F6 on its own is not UTF-8. What it is depends on the code page of the machine.
  bytes := TBytes.Create($47, $72, $F6, $DF, $65);
  Assert.AreEqual(TEncoding.Default.GetString(bytes), DecodeReadMe(bytes), false);
  Assert.AreEqual('Gr', Copy(DecodeReadMe(bytes), 1, 2), false);
end;

procedure THttpRepositoryTests.Empty_ReadMe_Is_Empty;
var
  bytes : TBytes;
begin
  SetLength(bytes, 0);
  Assert.AreEqual('', DecodeReadMe(bytes));
  Assert.AreEqual('', DecodeReadMe(TBytes.Create($EF, $BB, $BF)), 'only a BOM');
end;

initialization
  TDUnitX.RegisterTestFixture(THttpRepositoryTests);

end.
