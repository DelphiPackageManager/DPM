unit DPM.IDE.EditorViewFrame;

interface

{$I '..\DPMIDE.inc'}


uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Variants,
  System.Classes,
  System.SyncObjs,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ImgList,
  Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.Menus, SVGInterfaces,
  Vcl.Themes,
  DPM.Controls.ButtonedEdit,
  VSoftVirtualListView,
  ToolsApi,
  Spring.Collections,
  Spring.Container,
  VSoft.Awaitable,
  DPM.Core.Types,
  DPM.Core.Logging,
  DPM.Core.Dependency.Interfaces,
  DPM.Core.Configuration.Interfaces,
  DPM.Core.Options.Search,
  DPM.Core.Package.Interfaces,
  DPM.Core.Repository.Interfaces,
  DPM.Core.Cache.Interfaces,
  DPM.Core.Project.Interfaces,
  DPM.Core.Upgrade.Interfaces,
  DPM.Core.Upgrade.Cache,
  DPM.IDE.Types,
  DPM.IDE.IconCache,
  DPM.IDE.Options,
  DPM.IDE.Logger,
  DPM.IDE.ProjectTreeManager,
  DPM.Controls.VersionGrid,
  DPM.IDE.SearchBarFrame,
  DPM.IDE.Details.Interfaces,
  DPM.IDE.ActivityIndicator,
  System.Actions,
{$IFDEF USEIMAGECOLLECTION}
  Vcl.VirtualImageList,
  Vcl.ImageCollection,
{$ELSE}
  Vcl.Imaging.pngimage,
{$ENDIF}
  System.ImageList,
  Vcl.ActnList,
  DPM.IDE.PackageDetailsFrame;

const
  //U+2022 BULLET, written as a code point rather than a literal on purpose.
  //This file has no UTF-8 BOM, so dcc32 decodes it using the machine's ANSI
  //codepage. A literal bullet is 3 utf-8 bytes, which reads as one Char on a
  //machine with ACP 65001 but as a 3 character string on a normal CP1252 box -
  //giving "E2010 Incompatible types: 'Char' and 'string'" on some machines and
  //not others. Keeping the source pure ASCII makes it codepage independent.
  bulletChar : Char = #$2022;

  //right-aligned column label drawn in each group header, above the per-row latest-version values.
  cLatestVersionHeader = 'Latest version';

  //'Update available' colours for the installed/implicit rows, where the latest version is only
  //shown when it is newer than the installed one. Chosen to read well on both light and dark IDE
  //themes. TColor byte order is $00BBGGRR.
  cNewerStableColor : TColor = $0052A833;      //green       - RGB(51,168,82)
  cNewerPrereleaseColor : TColor = $000D73D9;  //dark orange - RGB(217,115,13)

  //icon downloads running at once - each runs on a thread of its own, and a long result list asks for an icon per row.
  cMaxIconRequests = 4;

type
  TPackageRowKind = (rkInstalledHeader, rkImplicitHeader, rkAvailableHeader, rkInstalledPackage, rkImplicitPackage, rkAvailablePackage, rkUnknown);

  TRowLayout = record
    IconRect : TRect;
    TitleRect : TRect;
    LatestVersionRect : TRect;
    IconSize : integer;
    Margin : integer;
    procedure Update(const ACanvas : TCanvas; const rowRect : TRect; const rowKind : TPackageRowKind);
    constructor Create(const Margin : integer; const IconSize : integer);
  end;

  TDPMEditViewFrame = class(TFrame, IDetailsHost)
    ContentPanel : TPanel;
    Splitter2 : TSplitter;
    PackageListPanel : TPanel;
    DetailPanel : TPanel;
    PackageDetailsFrame : TPackageDetailsFrame;
    ActivityTimer : TTimer;
    procedure ActivityTimerTimer(Sender : TObject);
  private
    FIDEStyleServices : TCustomStyleServices;

    // controls
    FSearchBar : TDPMSearchBarFrame;
    FScrollList : TVSoftVirtualListView;
    // controls

{$IFDEF USEIMAGECOLLECTION }
    FImageList : TVirtualImageList;
    FImageCollection : TImageCollection;
{$ELSE}
    FImageList : TImageList;
{$ENDIF}
    // contains layout rects for the list view
    FRowLayout : TRowLayout;

    FInstalledHeaderRowIdx : Int64;
    FImplicitHeaderRowIdx : Int64;
    FAvailableHeaderRowIdx : Int64;

    FInstallingProjectCount : integer;
    //Set by PackageUninstalled, cleared by EndInstall - tells ProjectChanged to
    //skip the server refresh for every ProjectChanged in the uninstall window
    //(notifier can fire multiple times per project group, and EndInstall also
    //calls ProjectChanged explicitly as a fallback). FAllInstalledPackages is
    //reconciled against the on-disk FPackageReferences in LoadPackages's fast
    //path so we still drop orphan transients without going back to the repo.
    FSkipInstalledRefresh : boolean;
    //Set only around SearchPathsChanged (Use Source). Tells ProjectChanged to fully
    //ignore the reload the OTA refresh fires - no package list reload, no server contact.
    //The grid is refreshed locally by the caller (UpdateProjectPackageVersions).
    FSuppressReloadOnProjectChanged : boolean;

    // dpm core stuff
    FLogger : IDPMIDELogger;
    FProjectTreeManager : IDPMProjectTreeManager;
    FConfigurationManager : IConfigurationManager;
    FRepositoryManager : IPackageRepositoryManager;
    FPackageCache : IPackageCache;
    //resolved here and handed to the search bar, which owns the update check.
    FUpgradeService : IUpgradeService;
    FUpgradeCache : IUpgradeCheckCache;
    FConfiguration : IConfiguration;
    FConfigIsLocal : boolean;

    // request stuff
    //the installed / available lists' requests. Each LoadPackages cancels it and starts a new one - a request it
    //supersedes is delivered as cancelled on its own token, rather than 'reset' and its result applied.
    FCancelTokenSource : ICancellationTokenSource;
    //icons are cached by package id whichever load asked for them, so a new load doesn't cancel them (one that is
    //cancelled stays marked as requested, and never loads) - only closing the view does.
    FIconTokenSource : ICancellationTokenSource;
    //which LoadPackages a callback belongs to - one for an earlier load does nothing.
    FLoadGeneration : integer;
    //whether the view still exists, for callbacks - see IViewLifetime.
    FLifetime : IViewLifetime;
    FClosing : boolean;

    // Project group should never be nil?
    FProjectGroup : IOTAProjectGroup;
    FProject : IOTAProject;

    FIconCache : TDPMIconCache;
    //icons waiting for a download slot - a stack, so the rows painted last (the ones on screen now) go first.
    FIconQueue : IStack<IPackageSearchResultItem>;
    //icon downloads running now - never more than cMaxIconRequests.
    FIconRequestsRunning : integer;
    FDPMIDEOptions : IDPMIDEOptions;

    FSearchOptions : TSearchOptions;
    FSearchSkip : integer;
    FSearchTake : integer;

    FPackageReferences : IPackageReference;
    //what GetPackageReferences last read, and the projects (and their write times) it read it from.
    FReferencesCache : IPackageReference;
    FReferencesStamp : string;

    FRowCount : Int64;
    // all installed packages, direct and transitive
    FAllInstalledPackages : IList<IPackageSearchResultItem>;
    // directly installed packages, might be fitered.
    FInstalledPackages : IList<IPackageSearchResultItem>;
    // implicitly installled
    FImplicitPackages : IList<IPackageSearchResultItem>;
    // packages found by searching
    FAvailablePackages : IList<IPackageSearchResultItem>;
    //the places of all the packages the search found, also those that are installed and so not in FAvailablePackages.
    //nil until it has an answer.
    FFoundRanks : IDictionary<string, integer>;

    FCurrentPackage : IPackageSearchResultItem;

    FInstalledActivity : TActivityIndicator;
    FImplicitActivity : TActivityIndicator;
    FAvailableActivity : TActivityIndicator;

    // true until the view is first shown
    FFirstView : boolean;
    //when LoadPackages last ran - switching back to the view reloads it only once this is old.
    FLastLoaded : TDateTime;

    FLock : TCriticalSection;
  protected
    procedure CheckTimerEnabled;

    // IDetailsHost
    procedure SaveBeforeInstall;
    procedure PackageInstalled;
    procedure PackageUninstalled;
    procedure SearchPathsChanged;
    procedure BeginInstall(const projectCount : integer);
    procedure BeginUninstall(const projectCount : integer);
    procedure EndInstall;

    function GetPackageReferences : IPackageReference;
    procedure InvalidatePackageReferences;
    function GetPackageIdsFromReferences : IList<IPackageIdentity>;
    //Shows the package's icon from the package cache when it is there, otherwise queues a download.
    procedure RequestPackageIcon(const index : integer; const Package : IPackageSearchResultItem);
    //Starts queued icon downloads while fewer than cMaxIconRequests are running.
    procedure StartQueuedIconRequests;
    procedure StartIconRequest(const package : IPackageSearchResultItem);

    function GetInstalledPackagesAsync : IAwaitable<IList<IPackageSearchResultItem>>;
    //Synchronous best-effort paint sourced from the local package cache so the installed list
    //appears before the GetInstalledPackageFeed network call returns. The async server response
    //will replace the list when it arrives.
    function BuildInstalledFromCache(const packageIds : IList<IPackageIdentity>) : IList<IPackageSearchResultItem>;
    procedure ApplyInstalledBookkeeping(const item : IPackageSearchResultItem);
    function SearchForPackagesAsync(const Options : TSearchOptions) : IAwaitable<IList<IPackageSearchResultItem>>;
    procedure FilterInstalledPackages(const searchTxt : string);
    procedure ReconcileInstalledPackages;

    function GetInstalledCount : Int64;
    function GetImplicitCount : Int64;
    function GetAvailableCount : Int64;

    // Create Ui elements at runtime - uses controls that are not installed, saves dev needing
    // to install controls before they can work in this.
    procedure CreateControls(AOwner : TComponent); virtual;
    procedure ConfigureSearchBar;

    function GetPlatforms : TDPMPlatforms;

    // callbacks from the searchbar
    procedure SearchBarConfigChanged(const Configuration : IConfiguration);
    procedure SearchBarOnSearch(const searchText : string; const searchOptions : TDPMSearchOptions; const source : string; const refresh : boolean);
    procedure SearchBarOnFocustList(Sender : TObject);

    // scrolllist evernts
    procedure ScrollListPaintRow(const Sender : TObject; const ACanvas : TCanvas; const itemRect : TRect; const index : Int64; const state : TPaintRowState);
    procedure ScrollListPaintNoRows(const Sender : TObject; const ACanvas : TCanvas; const paintRect : TRect);
    procedure ScrollListChangeRow(const Sender : TObject; const newRowIndex : Int64; const direction : TScrollDirection; const delta : Int64);
    procedure ScrollListBeforeChangeRow(const Sender : TObject; const currentRowIndex : Int64; const direction : TScrollDirection; const delta : Int64; var newRowIndex : Int64);

    procedure LoadPackages(const refreshInstalled : boolean);

    function GetRowKind(const index : Int64) : TPackageRowKind;
    procedure CalculateIndexes;
    procedure ChangeScale(M : integer; D : integer{$IF CompilerVersion > 33}; isDpiChange : boolean{$IFEND}); override;
    procedure LoadImages;
  public
    constructor Create(AOwner : TComponent); override;
    destructor Destroy; override;

    procedure Configure(const projectGroup : IOTAProjectGroup; const Project : IOTAProject; const Container : TContainer; const ProjectTreeManager : IDPMProjectTreeManager); virtual;
    procedure ConfigureForProject(const Project : IOTAProject);
    procedure ViewSelected;
    procedure ViewDeselected;
    procedure Closing;
    procedure ProjectChanged;
    procedure ProjectClosed(const projectName : string);
    procedure ProjectLoaded(const projectName : string);
    procedure ThemeChanged;
    function CanCloseView : boolean;
    procedure ActivePlatformChanged(const platform : string);
  end;

implementation

{$R *.dfm}


uses
  System.Diagnostics,
  System.Generics.Defaults,
  Winapi.ActiveX,
  Winapi.CommCtrl,
{$IF CompilerVersion > 34.0 }
  BrandingAPI,
{$IFEND}
  DPM.Core.Constants,
  DPM.Core.Options.Common,
  DPM.Core.Utils.Config,
  DPM.Core.Utils.Numbers,
  DPM.Core.Utils.Path,
  DPM.Core.Utils.Strings,
  DPM.Core.Utils.System,
  DPM.Core.Project.Editor,
  DPM.Core.Package.Icon,
  DPM.Core.Package.Classes,
  DPM.Core.Package.SearchResults,
  DPM.IDE.AboutForm,
  DPM.IDE.AddInOptionsHostForm,
  DPM.Core.Dependency.Reference;

type
  TFilterProc = procedure(const searchTxt : string) of object;

//the item at index, or nil when there isn't one.
function ItemAt(const list : IList<IPackageSearchResultItem>; const index : Int64) : IPackageSearchResultItem;
begin
  if (list <> nil) and (index >= 0) and (index < list.Count) then
    result := list[index]
  else
    result := nil;
end;

function FindPackageRef(const node : IPackageReference; const searchId : string; const topLevelOnly : boolean) : IPackageReference;
var
  Reference : IPackageReference;
  dependencies : TArray<IPackageReference>;
begin
  result := nil;
  if (node = nil) or (not node.HasChildren) then
    exit;

  // when we search the project node we need to actually look at it's children, otherwise we will not find dependencies.
  // the FPackageRefences passed in will be a root, as will the project nodes, so this will recurse twice for each external call.
  if node.IsRoot then
  begin
    // 1st time through, these will be the project nodes
    // 2nd time through, these will be top level dependencies.
    dependencies := node.Children.ToArray; // trying to make the debugger work here
    for Reference in dependencies do
    begin
      if SameText(Reference.Id, searchId) then
        exit(Reference);

      result := FindPackageRef(Reference, searchId, topLevelOnly);
      if result <> nil then
        exit;
    end;
    exit;
  end;

  if SameText(node.Id, searchId) then
    exit(node);

  if topLevelOnly then
    exit;

  dependencies := node.Children.ToArray;
  // breadth first search!
  for Reference in dependencies do
  begin
    if SameText(Reference.Id, searchId) then
      exit(Reference);
  end;

  // depth

  for Reference in node.Children do
  begin
    // depth search
    if Reference.HasChildren then
    begin
      result := FindPackageRef(Reference, searchId, false);
      if result <> nil then
        exit(result);
    end;
  end;
end;

{ TDPMEditViewFrame2 }

procedure TDPMEditViewFrame.ActivePlatformChanged(const platform : string);
begin
  //package list is compiler-scoped now; platform changes in the IDE don't affect it.
end;

procedure TDPMEditViewFrame.ActivityTimerTimer(Sender : TObject);
begin
  ActivityTimer.Enabled := false;
  if FClosing then
    exit;

  if FInstalledActivity.IsActive then
  begin
    FInstalledActivity.Step;
    FScrollList.InvalidateRow(FInstalledHeaderRowIdx);
  end;
  if FImplicitActivity.IsActive then
  begin
    FImplicitActivity.Step;
    FScrollList.InvalidateRow(FImplicitHeaderRowIdx);
  end;
  if FAvailableActivity.IsActive then
  begin
    FAvailableActivity.Step;
    FScrollList.InvalidateRow(FAvailableHeaderRowIdx);
  end;
  if FClosing then
    exit;
  ActivityTimer.Enabled := FInstalledActivity.IsActive or FImplicitActivity.IsActive or FAvailableActivity.IsActive;
end;

procedure TDPMEditViewFrame.BeginInstall(const projectCount : integer);
begin
  FInstallingProjectCount := projectCount;
  TSystemUtils.OutputDebugString('BeginInstall : ' + intToStr(projectCount));
end;

procedure TDPMEditViewFrame.BeginUninstall(const projectCount : integer);
begin
  FInstallingProjectCount := projectCount;
  //Set the skip-refresh flag BEFORE the installer modifies the dproj, because
  //the IDE storage notifier fires ProjectLoaded -> ProjectChanged synchronously
  //inside FPackageInstaller.UnInstall - well before we get a chance to call
  //PackageUninstalled. The flag stays set until EndInstall clears it, so every
  //ProjectChanged in the uninstall window takes the fast path in LoadPackages
  //(re-filter the cached FAllInstalledPackages instead of refetching from the
  //repo).
  FSkipInstalledRefresh := true;
  TSystemUtils.OutputDebugString('BeginUninstall : ' + intToStr(projectCount));
end;

procedure TDPMEditViewFrame.CalculateIndexes;
var
  installedCount : Int64;
  implicitCount : Int64;
  availableCount : Int64;
begin
  FInstalledHeaderRowIdx := 0;
  installedCount := GetInstalledCount;
  implicitCount := GetImplicitCount;
  availableCount := GetAvailableCount;

  FImplicitHeaderRowIdx := FInstalledHeaderRowIdx + installedCount + 1;
  FAvailableHeaderRowIdx := FImplicitHeaderRowIdx + implicitCount + 1;

  FRowCount := 1 + installedCount;
  FRowCount := FRowCount + 1 + implicitCount;
  FRowCount := FRowCount + 1 + availableCount;
  FScrollList.RowCount := FRowCount;
end;

function TDPMEditViewFrame.CanCloseView : boolean;
begin
  result := true; // TODO : Block closing while busy installing/removing packages.
end;

procedure TDPMEditViewFrame.ChangeScale(M, D : integer{$IF CompilerVersion > 33}; isDpiChange : boolean{$IFEND});
begin
  FRowLayout.IconSize := MulDiv(FRowLayout.IconSize, M, D);
  FRowLayout.Margin := MulDiv(FRowLayout.Margin, M, D);
  inherited;
end;

procedure TDPMEditViewFrame.CheckTimerEnabled;
begin

end;

procedure TDPMEditViewFrame.Closing;
begin
  FClosing := true;
  //every result still to come (they arrive by posted message, in whatever message loop runs next - perhaps after
  //the frame is gone) finds the view dead and does nothing, so there is nothing to wait for here.
  FLifetime.Kill;
  PackageDetailsFrame.ViewClosing;
  //the search bar owns its own token source for the DPM update check.
  FSearchBar.ViewClosing;
  // cancel any pending requests asap. Needs to return quickly or the IDE will hang.
  FCancelTokenSource.Cancel;
  FIconTokenSource.Cancel;
end;

procedure TDPMEditViewFrame.Configure(const projectGroup : IOTAProjectGroup; const Project : IOTAProject; const Container : TContainer; const ProjectTreeManager : IDPMProjectTreeManager);
var
  sConfigFile : string;
begin
  FProjectTreeManager := ProjectTreeManager;
  FProjectGroup := projectGroup;
  FProject := Project;

  FLogger := Container.Resolve<IDPMIDELogger>;
  FDPMIDEOptions := Container.Resolve<IDPMIDEOptions>;
  // if there is a project specific config file then that is what we should use.
  sConfigFile := IncludeTrailingPathDelimiter(ExtractFilePath(projectGroup.FileName)) + cDPMConfigFileName;
  if FileExists(sConfigFile) then
  begin
    FSearchOptions.ConfigFile := sConfigFile;
    FConfigIsLocal := true; // noting this so we can and tell what to do when the settings button is clicked.
  end;

  // This ensures that the default config file is uses if a project one doesn't exist.
  FSearchOptions.ApplyCommon(TCommonOptions.Default);

  // load our dpm configuration
  FConfigurationManager := Container.Resolve<IConfigurationManager>;
  FConfigurationManager.EnsureDefaultConfig;
  FConfiguration := FConfigurationManager.LoadConfig(FSearchOptions.ConfigFile);

  FRepositoryManager := Container.Resolve<IPackageRepositoryManager>;
  FPackageCache := Container.Resolve<IPackageCache>;

  //for the search bar's DPM update check.
  FUpgradeService := Container.Resolve<IUpgradeService>;
  FUpgradeCache := Container.Resolve<IUpgradeCheckCache>;

  ConfigureSearchBar;

  PackageDetailsFrame.Init(Container, FIconCache, FConfiguration, Self, projectGroup);

  // testing
  CalculateIndexes;
end;

procedure TDPMEditViewFrame.ConfigureForProject(const Project : IOTAProject);
begin
  FProject := Project;
end;

procedure TDPMEditViewFrame.ConfigureSearchBar;
begin
  FSearchBar.Configure(FLogger, FDPMIDEOptions, FConfiguration, FConfigurationManager, FSearchOptions.ConfigFile,
                       FUpgradeService, FUpgradeCache);
end;

constructor TDPMEditViewFrame.Create(AOwner : TComponent);
{$IFDEF THEMESERVICES}
var
  ideThemeSvc : IOTAIDEThemingServices;
{$ENDIF}
begin
  inherited;
  FSearchOptions := TSearchOptions.Create;
  FAllInstalledPackages := TCollections.CreateList<IPackageSearchResultItem>;
  FInstalledPackages := TCollections.CreateList<IPackageSearchResultItem>;
  FImplicitPackages := TCollections.CreateList<IPackageSearchResultItem>;
  FAvailablePackages := TCollections.CreateList<IPackageSearchResultItem>;

  // hard code our compiler version here since when we are running in the IDE we are only working with the IDE version
  FSearchOptions.CompilerVersion := IDECompilerVersion;

  FSearchSkip := 0;
  FSearchTake := 0;
  FFirstView := true;
  FLoadGeneration := 0;
  FLifetime := TViewLifetime.Create;

  FCancelTokenSource := TCancellationTokenSourceFactory.Create;
  FIconTokenSource := TCancellationTokenSourceFactory.Create;

  FIconCache := TDPMIconCache.Create;
  FIconQueue := TCollections.CreateStack<IPackageSearchResultItem>;
  FIconRequestsRunning := 0;
  FRowLayout := TRowLayout.Create(10, 24);
  FLock := TCriticalSection.Create;
  // not published in older versions, so get removed when we edit in older versions.
{$IFDEF STYLEELEMENTS}
  StyleElements := [seFont, seClient, seBorder];
{$ENDIF}

  // IOTAIDEThemingServices added in 10.2
{$IFDEF THEMESERVICES}
  ideThemeSvc := (BorlandIDEServices as IOTAIDEThemingServices);
  ideThemeSvc.ApplyTheme(Self);
{$IF CompilerVersion > 34.0 }
  if TIDEThemeMetrics.Font.Enabled then
  begin
    Font.Assign(TIDEThemeMetrics.Font.GetFont);
    TIDEThemeMetrics.Font.AdjustDPISize(Font, TIDEThemeMetrics.Font.Size, CurrentPPI);
  end;
{$IFEND}
  FIDEStyleServices := ideThemeSvc.StyleServices;
{$ELSE}
  FIDEStyleServices := Vcl.Themes.StyleServices;
{$ENDIF}
  // reset the activity indicators
  FInstalledActivity.Stop;
  FImplicitActivity.Stop;
  FAvailableActivity.Stop;

{$IFDEF USEIMAGECOLLECTION } // 10.4 or later
  FImageList := TVirtualImageList.Create(Self);
  FImageCollection := TImageCollection.Create(Self);
{$ELSE}
  FImageList := TImageList.Create(Self);
{$ENDIF}
  FImageList.ColorDepth := cd32Bit;
  FImageList.DrawingStyle := dsTransparent;
  FImageList.Width := 16;
  FImageList.Height := 16;

  LoadImages;
  PackageDetailsFrame.ImageList := FImageList;
  CreateControls(AOwner);
  ThemeChanged;

end;

procedure TDPMEditViewFrame.CreateControls(AOwner : TComponent);
begin

  FSearchBar := TDPMSearchBarFrame.Create(Self);
  // important to make it appear below the button bar
  FSearchBar.Top := 0;
  FSearchBar.OnSearch := Self.SearchBarOnSearch;
  FSearchBar.OnConfigChanged := Self.SearchBarConfigChanged;
  FSearchBar.OnFocusList := Self.SearchBarOnFocustList;
  FSearchBar.ImageList := FImageList;
  FSearchBar.Parent := Self;

  FScrollList := TVSoftVirtualListView.Create(Self);
{$IFDEF STYLEELEMENTS}
  FScrollList.StyleElements := [seFont, seBorder];
{$ENDIF}
  FScrollList.Align := alClient;
  FScrollList.BorderStyle := bsNone;
  FScrollList.BevelEdges := [];
  FScrollList.BevelOuter := bvNone;
  FScrollList.BevelInner := bvNone;
  FScrollList.BevelKind := bkNone;
  FScrollList.RowHeight := 32; // the control will scale this for dpi
  FScrollList.RowCount := 0;
  FScrollList.OnPaintRow := Self.ScrollListPaintRow;
  FScrollList.OnPaintNoRows := Self.ScrollListPaintNoRows;
  FScrollList.OnRowChange := Self.ScrollListChangeRow;
  FScrollList.OnBeforeRowChangeEvent := Self.ScrollListBeforeChangeRow;

  FScrollList.Constraints.MinWidth := 400;
  FScrollList.DoubleBuffered := false;
  FScrollList.ParentDoubleBuffered := false;
  FScrollList.ParentBackground := false;
  FScrollList.ParentColor := false;

  FScrollList.Parent := PackageListPanel;

end;

destructor TDPMEditViewFrame.Destroy;
begin
  //destroyed without Closing (the IDE shutting down) - the callbacks still to come must not find the frame.
  if FLifetime <> nil then
    FLifetime.Kill;
  if FCancelTokenSource <> nil then
    FCancelTokenSource.Cancel;
  if FIconTokenSource <> nil then
    FIconTokenSource.Cancel;
  FSearchOptions.Free;
  FIconCache.Free;
  if FLogger <> nil then
    FLogger.Debug('DPMIDE : View Destroying');

  FLock.Free;
  inherited;
end;

procedure TDPMEditViewFrame.ReconcileInstalledPackages;
var
  i : integer;
  item : IPackageSearchResultItem;
begin
  //Walk FAllInstalledPackages, drop entries whose Id is no longer referenced
  //anywhere in the project group, and re-apply bookkeeping (IsTransitive /
  //installed version / VersionRange) to the survivors using the current
  //FPackageReferences. Called from the LoadPackages fast path after a
  //PackageUninstalled - avoids a GetInstalledPackageFeed round trip while
  //still keeping the cached list consistent with the dproj on disk.
  if FAllInstalledPackages = nil then
    exit;
  for i := FAllInstalledPackages.Count - 1 downto 0 do
  begin
    item := FAllInstalledPackages[i];
    if FindPackageRef(FPackageReferences, item.Id, false) = nil then
      FAllInstalledPackages.Delete(i)
    else
    begin
      item.Installed := false;
      item.IsTransitive := false;
      ApplyInstalledBookkeeping(item);
    end;
  end;
end;

procedure TDPMEditViewFrame.FilterInstalledPackages(const searchTxt : string);
var
  installed : IList<IPackageSearchResultItem>;
  implicit : IList<IPackageSearchResultItem>;
  byRank : TComparison<IPackageSearchResultItem>;
begin
  installed := TCollections.CreateList<IPackageSearchResultItem>(FAllInstalledPackages.Where(
    function(const pkg : IPackageSearchResultItem) : boolean
    begin
      result := (not pkg.IsTransitive) and InstalledPackageMatches(pkg.Id, searchTxt, FFoundRanks);
    end));
  implicit := TCollections.CreateList<IPackageSearchResultItem>(FAllInstalledPackages.Where(
    function(const pkg : IPackageSearchResultItem) : boolean
    begin
      result := pkg.IsTransitive and InstalledPackageMatches(pkg.Id, searchTxt, FFoundRanks);
    end));
  //best match first, the same as the available packages. Without search text the lists stay in order of id.
  if (searchTxt <> '') and (FFoundRanks <> nil) then
  begin
    byRank := function(const left, right : IPackageSearchResultItem) : integer
      begin
        result := ComparePackageRanks(left.Id, right.Id, FFoundRanks);
      end;
    installed.Sort(byRank);
    implicit.Sort(byRank);
  end;
  FInstalledPackages := installed;
  FImplicitPackages := implicit;

  // LoadList(FInstalledPackages);
end;

procedure TDPMEditViewFrame.LoadPackages(const refreshInstalled : boolean);
var
  searchTxt : string;
  filterProc : TFilterProc;
  lifetime : IViewLifetime;
  generation : integer;
begin
  if FClosing then
    exit;
  FLastLoaded := Now;

  // note refreshInstalled controls whether installed packages are re-fetched; available packages are always fetched.
  FLogger.Debug('DPMIDE : LoadPackages');
  TSystemUtils.OutputDebugString('TDPMEditViewFrame.LoadPackages');

  FPackageReferences := GetPackageReferences;
  FScrollList.CurrentRow := -1;

  filterProc := FilterInstalledPackages;
  searchTxt := FSearchOptions.SearchTerms;
  FInstalledActivity.Step;
  FScrollList.InvalidateRow(FInstalledHeaderRowIdx);
  FImplicitActivity.Step;
  FScrollList.InvalidateRow(FImplicitHeaderRowIdx);
  ActivityTimer.Enabled := true;

  //A new load. Whatever the last one still has in flight is cancelled on its own token, so it is delivered as
  //cancelled whenever it finishes - nothing to wait for - and the generation marks anything of it as stale.
  FCancelTokenSource.Cancel;
  FCancelTokenSource := TCancellationTokenSourceFactory.Create;
  Inc(FLoadGeneration);
  generation := FLoadGeneration;
  lifetime := FLifetime;

  FLock.Acquire;
  try
    FAvailablePackages.Clear;
    FFoundRanks := nil;
    if refreshInstalled then
    begin
      FAllInstalledPackages.Clear;
      FInstalledPackages.Clear;
      FImplicitPackages.Clear;
    end;
    //the rows, and where the headers are, follow the lists - left as they were they point past the ends of them.
    CalculateIndexes;
  finally
    FLock.Release;
  end;

  if (not refreshInstalled) and (FAllInstalledPackages <> nil) and (FAllInstalledPackages.count > 0) then
  begin
    FLock.Acquire;
    try
      //Reconcile cached items against the freshly-read FPackageReferences:
      //drop entries no longer referenced anywhere (e.g. uninstalled top-level, or
      //orphan transients pruned by the installer), and refresh IsTransitive flags
      //and pinned versions on entries that remain.
      ReconcileInstalledPackages;
      FilterInstalledPackages(searchTxt);
      CalculateIndexes;
      FInstalledActivity.Stop;
      FImplicitActivity.Stop;
      FScrollList.Invalidate;
    finally
      FLock.Release;
    end;
  end
  else
  begin
    //Paint installed packages from the local cache immediately so the user sees the list
    //before GetInstalledPackageFeed returns. The async response below will replace the list
    //with the authoritative server view (carries LatestVersion / LatestStableVersion etc.).
    FLock.Acquire;
    try
      FAllInstalledPackages := BuildInstalledFromCache(GetPackageIdsFromReferences);
      if FAllInstalledPackages.Any then
      begin
        filterProc(searchTxt);
        CalculateIndexes;
        FScrollList.Invalidate;
      end;
    finally
      FLock.Release;
    end;

    //Each callback first checks the view still exists (only then is Self safe to touch) and that this is still
    //the latest load - an earlier one's result must not replace this one's, nor its end stop this one's spinner.
    GetInstalledPackagesAsync
      .OnException(
      procedure(const e : Exception)
      begin
        if (not lifetime.Alive) or (generation <> FLoadGeneration) then
          exit;
        FInstalledActivity.Stop;
        FImplicitActivity.Stop;
        LogException(FLogger, e);
      end)
      .OnCancellation(
      procedure
      begin
        if (not lifetime.Alive) or (generation <> FLoadGeneration) then
          exit;
        FLogger.Debug('DPMIDE : Cancelled getting installed packages.');
      end)
      .Await(
      procedure(const theResult : IList<IPackageSearchResultItem>)
      begin
        if (not lifetime.Alive) or (generation <> FLoadGeneration) then
          exit;
        FInstalledActivity.Stop;
        FImplicitActivity.Stop;
        FLogger.Debug('DPMIDE : Got installed packages.');

        FLock.Acquire;
        try
          if theResult <> nil then
            FAllInstalledPackages := theResult
          else
            FAllInstalledPackages := TCollections.CreateList<IPackageSearchResultItem>;
          filterProc(searchTxt);
          CalculateIndexes;
          FScrollList.Invalidate;
        finally
          FLock.Release;
        end;
      end);
  end;

  FAvailableActivity.Step;
  FScrollList.InvalidateRow(FAvailableHeaderRowIdx);
  ActivityTimer.Enabled := true;

  SearchForPackagesAsync(FSearchOptions)
    .OnException(
    procedure(const e : Exception)
    begin
      if (not lifetime.Alive) or (generation <> FLoadGeneration) then
        exit;
      FAvailableActivity.Stop;
      LogException(FLogger, e);
    end)
    .OnCancellation(
    procedure
    begin
      if (not lifetime.Alive) or (generation <> FLoadGeneration) then
        exit;
      FAvailableActivity.Stop;
      FLogger.Debug('DPMIDE : Cancelled searching for packages.');
    end)
    .Await(
    procedure(const theResult : IList<IPackageSearchResultItem>)
    var
      item : IPackageSearchResultItem;
      packageRef : IPackageReference;
      toRemove : IList<IPackageSearchResultItem>;
      available : IList<IPackageSearchResultItem>;
      ranks : IDictionary<string, integer>;
    begin
      if (not lifetime.Alive) or (generation <> FLoadGeneration) then
        exit;
      FAvailableActivity.Stop;

      FLogger.Debug('DPMIDE : Got search results.');
      //a source that answered nothing gives no list at all.
      available := theResult;
      if available = nil then
        available := TCollections.CreateList<IPackageSearchResultItem>;
      toRemove := TCollections.CreateList<IPackageSearchResultItem>;
      ranks := CreatePackageRanks;
      // some of the available packages may already be installed, so we need to check for that.
      for item in available do
      begin
        if not ranks.ContainsKey(item.Id) then
          ranks.Add(item.Id, ranks.Count);
        packageRef := FindPackageRef(FPackageReferences, item.Id, false);
        if packageRef <> nil then
          toRemove.Add(item);
      end;
      if toRemove.Any then
        available.RemoveRange(toRemove);

      FLock.Acquire;
      try
        FAvailablePackages := available;
        //the installed ones it found move to the lists of installed packages. When those are still loading they
        //are filtered again once they are there.
        FFoundRanks := ranks;
        filterProc(searchTxt);
        CalculateIndexes;
        FScrollList.Invalidate;
      finally
        FLock.Release;
      end;
    end);
end;

procedure TDPMEditViewFrame.EndInstall;
begin
  TSystemUtils.OutputDebugString('TDPMEditViewFrame.EndInstall');
  if FInstallingProjectCount <> 0 then
  begin
    // just in case the change notifier doesn't fire for every project.
    FInstallingProjectCount := 0;
    ProjectChanged;
  end;
  //Clear after the fallback ProjectChanged so any later notifier-driven
  //ProjectChanged falls back to the normal refresh-from-server path.
  FSkipInstalledRefresh := false;
end;

function TDPMEditViewFrame.GetPackageIdsFromReferences : IList<IPackageIdentity>;
var
  lookup : IDictionary<string, IPackageIdentity>;
  packageRef : IPackageReference;

  procedure AddPackageIds(const value : IPackageReference);
  var
    childRef : IPackageReference;
    existing : IPackageIdentity;
  begin
    if (value.Id <> cRootNode) then
    begin
      if lookup.TryGetValue(Lowercase(value.Id), existing) then
      begin
        // add the highest version - with project groups there could be more than 1 version
        if existing.Version < value.Version then
          lookup[Lowercase(value.Id)] := value;
      end
      else
        lookup[Lowercase(value.Id)] := value;
    end;

    for childRef in value.Children do
      AddPackageIds(childRef);
  end;

begin
  lookup := TCollections.CreateDictionary<string, IPackageIdentity>;
  result := TCollections.CreateList<IPackageIdentity>;
  if FPackageReferences <> nil then
  begin
    for packageRef in FPackageReferences.Children do
    begin
      AddPackageIds(packageRef);
    end;
    result.AddRange(lookup.Values);
  end;
end;

procedure TDPMEditViewFrame.InvalidatePackageReferences;
begin
  FReferencesCache := nil;
  FReferencesStamp := '';
end;

function TDPMEditViewFrame.GetPackageReferences : IPackageReference;
var
  projectEditor : IProjectEditor;
  proj : IOTAProject;
  i : integer;
  packageReference : IPackageReference;
  projectFile : string;
  basePath : string;
  stamp : string;
  writeTime : TDateTime;
begin
  Assert(FProjectGroup <> nil);
  //Every package selected asks, and reading them all means loading every project in the group - so what was read
  //is kept while the projects are the same ones, written when they were. Nothing changes what is handed out.
  stamp := '';
  for i := 0 to FProjectGroup.ProjectCount - 1 do
  begin
    projectFile := FProjectGroup.Projects[i].FileName;
    if not FileAge(projectFile, writeTime) then
      writeTime := 0;
    stamp := stamp + LowerCase(projectFile) + '|' + FloatToStr(writeTime) + ';';
  end;
  if (FReferencesCache <> nil) and (stamp = FReferencesStamp) then
    exit(FReferencesCache);

  projectEditor := TProjectEditor.Create(FLogger, FConfiguration, IDECompilerVersion);
  result := TPackageReference.CreateRoot(IDECompilerVersion);
  basePath := FProjectGroup.FileName;
  // unsaved project group still seems to have a file name.
  if FileExists(basePath) then
    basePath := ExtractFilePath(basePath)
  else
    basePath := '';
  for i := 0 to FProjectGroup.projectCount - 1 do
  begin
    proj := FProjectGroup.Projects[i];
    projectFile := proj.FileName;
    if basePath <> '' then
      projectFile := TPathUtils.CompressRelativePath(basePath, projectFile);

    projectEditor.LoadProject(projectFile);

    packageReference := projectEditor.GetPackageReferences;
    if packageReference <> nil then
      result.AddExistingChild(Lowercase(projectFile), packageReference);
  end;
  FReferencesCache := result;
  FReferencesStamp := stamp;
end;

function TDPMEditViewFrame.GetPlatforms : TDPMPlatforms;
var
  i : integer;
  projectEditor : IProjectEditor;
begin
  result := [];
  // it would be nice to use the open tools api to do this, but so far
  // - Project.SupportedPlatforms returns all platforms, whether they are enabled for the project or not
  // - BuildConfig.Platforms is empty.

  // doing it this way is not ideal, as it requires that the project has been saved after a platform was added.
  projectEditor := TProjectEditor.Create(FLogger, FConfiguration, IDECompilerVersion);
  for i := 0 to FProjectGroup.projectCount - 1 do
  begin
    if FProjectGroup.Projects[i].FileName <> '' then
    begin
      projectEditor.LoadProject(FProjectGroup.Projects[i].FileName, [TProjectElement.platforms]);
      result := result + projectEditor.platforms;
    end
    else
    begin
      // what can we do? unsaved project, will probably have a name so this shouldn't happen?
    end;
  end;

end;

function TDPMEditViewFrame.GetRowKind(const index : Int64) : TPackageRowKind;
begin
  if index = 0 then
    result := rkInstalledHeader // row 0 is always installed header
  else if (index = FImplicitHeaderRowIdx) then
    result := rkImplicitHeader
  else if (index = FAvailableHeaderRowIdx) then
    result := rkAvailableHeader
  else if (index > FInstalledHeaderRowIdx) and (index < FImplicitHeaderRowIdx) then
    result := rkInstalledPackage
  else if (index > FImplicitHeaderRowIdx) and (index < FAvailableHeaderRowIdx) then
    result := rkImplicitPackage
  else if index > FAvailableHeaderRowIdx then
    result := rkAvailablePackage
  else
    result := rkUnknown;
end;

procedure TDPMEditViewFrame.LoadImages;
const
  suffixes : array [0 .. 3] of string = ('_16', '_24', '_32', '_48');

{$IFNDEF USEIMAGECOLLECTION} // 10.2 or earlier

  procedure AddImage(const AResourceName : string);
  var
    png : TPngImage;
    bmp : TBitmap;
  begin
    png := TPngImage.Create;
    bmp := TBitmap.Create;
    try
      png.LoadFromResourceName(HInstance, AResourceName);
      png.AssignTo(bmp);
      bmp.AlphaFormat := afIgnored;
      ImageList_Add(FImageList.Handle, bmp.Handle, 0);
    finally
      bmp.Free;
      png.Free;
    end;
  end;

{$ENDIF}


begin
{$IFNDEF USEIMAGECOLLECTION} // 10.2 or earlier
  AddImage('ADD_PACKAGE_16');
  AddImage('REMOVE_PACKAGE_16');
  AddImage('UPGRADE_PACKAGE_16');
  AddImage('DOWNGRADE_PACKAGE_16');
  AddImage('REFRESH_16');
  AddImage('INFO_16');
  AddImage('SETTINGS_16');
  AddImage('CANCEL_16');
  AddImage('CANCEL_HOT_16');
{$ELSE}
  FImageCollection.Add('add', HInstance, 'ADD_PACKAGE', suffixes);
  FImageCollection.Add('remove', HInstance, 'REMOVE_PACKAGE', suffixes);
  FImageCollection.Add('upgrade', HInstance, 'UPGRADE_PACKAGE', suffixes);
  FImageCollection.Add('downgrade', HInstance, 'DOWNGRADE_PACKAGE', suffixes);
  FImageCollection.Add('refresh', HInstance, 'REFRESH', suffixes);
  FImageCollection.Add('info', HInstance, 'INFO', suffixes);
  FImageCollection.Add('settings', HInstance, 'SETTINGS', suffixes);
  FImageCollection.Add('cancel', HInstance, 'CANCEL', suffixes);
  FImageCollection.Add('cancel_hot', HInstance, 'CANCEL_HOT', suffixes);
  FImageList.AutoFill := true;
  FImageList.ImageCollection := FImageCollection;
{$ENDIF}

end;

procedure TDPMEditViewFrame.PackageInstalled;
begin
  // Tell the IDE to reload the project as we have just modified it on disk.
  FProjectGroup.refresh(false);
end;

procedure TDPMEditViewFrame.PackageUninstalled;
begin
  //Re-assert the flag in case the installer somehow ran with it cleared.
  //BeginUninstall is the primary place this gets set.
  FSkipInstalledRefresh := true;
  // Tell the IDE to reload the project as we have just modified it on disk.
  FProjectGroup.refresh(false);
end;

procedure TDPMEditViewFrame.SearchPathsChanged;
begin
  //Use Source only rewrote this project's search paths on disk.
  // We tried just reloading that project, but that results in a project modified prompt.
  // Reloading the project group doesn't cause the prompt - makes no sense.
  //Suppress the ProjectChanged that the reload fires - the installed set is unchanged and we must
  //not refetch the package list from the server here. The grid was already refreshed locally by
  //the caller (UpdateProjectPackageVersions).
  //The reload fires ProjectLoaded -> ProjectChanged synchronously inside Refresh, so clearing the
  //flag in the finally is safe and guarantees it can't leak into a later genuine reload.
  FSuppressReloadOnProjectChanged := true;
  try
    FProjectGroup.Refresh(false);
  finally
    FSuppressReloadOnProjectChanged := false;
  end;
end;

function TDPMEditViewFrame.GetAvailableCount : Int64;
begin
  if FAvailablePackages <> nil then
    result := FAvailablePackages.count
  else
    result := 0;
end;


procedure TDPMEditViewFrame.ProjectChanged;
begin
  FLogger.Debug('DPMIDE : ProjectChanged');
  //an install or a reload - read the projects again, whatever their write times say.
  InvalidatePackageReferences;

  //A Use Source search-path-only change reloaded a single project purely to re-sync the IDE's
  //cached timestamp with disk. There is nothing to reload here and we must not hit the server.
  if FSuppressReloadOnProjectChanged then
    exit;

  // The problem here is that the change notifier fires for each project changed
  // so if we install a package into every project in a group, it will fire for
  // every project and then we end up here.
  // the notifications are outside our control. We need to know when they are done
  // so we count down the number of times it fires. This might be problematic if
  // for some reason the notifier doesn't fire for a project. We reset it in EndInstall
  // just in case.

  if FInstallingProjectCount > 0 then
  begin
    Dec(FInstallingProjectCount);
    TSystemUtils.OutputDebugString('ProjectChanged : ' + intToStr(FInstallingProjectCount));
    if FInstallingProjectCount > 0 then
      exit;
  end;

  PackageDetailsFrame.ProjectReloaded;
  //FSkipInstalledRefresh is set by PackageUninstalled and stays set until EndInstall
  //clears it - so every ProjectChanged in the uninstall window takes the fast path,
  //not just the first one (the IDE notifier can fire multiple times, plus EndInstall
  //may also call us explicitly as a fallback).
  LoadPackages(not FSkipInstalledRefresh);
end;

procedure TDPMEditViewFrame.ProjectClosed(const projectName : string);
begin
  TSystemUtils.OutputDebugString('TDPMEditViewFrame2.ProjectClosed : ' + projectName);
  FLogger.Debug('DPMIDE : ProjectClosed');
  //the IDE says so as it closes - the project is still in the group.
  PackageDetailsFrame.ProjectClosing(projectName);
end;

procedure TDPMEditViewFrame.ProjectLoaded(const projectName : string);
begin
  // TSystemUtils.OutputDebugString('TDPMEditViewFrame2.ProjectLoaded : ' + projectName);
end;

function TDPMEditViewFrame.GetImplicitCount : Int64;
begin
  if FImplicitPackages <> nil then
    result := FImplicitPackages.count
  else
    result := 0;
end;

function TDPMEditViewFrame.GetInstalledCount : Int64;
begin
  if FInstalledPackages <> nil then
    result := FInstalledPackages.count
  else
    result := 0;

end;

//Marks item installed / transitive at the version references have for it. A function of its own (not reading the
//frame) so the installed feed's worker thread can use it on the references it was given.
procedure ApplyBookkeeping(const references : IPackageReference; const item : IPackageSearchResultItem);
var
  packageRef : IPackageReference;
begin
  if references = nil then
    exit;
  packageRef := FindPackageRef(references, item.Id, true);
  if packageRef <> nil then
    item.IsTransitive := false
  else
  begin
    packageRef := FindPackageRef(references, item.Id, false);
    if packageRef <> nil then
    begin
      item.IsTransitive := packageRef.IsTransitive;
      if item.IsTransitive then
        item.VersionRange := packageRef.VersionRange;
    end
    else
      item.IsTransitive := false;
  end;
  if packageRef <> nil then
  begin
    item.Version := packageRef.Version;
    item.Installed := true;
  end;
end;

procedure TDPMEditViewFrame.ApplyInstalledBookkeeping(const item : IPackageSearchResultItem);
begin
  ApplyBookkeeping(FPackageReferences, item);
end;

function TDPMEditViewFrame.BuildInstalledFromCache(const packageIds : IList<IPackageIdentity>) : IList<IPackageSearchResultItem>;
var
  pkg : IPackageIdentity;
  metadata : IPackageMetadata;
  item : IPackageSearchResultItem;
begin
  result := TCollections.CreateList<IPackageSearchResultItem>;
  if (FPackageCache = nil) or (packageIds = nil) or (not packageIds.Any) then
    exit;
  for pkg in packageIds do
  begin
    metadata := FPackageCache.GetPackageMetadata(pkg);
    if metadata = nil then
      continue;
    item := TDPMPackageSearchResultItem.FromMetaData('', metadata, '', '');
    ApplyInstalledBookkeeping(item);
    result.Add(item);
  end;
  result.Sort(
    function(const Left, Right : IPackageSearchResultItem) : integer
    begin
      result := CompareStr(Left.Id, Right.Id);
    end);
end;

function TDPMEditViewFrame.GetInstalledPackagesAsync : IAwaitable<IList<IPackageSearchResultItem>>;
var
  repoManager : IPackageRepositoryManager;
  Options : TSearchOptions;
  //locals for capture - the worker runs on another thread, and must not read the frame (which may be gone,
  //and whose FPackageReferences the main thread replaces).
  logger : IDPMIDELogger;
  references : IPackageReference;
  packageIds : IList<IPackageIdentity>;
begin
  repoManager := FRepositoryManager;
  repoManager.Initialize(FConfiguration);
  logger := FLogger;
  references := FPackageReferences;
  packageIds := GetPackageIdsFromReferences;

  Options := FSearchOptions.Clone;
  // don't filter for installed packages, we want them all
  Options.Prerelease := true;
  Options.Commercial := true;
  Options.Trial := true;

  result := TAsync.Configure < IList < IPackageSearchResultItem >> (
    function(const cancelToken : ICancellationToken) : IList<IPackageSearchResultItem>
    var
      item : IPackageSearchResultItem;
      pkg : IPackageIdentity;
      searchResultItem : IPackageSearchResultItem;
      i : integer;
    begin
      CoInitialize(nil);
      try
        result := TCollections.CreateList<IPackageSearchResultItem>;
        logger.Debug('DPMIDE : Got Installed package references, fetching metadata...');
        result := repoManager.GetInstalledPackageFeed(cancelToken, Options, packageIds);
        if result = nil then
          result := TCollections.CreateList<IPackageSearchResultItem>;
        for item in result do
        begin
          ApplyBookkeeping(references, item);
          // remove from the list so we can tell if we got them all in the end.
          pkg := nil;
          for i := 0 to packageIds.Count - 1 do
          begin
            if SameText(packageIds[i].Id, item.Id) then
            begin
              pkg := packageIds[i];
              break;
            end;
          end;
          if pkg <> nil then
            packageIds.Remove(pkg);
        end;

        // if there are any left that means we didn't get the searchresultitem for it from the repos
        if packageIds.count > 0 then
        begin
          // we just fake them so there is something for the list?
          for i := 0 to packageIds.count - 1 do
          begin
            pkg := packageIds[i];
            // Can we get these from the packagecache?

            // TODO : We should probably flag these in the list to show there is a problem!
            searchResultItem := TDPMPackageSearchResultItem.FromError(pkg.Id, pkg.Version, Options.CompilerVersion, 'Package not found on enabled sources');
            ApplyBookkeeping(references, searchResultItem);
            result.Add(searchResultItem)
          end;
        end;

        result.Sort(
          function(const Left, Right : IPackageSearchResultItem) : integer
          begin
            result := CompareStr(Left.Id, Right.Id);
          end);

        logger.Debug('DPMIDE : Got Installed package metadata.');
      finally
        //the clone is the worker's alone.
        Options.Free;
        CoUninitialize;
      end;

    end, FCancelTokenSource.Token);
end;

function TDPMEditViewFrame.SearchForPackagesAsync(const Options : TSearchOptions) : IAwaitable<IList<IPackageSearchResultItem>>;
var
  repoManager : IPackageRepositoryManager;
  searchOptions : TSearchOptions;
begin
  // local for capture
  repoManager := FRepositoryManager;
  repoManager.Initialize(FConfiguration);
  searchOptions := Options.Clone;
  searchOptions.Take := 100;
  result := TAsync.Configure < IList < IPackageSearchResultItem >> (
    function(const cancelToken : ICancellationToken) : IList<IPackageSearchResultItem>
    var
      feed : IPackageSearchResult;
    begin
      result := nil;
      CoInitialize(nil);
      try
        if cancelToken.IsCancelled then
          exit;
        feed := repoManager.GetPackageFeed(cancelToken, searchOptions, IDECompilerVersion);
        if feed <> nil then
          result := feed.Results;
      finally
        //the clone is the worker's alone.
        searchOptions.Free;
        CoUninitialize;
      end;
    end, FCancelTokenSource.Token);
end;

procedure TDPMEditViewFrame.RequestPackageIcon(const index : integer; const Package : IPackageSearchResultItem);
var
  Id : string;
  Version : string;
  stopWatch : TStopWatch;
  cachedIcon : IPackageIcon;
  cachedImage : IPackageIconImage;
  identity : IPackageIdentity;
begin
  stopWatch := TStopwatch.StartNew;

  Id := package.Id;
  Version := package.Version.ToStringNoMeta;
  FLogger.Debug('DPMIDE : Requesting icon for [' + Id + '.' + Version + ']');

  //The package cache has the icon when the package is installed (in its extracted folder) or the icon was
  //downloaded before (kept beside the package files) - either way no network round-trip, and no thread.
  if FPackageCache <> nil then
  begin
    identity := TPackageIdentity.Create('', Id, Package.Version, IDECompilerVersion);
    if FPackageCache.TryGetPackageIcon(identity, cachedIcon) and (cachedIcon <> nil) then
    begin
      try
        cachedImage := TPackageIconImage.Create(cachedIcon);
      except
        cachedImage := nil;
        FLogger.Debug('DPMIDE : INVALID cached icon for [' + Id + '.' + Version + ']');
      end;
      FIconCache.Cache(Id, cachedImage);
      stopWatch.Stop;
      if cachedImage <> nil then
      begin
        FLogger.Debug('DPMIDE : Got icon for [' + Id + '.' + Version + '] from cache in ' + IntToStr(stopWatch.ElapsedMilliseconds) + 'ms');
        FScrollList.Invalidate;
      end;
      exit;
    end;
    //the source said recently that it has no icon for this version - FIconCache holds nil for it already (Query).
    if FPackageCache.IsPackageIconMissing(identity) then
    begin
      FLogger.Debug('DPMIDE : No icon for [' + Id + '.' + Version + '] (recorded in the package cache)');
      exit;
    end;
  end;

  FIconQueue.Push(Package);
  StartQueuedIconRequests;
end;

procedure TDPMEditViewFrame.StartQueuedIconRequests;
var
  package : IPackageSearchResultItem;
begin
  while (FIconRequestsRunning < cMaxIconRequests) and FIconQueue.TryPop(package) do
    StartIconRequest(package);
end;

procedure TDPMEditViewFrame.StartIconRequest(const package : IPackageSearchResultItem);
var
  Id : string;
  Version : string;
  source : string;
  repoManager : IPackageRepositoryManager;
  packageCache : IPackageCache;
  identity : IPackageIdentity;
  stopWatch : TStopWatch;
  lifetime : IViewLifetime;
begin
  // local for capture for use in the anonymous methods below.
  Id := package.Id;
  Version := package.Version.ToStringNoMeta;
  source := package.SourceName;
  identity := TPackageIdentity.Create('', Id, package.Version, IDECompilerVersion);
  packageCache := FPackageCache;
  repoManager := FRepositoryManager;
  lifetime := FLifetime;
  stopWatch := TStopwatch.StartNew;

  //Exactly one of OnException, OnCancellation and Await runs (on the main thread) for each request - each lets go
  //of its slot and starts the next queued request. Unless the view has gone, when there is nothing left to do.
  Inc(FIconRequestsRunning);
  try
    repoManager.Initialize(FConfiguration);
    TAsync.Configure<IPackageIcon>(
      function(const cancelToken : ICancellationToken) : IPackageIcon
      var
        noIcon : boolean;
      begin
        result := repoManager.GetPackageIcon(cancelToken, source, Id, Version, IDECompilerVersion, noIcon);
        //kept so the next view (or the next IDE session) doesn't download it again - saved here, on the worker,
        //as it writes files.
        if packageCache <> nil then
        begin
          if result <> nil then
            packageCache.SavePackageIcon(identity, result)
          else if noIcon then
            packageCache.SavePackageIconMissing(identity);
        end;
      end, FIconTokenSource.Token)
      .OnException(
      procedure(const e : Exception)
      begin
        if not lifetime.Alive then
          exit;
        Dec(FIconRequestsRunning);
        FLogger.Debug('DPMIDE : Unable to get the icon for [' + Id + '.' + Version + '] : ' + e.Message);
        StartQueuedIconRequests;
      end)
      .OnCancellation(
      procedure
      begin
        if not lifetime.Alive then
          exit;
        Dec(FIconRequestsRunning);
        StartQueuedIconRequests;
      end)
      .Await(
      procedure(const theResult : IPackageIcon)
      var
        Icon : IPackageIconImage;
      begin
        //the icon is for an id, whichever load asked - only the view having gone makes it unwanted.
        if not lifetime.Alive then
          exit;
        Dec(FIconRequestsRunning);

        // the result can be nil if there is no icon found
        if theResult <> nil then
          try
            Icon := TPackageIconImage.Create(theResult);
          except
            Icon := nil;
            FLogger.Debug('DPMIDE : INVALID icon for [' + Id + '.' + Version + ']');
          end;

        // we will cache nil to stop future pointeless requests.
        FIconCache.Cache(Id, Icon);
        stopWatch.Stop;
        if Icon <> nil then
        begin
          FLogger.Debug('DPMIDE : Got icon for [' + Id + '.' + Version + '] in ' + intToStr(stopWatch.ElapsedMilliseconds) + 'ms');
          // FScrollList.InvalidateRow(index);
          // TODO : Instead request repaint of row.
          FScrollList.Invalidate;
        end;
        StartQueuedIconRequests;
      end);
  except
    //the request never started (no thread to run it on) - so nothing will hand the slot back but us.
    on e : Exception do
    begin
      Dec(FIconRequestsRunning);
      FLogger.Debug('DPMIDE : Unable to request the icon for [' + Id + '.' + Version + '] : ' + e.Message);
    end;
  end;
end;

procedure TDPMEditViewFrame.SaveBeforeInstall;
begin
  // FProjectGroup.Save(false, true);
end;

procedure TDPMEditViewFrame.ScrollListBeforeChangeRow(const Sender : TObject; const currentRowIndex : Int64; const direction : TScrollDirection; const delta : Int64; var newRowIndex : Int64);
var
  rowKind : TPackageRowKind;
begin
  // figure out which package will be current and set the details.
  rowKind := GetRowKind(newRowIndex);
  case rowKind of
    rkInstalledHeader :
      begin
        if GetInstalledCount > 0 then
          newRowIndex := 1
        else if GetImplicitCount > 0 then
          newRowIndex := FImplicitHeaderRowIdx + 1
        else if GetAvailableCount > 0 then
          newRowIndex := FAvailableHeaderRowIdx + 1;
      end;
    rkImplicitHeader :
      begin
        if GetImplicitCount > 0 then
        begin
          if direction = TScrollDirection.sdDown then
            newRowIndex := FImplicitHeaderRowIdx + 1
          else
            newRowIndex := FImplicitHeaderRowIdx - 1;
        end;
      end;
    rkAvailableHeader :
      begin
        if GetAvailableCount > 0 then
        begin
          if direction = TScrollDirection.sdDown then
            newRowIndex := FAvailableHeaderRowIdx + 1
          else
          begin
            if (GetInstalledCount > 0) then
              newRowIndex := FAvailableHeaderRowIdx - 1
            else
              newRowIndex := FAvailableHeaderRowIdx + 1;
          end;

        end;
      end;
    rkInstalledPackage :
      ;
    rkImplicitPackage :
      ;
    rkAvailablePackage :
      ;
    rkUnknown :
      ;
  end;

end;

procedure TDPMEditViewFrame.ScrollListChangeRow(const Sender : TObject; const newRowIndex : Int64; const direction : TScrollDirection; const delta : Int64);
var
  rowKind : TPackageRowKind;
  item : IPackageSearchResultItem;
begin
  if FClosing then
    exit;

  // find the selected package in the list and update the package details view on the right.
  item := nil;
  rowKind := GetRowKind(newRowIndex);
  case rowKind of
    rkInstalledHeader :
      ;
    rkImplicitHeader :
      ;
    rkAvailableHeader :
      ;
    //the row may be a step ahead of the lists while they are reloaded.
    rkInstalledPackage :
      item := ItemAt(FInstalledPackages, newRowIndex - FInstalledHeaderRowIdx - 1);
    rkImplicitPackage :
      item := ItemAt(FImplicitPackages, newRowIndex - FImplicitHeaderRowIdx - 1);
    rkAvailablePackage :
      item := ItemAt(FAvailablePackages, newRowIndex - FAvailableHeaderRowIdx - 1);
    rkUnknown :
      ;
  end;
  FCurrentPackage := item;
  PackageDetailsFrame.SetPackage(FCurrentPackage, FSearchOptions.Prerelease, true);
end;

procedure TDPMEditViewFrame.ScrollListPaintNoRows(const Sender : TObject; const ACanvas : TCanvas; const paintRect : TRect);
begin

end;

procedure TDPMEditViewFrame.ScrollListPaintRow(const Sender : TObject; const ACanvas : TCanvas; const itemRect : TRect; const index : Int64; const state : TPaintRowState);
var
  rowKind : TPackageRowKind;
  title : string;
  Version : string;
  latestVersion : string;
  latestIsPrerelease : boolean;
  backgroundColor : TColor;
  borderColor : TColor;
  underlineRect : TRect;
  Icon : IPackageIconImage;
  packageIdx : Int64;
  Package : IPackageSearchResultItem;

begin
  if (index < 0) or (index > FRowCount - 1) then
    exit;

  rowKind := GetRowKind(index);
  backgroundColor := FIDEStyleServices.GetSystemColor(clWindow);
  borderColor := FIDEStyleServices.GetSystemColor(clBtnShadow);
  case rowKind of
    rkInstalledHeader,
      rkImplicitHeader,
      rkAvailableHeader :
      begin
        backgroundColor := FIDEStyleServices.GetSystemColor(clBtnFace);
        // havent found a good combo yet for focused/unfocused that works for all themes
        // if FScrollList.Focused then
        // borderColor := FIDEStyleServices.GetSystemColor(clBtnHighlight)
        // else
        borderColor := FIDEStyleServices.GetSystemColor(clBtnShadow);

        ACanvas.Font.Color := FIDEStyleServices.GetSystemColor(clWindowText);
        ACanvas.Font.Style := ACanvas.Font.Style + [fsBold];
        underlineRect := itemRect;
        underlineRect.Top := underlineRect.Bottom - 3; // todo scale for dpi.
      end;
    rkInstalledPackage,
      rkImplicitPackage,
      rkAvailablePackage,
      rkUnknown :
      begin

        if (state in [TPaintRowState.rsSelected, TPaintRowState.rsFocusedSelected]) then
        begin
{$IF CompilerVersion < 32.0}
          backgroundColor := $00FFF0E9;
          ACanvas.Font.Color := FIDEStyleServices.GetSystemColor(clWindowText);
{$ELSE}
          if state = TPaintRowState.rsFocusedSelected then
            backgroundColor := FIDEStyleServices.GetSystemColor(clBtnHighlight) // FIDEStyleServices.GetStyleColor(TStyleColor.scButtonHot)
          else
            backgroundColor := FIDEStyleServices.GetSystemColor(clBtnShadow); // FIDEStyleServices.GetStyleColor(TStyleColor.scButtonFocused);
          ACanvas.Font.Color := FIDEStyleServices.GetSystemColor(clHighlightText);
{$IFEND}
        end
        else
        begin
          backgroundColor := FIDEStyleServices.GetSystemColor(clWindow);
          ACanvas.Font.Color := FIDEStyleServices.GetSystemColor(clWindowText);
        end;
      end;
  end;

  FRowLayout.Update(ACanvas, itemRect, rowKind);

  // row background
  ACanvas.Brush.Color := backgroundColor;
  ACanvas.FillRect(itemRect);

  // header row underline/separator
  if rowKind in [rkInstalledHeader, rkImplicitHeader, rkAvailableHeader] then
  begin
    ACanvas.Brush.Color := borderColor;
    ACanvas.FillRect(underlineRect);
    ACanvas.Brush.Color := backgroundColor;
  end;

  latestVersion := '';
  latestIsPrerelease := false;
  try
    case rowKind of
      rkInstalledHeader :
        begin
          title := 'Installed Packages in group : ';
          if FInstalledActivity.IsActive then
            title := title + FInstalledActivity.CurrentFrame
          else
            title := title + intToStr(GetInstalledCount);
        end;
      rkImplicitHeader :
        begin
          title := 'Implicitly Installed Packages in group : ';
          if FImplicitActivity.IsActive then
            title := title + FImplicitActivity.CurrentFrame
          else
            title := title + intToStr(GetImplicitCount);
        end;
      rkAvailableHeader :
        begin
          title := 'Available Packages';
          if FSearchOptions.SearchTerms = '' then
            title := title + ' (top 100) : '
          else
            title := title + ' : ';

          if FAvailableActivity.IsActive then
            title := title + FAvailableActivity.CurrentFrame
          else
            title := title + intToStr(GetAvailableCount);
        end;
      rkInstalledPackage :
        begin
          packageIdx := index - FInstalledHeaderRowIdx - 1;
          if (packageIdx >= 0) and (packageIdx < FInstalledPackages.count) then
          begin
            package := FInstalledPackages[packageIdx];
            if package = nil then
              exit;
            title := package.Id;
            Version := ' ' + bulletChar + ' ' + package.Version.ToStringNoMeta;
            if FSearchOptions.Prerelease then
            begin
              // only show an update when the latest is actually newer than installed
              if package.latestVersion > package.Version then
              begin
                latestVersion := package.latestVersion.ToStringNoMeta;
                latestIsPrerelease := not package.latestVersion.IsStable;
              end;
            end
            else
            begin
              // the installed version may be a pre-release version that
              // is later than the latest stable version so check first!
              if package.LatestStableVersion > package.Version then
                latestVersion := package.LatestStableVersion.ToStringNoMeta;
            end;
          end;
        end;
      rkImplicitPackage :
        begin
          packageIdx := index - FImplicitHeaderRowIdx - 1;
          if (packageIdx >= 0) and (packageIdx < FImplicitPackages.count) then
          begin
            package := FImplicitPackages[packageIdx];
            if package = nil then
              exit;

            title := package.Id;
            Version := ' ' + bulletChar + ' (' + package.Version.ToStringNoMeta + ')';
            if FSearchOptions.Prerelease then
            begin
              // only show an update when the latest is actually newer than installed
              if package.latestVersion > package.Version then
              begin
                latestVersion := package.latestVersion.ToStringNoMeta;
                latestIsPrerelease := not package.latestVersion.IsStable;
              end;
            end
            else
            begin
              if package.LatestStableVersion > package.Version then
              begin
                latestVersion := package.LatestStableVersion.ToStringNoMeta;
                latestIsPrerelease := false;
              end;
            end;
          end;
        end;
      rkAvailablePackage :
        begin
          packageIdx := index - FAvailableHeaderRowIdx - 1;
          if (packageIdx >= 0) and (packageIdx < FAvailablePackages.count) then
          begin
            package := FAvailablePackages[packageIdx];
            if package = nil then
              exit;

            title := package.Id;

            if FSearchOptions.Prerelease then
            begin
              latestVersion := package.latestVersion.ToStringNoMeta;
              latestIsPrerelease := not package.latestVersion.IsStable;
            end
            else
              latestVersion := package.LatestStableVersion.ToStringNoMeta;
          end;
        end;
      rkUnknown :
        begin

        end;
    end;
    title := title + Version;

    if (package <> nil) and package.IsError then
      ACanvas.Font.Color := $006464FA // $0F2CAB
    else
      ACanvas.Font.Color := FIDEStyleServices.GetSystemColor(clWindowText);

    DrawText(ACanvas.Handle, PChar(title), Length(title), FRowLayout.TitleRect, DT_SINGLELINE + DT_LEFT + DT_VCENTER);

    //group headers get a right-aligned 'Latest version' column label, above the per-row latest
    //versions drawn below. Font is already bold + clWindowText from the header branch above.
    if rowKind in [rkInstalledHeader, rkImplicitHeader, rkAvailableHeader] then
      DrawText(ACanvas.Handle, PChar(cLatestVersionHeader), Length(cLatestVersionHeader), FRowLayout.LatestVersionRect, DT_SINGLELINE + DT_RIGHT + DT_VCENTER);

    if latestVersion <> '' then
    begin
      ACanvas.Font.Style := ACanvas.Font.Style + [fsBold];
      if rowKind in [rkInstalledPackage, rkImplicitPackage] then
      begin
        //these rows only display a latest version when it is newer than the installed one, so colour
        //it as an 'update available' hint: green for a newer stable, dark orange for a newer pre-release.
        if latestIsPrerelease then
          ACanvas.Font.Color := cNewerPrereleaseColor
        else
          ACanvas.Font.Color := cNewerStableColor;
      end
      else
      begin
        //available rows just show the current latest version (not an update) - stable keeps its
        //existing blue; pre-release uses the same dark orange as the 'newer pre-release' hint.
        if latestIsPrerelease then
          ACanvas.Font.Color := cNewerPrereleaseColor
        else
          ACanvas.Font.Color := $E2A428;
      end;
      DrawText(ACanvas.Handle, PChar(latestVersion), Length(latestVersion), FRowLayout.LatestVersionRect, DT_SINGLELINE + DT_RIGHT + DT_VCENTER);
    end;

    Icon := nil;

    if rowKind in [rkInstalledPackage, rkImplicitPackage, rkAvailablePackage] then
    begin
      if (package <> nil) and (package.Icon <> '') then
      begin
        // first query will add nil to avoid multiple requests
        if not FIconCache.Query(package.Id) then
          // fetch the icon async
          RequestPackageIcon(index, package)
        else
          // this might return nil if the request hasn't completed
          // or it failed to find the icon.
          Icon := FIconCache.Request(package.Id);
      end;

      if Icon = nil then
        Icon := FIconCache.Request('missing_icon');
      if Icon <> nil then
        Icon.PaintTo(ACanvas, FRowLayout.IconRect);
    end;

  finally
    // this is important
    ACanvas.Font.Style := ACanvas.Font.Style - [fsBold];
  end;

end;

procedure TDPMEditViewFrame.SearchBarOnFocustList(Sender : TObject);
begin
  FScrollList.SetFocus;
  if (FInstalledPackages <> nil) and (FInstalledPackages.count > 0) then
    FScrollList.CurrentRow := 1
  else if (FAvailablePackages <> nil) and (FAvailablePackages.count > 0) then
    FScrollList.CurrentRow := FAvailableHeaderRowIdx + 1;

end;

procedure TDPMEditViewFrame.SearchBarOnSearch(const searchText : string; const searchOptions : TDPMSearchOptions; const source : string; const refresh : boolean);
begin
  FSearchOptions.Prerelease := TDPMSearchOption.IncludePrerelease in searchOptions;
  FSearchOptions.Commercial := TDPMSearchOption.IncludeCommercial in searchOptions;
  FSearchOptions.Trial := TDPMSearchOption.IncludeTrial in searchOptions;
  FSearchOptions.SearchTerms := Trim(searchText);
  if source <> 'All' then
    FSearchOptions.Sources := source
  else
    FSearchOptions.Sources := '';

  if refresh then
    PackageDetailsFrame.ClearVersionsCache;
  LoadPackages(refresh);
end;

procedure TDPMEditViewFrame.SearchBarConfigChanged(const Configuration : IConfiguration);
begin
  FConfiguration := Configuration;
  InvalidatePackageReferences;
  PackageDetailsFrame.ClearVersionsCache;
  LoadPackages(true);
end;

procedure TDPMEditViewFrame.ThemeChanged;
{$IF CompilerVersion >=32.0}
var
  ideThemeSvc : IOTAIDEThemingServices;
{$IFEND}
begin
{$IF CompilerVersion >=32.0}
  ideThemeSvc := (BorlandIDEServices as IOTAIDEThemingServices);
  ideThemeSvc.ApplyTheme(Self);
  // ideThemeSvc.ApplyTheme(FButtonBar);
  // ideThemeSvc.ApplyTheme(FSearchBar);
  // ideThemeSvc.ApplyTheme(FSearchBar.chkIncludePrerelease);
  // ideThemeSvc.ApplyTheme(Splitter2);
  FIDEStyleServices := ideThemeSvc.StyleServices;
{$ELSE}
  FIDEStyleServices := Vcl.Themes.StyleServices;
{$IFEND}
  Self.Color := FIDEStyleServices.GetSystemColor(clWindow);

  FSearchBar.ThemeChanged(FIDEStyleServices);

  Splitter2.Color := FIDEStyleServices.GetSystemColor(clBtnFace);

  FScrollList.Color := FIDEStyleServices.GetSystemColor(clWindow);
  FScrollList.Font.Color := FIDEStyleServices.GetSystemColor(clWindowText);

  PackageDetailsFrame.ThemeChanged(FIDEStyleServices {$IFDEF THEMESERVICES}, ideThemeSvc {$ENDIF});
end;

procedure TDPMEditViewFrame.ViewDeselected;
begin
  // The view tab was deselected.
  FLogger.Debug('DPMIDE : View Deselected');
  // platformChangeDetectTimer.Enabled := false;
end;

procedure TDPMEditViewFrame.ViewSelected;
const
  cStaleSeconds = 5 * 60;
begin
  FLogger.Debug('DPMIDE : View Selected');
  // For some reason this get's called twice for each time the view is selected.
  //The first time it is shown, and then only when what it shows is old - not every time the tab is switched
  //to (both lists, from every source, again). A project that changed while it was hidden reloaded it then.
  if FFirstView or ((Now - FLastLoaded) * SecsPerDay > cStaleSeconds) then
  begin
    FFirstView := false;
    Application.ProcessMessages; // allow the frame to paint
    LoadPackages(true);
  end;
end;

{ TRowLayout }

constructor TRowLayout.Create(const Margin : integer; const IconSize : integer);
begin
  Self.Margin := Margin;
  Self.IconSize := IconSize;
end;

procedure TRowLayout.Update(const ACanvas : TCanvas; const rowRect : TRect; const rowKind : TPackageRowKind);
begin
  IconRect.Top := rowRect.Top + ((rowRect.Height - IconSize) div 2); // center vertically
  IconRect.Left := rowRect.Left + Margin; // TODO : These margins etc need to be scaled with dpi!
  IconRect.Width := IconSize;
  IconRect.Height := IconSize;

  LatestVersionRect.Top := rowRect.Top;
  LatestVersionRect.Right := rowRect.Right - Margin;
  LatestVersionRect.Height := rowRect.Height; // Abs(ACanvas.Font.Height) + Margin;
  LatestVersionRect.Left := rowRect.Right - ACanvas.TextExtent('100.100.100-aplha123aaaaa').Width - Margin;

  TitleRect := rowRect;
  if rowKind in [rkInstalledPackage, rkImplicitPackage, rkAvailablePackage] then
    TitleRect.Left := rowRect.Left + Margin + IconRect.Width + Margin
  else
    TitleRect.Left := rowRect.Left + Margin;

  TitleRect.Right := LatestVersionRect.Left - Margin div 2;

end;

end.
