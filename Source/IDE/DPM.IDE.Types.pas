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

unit DPM.IDE.Types;

interface

uses
  WinApi.Windows,
  Vcl.Graphics,
  Spring.Collections,
  DPM.Core.Constants,
  DPM.Core.Types;

{$SCOPEDENUMS ON}

type
  TDPMPackageStatus = (NotInstalled,
    Installed, //latest version installed.
    UpdateAvailable //installed but not on the latest version
    );

  TDPMEditViewMode = (vmProject, vmGroup);

  TDPMSearchOption = (IncludePrerelease, IncludeCommercial, IncludeTrial);

  TDPMSearchOptions = set of TDPMSearchOption;

  /// <summary>
  ///  Which DPM releases the IDE update check will offer.
  ///  Beta is a SUPERSET of Stable, not a separate track - a beta channel user
  ///  is still offered a newer stable release, because the check only ever
  ///  excludes prereleases and then takes the highest version.
  /// </summary>
  TDPMUpdateChannel = (Stable, Beta);

  /// <summary>
  ///  Whether the view an async request was made for still exists. VSoft.Awaitable delivers a result (or the
  ///  cancellation, or the exception) by posted message, inside whatever message loop runs next - which can be
  ///  after the frame has been closed and destroyed. So a callback captures this, never Self, and does nothing
  ///  once the view is gone; only then is it safe to touch the frame. Main thread only.
  /// </summary>
  IViewLifetime = interface
    ['{5C7D2E91-6A3B-4F8E-9D10-2B4C6E8A1F37}']
    function GetAlive : boolean;
    /// <summary>The view is going - every callback from here on does nothing.</summary>
    procedure Kill;
    property Alive : boolean read GetAlive;
  end;

  TViewLifetime = class(TInterfacedObject, IViewLifetime)
  private
    FAlive : boolean;
  protected
    function GetAlive : boolean;
    procedure Kill;
  public
    constructor Create;
  end;


const
  //The current IDE version to TCompilerVersion.
  {$IFDEF VER370}IDECompilerVersion = TCompilerVersion.Delphi13_0; {$ENDIF}
  {$IFDEF VER360}IDECompilerVersion = TCompilerVersion.Delphi12_0; {$ENDIF}
  {$IFDEF VER350}IDECompilerVersion = TCompilerVersion.Delphi11_0; {$ENDIF}
  {$IFDEF VER340}IDECompilerVersion = TCompilerVersion.Delphi10_4; {$ENDIF}
  {$IFDEF VER330}IDECompilerVersion = TCompilerVersion.Delphi10_3; {$ENDIF}
  {$IFDEF VER320}IDECompilerVersion = TCompilerVersion.Delphi10_2; {$ENDIF}
  {$IFDEF VER310}IDECompilerVersion = TCompilerVersion.Delphi10_1; {$ENDIF}
  {$IFDEF VER300}IDECompilerVersion = TCompilerVersion.Delphi10_0; {$ENDIF}
  {$IFDEF VER290}IDECompilerVersion = TCompilerVersion.DelphiXE8; {$ENDIF}
  {$IFDEF VER280}IDECompilerVersion = TCompilerVersion.DelphiXE7; {$ENDIF}
  {$IFDEF VER270}IDECompilerVersion = TCompilerVersion.DelphiXE6; {$ENDIF}
  {$IFDEF VER260}IDECompilerVersion = TCompilerVersion.DelphiXE5; {$ENDIF}
  {$IFDEF VER250}IDECompilerVersion = TCompilerVersion.DelphiXE4; {$ENDIF}
  {$IFDEF VER240}IDECompilerVersion = TCompilerVersion.DelphiXE3; {$ENDIF}
  {$IFDEF VER230}IDECompilerVersion = TCompilerVersion.DelphiXE2; {$ENDIF}

  cDPMIDEOptionsFileName = 'dpm-ide.config';
  cDPMIDEDefaultOptionsFile = cDefaultDPMFolder + '\' + cDPMIDEOptionsFileName;

  //Link colours, shared so every clickable url in the view looks the same.
  //TColor literals are $00BBGGRR. The light colour is the one the package
  //details panel has always used - it reads well on the light themes but is
  //far too dark against the dark themes, hence the brightened variant.
  cDPMLinkColorLight = TColor($00C57321); //#2173C5
  cDPMLinkColorDark = TColor($00F5A84F);  //#4FA8F5


///<summary>
///  Rec.601 luma. Decide light vs dark from the colour we are actually about
///  to paint on, rather than from the style name - the two can disagree.
///</summary>
function IsDarkBackground(const backgroundColor : TColor) : boolean;

///<summary>
///  The link colour to use when painting on backgroundColor.
///</summary>
function GetLinkColor(const backgroundColor : TColor) : TColor;

///<summary>
///  For the places of packages in the results of a search, by package id. Ignores the case of the id.
///</summary>
function CreatePackageRanks : IDictionary<string, integer>;

///<summary>
///  Whether the package list shows an installed package while searchText is searched for : when its id contains the
///  text, or when the search found it - a server also looks at the description, tags and readme.
///  ranks is nil until the search has an answer.
///</summary>
function InstalledPackageMatches(const packageId : string; const searchText : string; const ranks : IDictionary<string, integer>) : boolean;

///<summary>
///  Compares two packages for a list in the order of the search results. Packages the search did not find come last,
///  by id.
///</summary>
function ComparePackageRanks(const leftId : string; const rightId : string; const ranks : IDictionary<string, integer>) : integer;

implementation

uses
  System.SysUtils,
  System.Generics.Defaults,
  DPM.Core.Utils.Strings;

function IsDarkBackground(const backgroundColor : TColor) : boolean;
var
  rgbValue : longint;
  luma : integer;
begin
  rgbValue := ColorToRGB(backgroundColor);
  luma := (GetRValue(rgbValue) * 299 + GetGValue(rgbValue) * 587 + GetBValue(rgbValue) * 114) div 1000;
  result := luma < 128;
end;

function GetLinkColor(const backgroundColor : TColor) : TColor;
begin
  if IsDarkBackground(backgroundColor) then
    result := cDPMLinkColorDark
  else
    result := cDPMLinkColorLight;
end;

function CreatePackageRanks : IDictionary<string, integer>;
begin
  result := TCollections.CreateDictionary<string, integer>(TIStringComparer.Ordinal);
end;

function InstalledPackageMatches(const packageId : string; const searchText : string; const ranks : IDictionary<string, integer>) : boolean;
begin
  result := (searchText = '') or TStringUtils.Contains(packageId, searchText, true);
  if (not result) and (ranks <> nil) then
    result := ranks.ContainsKey(packageId);
end;

function ComparePackageRanks(const leftId : string; const rightId : string; const ranks : IDictionary<string, integer>) : integer;
var
  leftRank : integer;
  rightRank : integer;
begin
  if not ranks.TryGetValue(leftId, leftRank) then
    leftRank := MaxInt;
  if not ranks.TryGetValue(rightId, rightRank) then
    rightRank := MaxInt;
  if leftRank < rightRank then
    result := -1
  else if leftRank > rightRank then
    result := 1
  else
    result := CompareText(leftId, rightId);
end;

{ TViewLifetime }

constructor TViewLifetime.Create;
begin
  inherited Create;
  FAlive := true;
end;

function TViewLifetime.GetAlive : boolean;
begin
  result := FAlive;
end;

procedure TViewLifetime.Kill;
begin
  FAlive := false;
end;

end.

