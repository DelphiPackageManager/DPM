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


unit DPM.Core.Spec.TargetPlatform;

interface

uses
  System.Classes,
  Spring.Collections,
  VSoft.YAML,
  DPM.Core.Types,
  DPM.Core.Logging,
  DPM.Core.Spec.Node,
  DPM.Core.Spec.Interfaces;

/// <summary> Returns the set of concrete compilers the target platform applies to, collapsing
///  the three authoring forms (single Compiler, Compilers array, or MinCompiler..MaxCompiler range)
///  into one representation. Callers that iterate or test a specific compiler should use this so the
///  three-way selection logic lives in one place. </summary>
function ExpandedCompilersOf(const targetPlatform : ISpecTargetPlatform) : TCompilerVersions;

/// <summary> Returns the lowest compiler the target platform covers across all three authoring
///  forms, or UnknownVersion when it covers none. Used to order entries for output, since a
///  range/list entry's Compiler property is UnknownVersion. </summary>
function MinCompilerOf(const targetPlatform : ISpecTargetPlatform) : TCompilerVersion;

/// <summary> Returns the set of platforms the spec declares for the given compiler by scanning
///  spec.TargetPlatforms and picking the first entry whose ExpandedCompilersOf contains the compiler.
///  Returns the empty set when no entry matches (e.g. the compiler isn't supported by the spec). </summary>
function PlatformsForCompiler(const spec : IPackageSpec; const compiler : TCompilerVersion) : TDPMPlatforms;


//NOTE: TSpecTargetPlatform descends from TSpecTemplateBase because we need this when we apply the templates during pack.
// and also when we load the package spec in the IDE for dependencies.
type
  TSpecTargetPlatform = class(TSpecNode, ISpecTargetPlatform)
  private
    FTemplateName : string;
    FPlatforms : TDPMPlatforms;

    // Single version
    FCompiler : TCompilerVersion;

    // various versions
    FCompilers : TArray<TCompilerVersion>;

    //a range of versions
    FMinCompilerVersion : TCompilerVersion;
    FMaxCompilerVersion : TCompilerVersion;


    FVariables : IOrderedDictionary<string,string>;
  protected

    function GetPlatforms : TDPMPlatforms;
    procedure SetPlatforms(const platforms: TDPMPlatforms);
    function GetTemplateName : string;
    procedure SetTemplateName(const name: string);

    function GetCompiler : TCompilerVersion;
    procedure SetCompiler(compiler: TCompilerVersion);
    function GetCompilers : TArray<TCompilerVersion>;
    procedure SetCompilers(compilers: TArray<TCompilerVersion>);

    function GetMinCompiler : TCompilerVersion;
    procedure SetMinCompiler(value : TCompilerVersion);
    function GetMaxCompiler : TCompilerVersion;
    procedure SetMaxCompiler(value : TCompilerVersion);


    function GetVariables : IVariables;

    function LoadFromYAML(const yamlObject : IYAMLMapping) : boolean;override;

    procedure ToYAML(const parent : IYAMLValue; const packageKind : TDPMPackageKind);override;

    function Clone : ISpecTargetPlatform;
    constructor CreateClone(const logger : ILogger; const source : ISpecTargetPlatform);
    function AsObject : TSpecTargetPlatform;
    function IsForCompiler(compilerVersion : TCompilerVersion) : boolean;

  public
    constructor Create(const logger : ILogger); override;
    destructor Destroy;override;
    function ToString : string;override;
    function PlatformContains(const platformName:string): Boolean;
  end;


implementation

uses
  System.SysUtils,
  System.StrUtils,
  System.Generics.Defaults,
  DPM.Core.Constants,
  DPM.Core.TargetPlatform,
  DPM.Core.Utils.Strings,
  DPM.Core.Spec.Dependency,
  DPM.Core.Diagnostics;


function ExpandedCompilersOf(const targetPlatform : ISpecTargetPlatform) : TCompilerVersions;
var
  c : TCompilerVersion;
begin
  result := [];
  if targetPlatform = nil then
    exit;
  if targetPlatform.Compiler <> TCompilerVersion.UnknownVersion then
  begin
    Include(result, targetPlatform.Compiler);
    exit;
  end;
  if (targetPlatform.MinCompiler <> TCompilerVersion.UnknownVersion) and
     (targetPlatform.MaxCompiler <> TCompilerVersion.UnknownVersion) then
  begin
    for c := targetPlatform.MinCompiler to targetPlatform.MaxCompiler do
      Include(result, c);
    exit;
  end;
  for c in targetPlatform.Compilers do
    Include(result, c);
end;

function MinCompilerOf(const targetPlatform : ISpecTargetPlatform) : TCompilerVersion;
var
  c : TCompilerVersion;
begin
  result := TCompilerVersion.UnknownVersion;
  for c := Low(TCompilerVersion) to High(TCompilerVersion) do
  begin
    if c = TCompilerVersion.UnknownVersion then
      continue;
    if c in ExpandedCompilersOf(targetPlatform) then
      exit(c);
  end;
end;

function PlatformsForCompiler(const spec : IPackageSpec; const compiler : TCompilerVersion) : TDPMPlatforms;
var
  i : integer;
  tp : ISpecTargetPlatform;
begin
  result := [];
  if (spec = nil) or (spec.TargetPlatforms = nil) then
    exit;
  for i := 0 to spec.TargetPlatforms.Count - 1 do
  begin
    tp := spec.TargetPlatforms[i];
    if tp = nil then
      continue;
    if compiler in ExpandedCompilersOf(tp) then
    begin
      result := tp.Platforms;
      exit;
    end;
  end;
end;


{ TSpecTargetPlatform }


function TSpecTargetPlatform.AsObject: TSpecTargetPlatform;
begin
  result := Self;
end;

function TSpecTargetPlatform.Clone: ISpecTargetPlatform;
begin
  result := TSpecTargetPlatform.CreateClone(logger, self);
end;

constructor TSpecTargetPlatform.Create(const logger : ILogger);
begin
  inherited Create(logger);
  FPlatforms := [];
  FCompiler := TCompilerVersion.UnknownVersion;
  FCompilers := nil;
  FMinCompilerVersion := TCompilerVersion.UnknownVersion;
  FMaxCompilerVersion := TCompilerVersion.UnknownVersion;

  FTemplateName := cUnset;
  FVariables := TCollections.CreateDictionary<string,string>(TIStringComparer.Ordinal); //see TSpec.LoadVariablesFromYAML
end;


constructor TSpecTargetPlatform.CreateClone(const logger : ILogger; const source : ISpecTargetPlatform);
begin
  inherited Create(logger);
  FVariables := TCollections.CreateDictionary<string,string>(TIStringComparer.Ordinal); //see TSpec.LoadVariablesFromYAML
  FTemplateName := source.TemplateName;
  FCompiler := source.Compiler;
  FPlatforms := source.Platforms;
  FMinCompilerVersion := source.MinCompiler;
  FMaxCompilerVersion := source.MaxCompiler;
  FCompilers := source.Compilers;

  FVariables.AddRange(source.Variables)
end;

destructor TSpecTargetPlatform.Destroy;
begin

  inherited;
end;

function TSpecTargetPlatform.GetPlatforms : TDPMPlatforms;
begin
  result := FPlatforms;
end;

function TSpecTargetPlatform.GetCompiler : TCompilerVersion;
begin
  result := FCompiler;
end;


function TSpecTargetPlatform.GetCompilers: TArray<TCompilerVersion>;
begin
  result := FCompilers;
end;

function TSpecTargetPlatform.GetMaxCompiler: TCompilerVersion;
begin
  result := FMaxCompilerVersion;
end;

function TSpecTargetPlatform.GetMinCompiler: TCompilerVersion;
begin
  result := FMinCompilerVersion;
end;

function TSpecTargetPlatform.GetTemplateName : string;
begin
  result := FTemplateName;
end;

function TSpecTargetPlatform.GetVariables: IVariables;
begin
  result := FVariables;
end;

function TSpecTargetPlatform.IsForCompiler(compilerVersion: TCompilerVersion): boolean;
begin
  result := compilerVersion in ExpandedCompilersOf(self);
end;

function TSpecTargetPlatform.LoadFromYAML(const yamlObject: IYAMLMapping): boolean;
var
  sValue : string;
  platform : TDPMPlatform;
  sCompiler : string;
  compiler : TCompilerVersion;
  sMinCompiler : string;
  sMaxCompiler : string;
  compilersSeq : IYAMLSequence;
  variablesObj : IYAMLMapping;
  i: Integer;
  platformsSeq : IYAMLSequence;
  hasCompiler : boolean;
  hasCompilerFrom : boolean;
  hasCompilerTo : boolean;
  hasCompilers : boolean;
  formCount : integer;
begin
  result := true;
  LoadComments(yamlObject);
  FCompilers := nil;
  FMinCompilerVersion := TCompilerVersion.UnknownVersion;
  FMaxCompilerVersion := TCompilerVersion.UnknownVersion;

  //Three valid authoring forms - exactly one must be used:
  //  1. compiler: X                        (single)
  //  2. compiler from: X / compiler to: Y  (range, both required)
  //  3. compilers: [X, Y, ...]             (list)
  //Mixing forms (e.g. `compiler: X` plus `compiler to: Y`) used to silently drop the
  //extra keys, which changed the entry's meaning behind the author's back and produced
  //the wrong set of packages. Reject up front so the typo surfaces immediately.
  hasCompiler := yamlObject.ContainsKey('compiler');
  hasCompilerFrom := yamlObject.ContainsKey('compiler from');
  hasCompilerTo := yamlObject.ContainsKey('compiler to');
  hasCompilers := yamlObject.ContainsKey('compilers');

  formCount := 0;
  if hasCompiler then Inc(formCount);
  if hasCompilerFrom or hasCompilerTo then Inc(formCount);
  if hasCompilers then Inc(formCount);

  if formCount = 0 then
  begin
    Logger.Error(TErrorCode.E6003_SpecElementMissing, 'A targetPlatform must specify one of [compiler], [compiler from + compiler to], or [compilers].');
    exit(false);
  end;

  if formCount > 1 then
  begin
    Logger.Error(TErrorCode.E6004_SpecValueInvalid,
      'A targetPlatform mixes compiler authoring forms - use exactly one of: ' +
      '[compiler], [compiler from + compiler to], or [compilers]. ' +
      'Did you mean to use [compiler from] instead of [compiler]?');
    exit(false);
  end;

  if (hasCompilerFrom or hasCompilerTo) and not (hasCompilerFrom and hasCompilerTo) then
  begin
    if hasCompilerFrom then
      Logger.Error(TErrorCode.E6003_SpecElementMissing, 'A targetPlatform has [compiler from] but is missing [compiler to].')
    else
      Logger.Error(TErrorCode.E6003_SpecElementMissing, 'A targetPlatform has [compiler to] but is missing [compiler from].');
    exit(false);
  end;

  if hasCompiler then
  begin
    sCompiler := yamlObject.S['compiler'];
    FCompiler := StringToCompilerVersion(sCompiler);
    if FCompiler = TCompilerVersion.UnknownVersion then
    begin
      result := false;
      Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The compiler [' + sCompiler + '] is not a known compiler version.');
    end;
  end
  else if hasCompilerFrom and hasCompilerTo then
  begin
    sMinCompiler := yamlObject.S['compiler from'];
    sMaxCompiler := yamlObject.S['compiler to'];
    FMinCompilerVersion := StringToCompilerVersion(sMinCompiler);
    if FMinCompilerVersion = TCompilerVersion.UnknownVersion then
    begin
      result := false;
      Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The [compiler from] [' + sMinCompiler + '] is not a known compiler version.');
    end;
    FMaxCompilerVersion := StringToCompilerVersion(sMaxCompiler);
    if FMaxCompilerVersion = TCompilerVersion.UnknownVersion then
    begin
      result := false;
      Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The [compiler to] [' + sMaxCompiler + '] is not a known compiler version.');
    end;
    if result and (Ord(FMinCompilerVersion) > Ord(FMaxCompilerVersion)) then
    begin
      result := false;
      Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The targetPlatform [compiler from] (' + sMinCompiler + ') is later than its [compiler to] (' + sMaxCompiler + ').');
    end;
  end
  else // hasCompilers
  begin
    if not SequenceOf(yamlObject, 'compilers', 'a targetPlatform', compilersSeq) then
      result := false;
    if compilersSeq.Count > 0 then
    begin
      for i := 0 to compilersSeq.Count -1 do
      begin
        sCompiler := compilersSeq.S[i];
        compiler := StringToCompilerVersion(sCompiler);
        if compiler = TCompilerVersion.UnknownVersion then
        begin
          result := false;
          Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The compiler [' + sCompiler + '] is not a known compiler version.');
        end
        else
          AddToArray<TCompilerVersion>(FCompilers, compiler);
      end;
    end;
    if Length(FCompilers) = 0 then
    begin
      result := false;
      Logger.Error(TErrorCode.E6003_SpecElementMissing, 'A targetPlatform has an empty [compilers] list.');
    end;
  end;

  if not SequenceOf(yamlObject, 'platforms', 'a targetPlatform', platformsSeq) then
    result := false;
  if platformsSeq.Count > 0 then
  begin
    for i := 0 to platformsSeq.Count -1 do
    begin
      sValue := platformsSeq.S[i];
      platform := StringToDPMPlatform(sValue);
      if platform = TDPMPlatform.UnknownPlatform then
      begin
        result := false;
        Logger.Error(TErrorCode.E6004_SpecValueInvalid, 'The platform [' + sValue + '] is not a known platform.');
      end
      else
        Include(FPlatforms, platform);
    end;

  end
  else
  begin
    Logger.Error(TErrorCode.E6003_SpecElementMissing, 'A targetPlatform is missing the required [platforms].');
    result := false;
  end;
  FTemplateName := yamlObject.S['template'];
  if FTemplateName = '' then
    FTemplateName := 'default';

  if yamlObject.ContainsKey('variables') then
  begin
    variablesObj := yamlObject.O['variables'];
    if variablesObj <> nil then
    begin
      //kept as written - see TSpec.LoadVariablesFromYAML.
      for i := 0 to variablesObj.Count -1 do
        FVariables[variablesObj.Keys[i]] := variablesObj.Items[variablesObj.Keys[i]].AsString;
    end;
  end;

end;

function TSpecTargetPlatform.PlatformContains(const platformName: string): Boolean;
var
  platform : TDPMPlatform;
begin
  Result := false;
  platform := StringToDPMPlatform(platformName);
  if platform = TDPMPlatform.UnknownPlatform then
    exit;
  result := platform in FPlatforms;
end;

procedure TSpecTargetPlatform.SetCompiler(compiler: TCompilerVersion);
begin
  FCompiler := compiler;
end;

procedure TSpecTargetPlatform.SetCompilers(compilers: TArray<TCompilerVersion>);
begin
  FCompilers := compilers;
end;

procedure TSpecTargetPlatform.SetMaxCompiler(value : TCompilerVersion);
begin
  FMaxCompilerVersion := value;
end;

procedure TSpecTargetPlatform.SetMinCompiler(value : TCompilerVersion);
begin
  FMinCompilerVersion := value;
end;

procedure TSpecTargetPlatform.SetPlatforms(const platforms: TDPMPlatforms);
begin
  FPlatforms := platforms;
end;

procedure TSpecTargetPlatform.SetTemplateName(const name: string);
begin
  FTemplateName := name;
end;


function TSpecTargetPlatform.ToString: string;
begin
  result := CompilerToString(FCompiler);
end;

procedure TSpecTargetPlatform.ToYAML(const parent: IYAMLValue; const packageKind : TDPMPackageKind);
var
  mapping : IYAMLMapping;
  variables : IYAMLMapping;
  platforms : IYAMLSequence;
  compilersSeq : IYAMLSequence;
  sPlatform : string;
  platform: TDPMPlatform;
  i : integer;
begin
  mapping := parent.AsSequence.AddMapping;
  //carry any comment that sat above this entry through to the output (DSpecCreator round-trips
  //these via expand/collapse). ToYAML previously dropped them.
  if Self.HasComments then
    mapping.Comments := Self.Comments.ToStringArray;
  //even though we only use compiler when writing packages, we need all compiler options
  //here for dspec creator.
  if FCompiler <> TCompilerVersion.UnknownVersion then
    mapping.S['compiler'] := CompilerToString(FCompiler)
  else
  begin
    if (FMinCompilerVersion <> TCompilerVersion.UnknownVersion) and  (FMaxCompilerVersion <> TCompilerVersion.UnknownVersion) then
    begin
      mapping.S['compiler from'] := CompilerToString(FMinCompilerVersion);
      mapping.S['compiler to'] := CompilerToString(FMaxCompilerVersion);
    end
    else
    begin
      if Length(FCompilers) > 0 then
      begin
        compilersSeq := mapping.A['compilers'];
        for i := 0 to Length(FCompilers) -1 do
          compilersSeq.AddValue(CompilerToString(FCompilers[i]));
      end
      else
        raise Exception.Create('No Compiler Version set');
    end;

  end;

  platforms := mapping.A['platforms'];

  for platform in FPlatforms do
  begin
    //Only validate against a specific compiler's platforms when this entry targets a single
    //compiler. For the compilers-list and compiler from/to range forms FCompiler is UnknownVersion
    //(AllPlatforms would raise), and per-compiler validation happens later when the pack writer
    //clones the entry down to one compiler.
    if (FCompiler <> TCompilerVersion.UnknownVersion) and not (platform in AllPlatforms(FCompiler)) then
    begin
      Logger.Warning(TWarningCode.W6006_PlatformNotValidForCompiler, 'Skipping the platform [' + DPMPlatformToString(platform) + '] - it is not valid for compiler [' + CompilerToString(FCompiler) + '].');
      continue;
    end;
    sPlatform := DPMPlatformToString(platform);
    platforms.AddValue(sPlatform);
  end;

  if FTemplateName <> 'default' then
    mapping.S['template'] := FTemplateName;

  if FVariables.Count > 0 then
  begin
    variables := mapping.O['variables'];
    for i := 0 to FVariables.Count - 1 do
      variables.S[FVariables.Items[i].Key] := FVariables.ITems[i].Value;
  end;
end;

end.

