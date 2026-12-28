{***************************************************************************}
{                                                                           }
{           Delphi Package Manager - DPM                                    }
{                                                                           }
{           Copyright © 2019 Vincent Parrett and contributors               }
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

unit DPM.Core.Repository.Base;

interface

uses
  Generics.Defaults,
  System.SysUtils,
  System.SyncObjs,
  VSoft.CancellationToken,
  Spring.Collections,
  DPM.Core.Types,
  DPM.Core.Diagnostics,
  DPM.Core.Sources.Types,
  DPM.Core.Dependency.Version,
  DPM.Core.Logging,
  DPM.Core.Options.Search,
  DPM.Core.Package.Interfaces,
  DPM.Core.Configuration.Interfaces,
  DPM.Core.Repository.Interfaces;

type
  TRepositoryError = record
    Reason : string;
    Code : TErrorCode;
  end;

  TBaseRepository = class(TInterfacedObject)
  private
    FLogger : ILogger;
    FName : string;
    FSourceUri : string;
    FUserName : string;
    FPassword : string;
    FRepositoryType : TSourceType;
    FEnabled : boolean;
    FLock : TCriticalSection;
    //A request's error belongs to the thread that made it (keyed by thread id) : the IDE asks one repository
    //from many threads at once, and one query's ClearLastError must not wipe another's failure.
    FLastErrors : IDictionary<Cardinal, TRepositoryError>;
  protected
    //IPackageRepository;
    function GetRepositoryType : TSourceType;
    function GetName : string;
    function GetSource : string;
    procedure Configure(const source : ISourceConfig); virtual;
    function GetEnabled : boolean;
    procedure SetEnabled(const value : boolean);
    function GetLastError : string;
    function GetLastErrorCode : TErrorCode;
    procedure ClearLastError;
    //a request failed - remembered for the repository manager to report (see IPackageRepository.LastError).
    //reason reads on from 'Source [name] ', eg 'could not be reached : ...'.
    procedure RequestFailed(const reason : string; const code : TErrorCode = TErrorCode.E1201_PackageDownloadFailed);
    //for state a descendant sets up lazily (a service index, a catalog) - several threads may get there first.
    procedure EnterLock;
    procedure LeaveLock;
    //for the sources that can't provide one - it returns ''.
    function GetPackageReadMe(const cancellationToken : ICancellationToken; const packageId : string; const packageVersion : string; const compilerVersion : TCompilerVersion) : string; virtual;

    //exposing these for descendants
    property Logger : ILogger read FLogger;

    property Name : string read FName;
    property SourceUri : string read FSourceUri;
    property UserName : string read FUserName;
    property Password : string read FPassword;

    property RepositoryType : TSourceType read GetRepositoryType;
  public
    constructor Create(const logger : ILogger); virtual;
    destructor Destroy; override;
  end;

const
  //the largest readme a source gives, in bytes - the same limit as the gallery's.
  cMaxReadMeSize = 1024 * 1024;

//The text of a readme file, by its BOM. Without one it is UTF-8, or the ANSI code page when it isn't valid UTF-8.
function DecodeReadMe(const bytes : TBytes) : string;

implementation

uses
  WinApi.Windows;

function DecodeReadMe(const bytes : TBytes) : string;
var
  encoding : TEncoding;
  start : integer;
begin
  result := '';
  encoding := nil;
  start := TEncoding.GetBufferEncoding(bytes, encoding);
  if Length(bytes) = start then
    exit;
  if start = 0 then
    encoding := TEncoding.UTF8;
  try
    result := encoding.GetString(bytes, start, Length(bytes) - start);
  except
    on EEncodingError do
      result := '';
  end;
  //bytes that are not valid in the encoding raise in newer Delphi versions, and give '' in XE2.
  if result = '' then
    result := TEncoding.Default.GetString(bytes);
end;

{ TBaseRepository }

constructor TBaseRepository.Create(const logger : ILogger);
begin
  FLogger := logger;
  FLock := TCriticalSection.Create;
  FLastErrors := TCollections.CreateDictionary<Cardinal, TRepositoryError>;
end;

destructor TBaseRepository.Destroy;
begin
  FLock.Free;
  inherited;
end;

procedure TBaseRepository.EnterLock;
begin
  FLock.Enter;
end;

procedure TBaseRepository.LeaveLock;
begin
  FLock.Leave;
end;

procedure TBaseRepository.ClearLastError;
begin
  FLock.Enter;
  try
    FLastErrors.Remove(GetCurrentThreadId);
  finally
    FLock.Leave;
  end;
end;

function TBaseRepository.GetLastError : string;
var
  error : TRepositoryError;
begin
  result := '';
  FLock.Enter;
  try
    if FLastErrors.TryGetValue(GetCurrentThreadId, error) then
      result := error.Reason;
  finally
    FLock.Leave;
  end;
end;

function TBaseRepository.GetLastErrorCode : TErrorCode;
var
  error : TRepositoryError;
begin
  result := TErrorCode.E1201_PackageDownloadFailed;
  FLock.Enter;
  try
    if FLastErrors.TryGetValue(GetCurrentThreadId, error) then
      result := error.Code;
  finally
    FLock.Leave;
  end;
end;

procedure TBaseRepository.RequestFailed(const reason : string; const code : TErrorCode);
var
  error : TRepositoryError;
begin
  error.Reason := reason;
  error.Code := code;
  FLock.Enter;
  try
    FLastErrors[GetCurrentThreadId] := error;
  finally
    FLock.Leave;
  end;
  FLogger.Verbose('Source [' + FName + '] ' + reason);
end;

function TBaseRepository.GetEnabled: boolean;
begin
  result := FEnabled;
end;

function TBaseRepository.GetName : string;
begin
  result := FName;
end;

function TBaseRepository.GetPackageReadMe(const cancellationToken : ICancellationToken; const packageId : string; const packageVersion : string; const compilerVersion : TCompilerVersion) : string;
begin
  result := '';
end;

function TBaseRepository.GetRepositoryType : TSourceType;
begin
  result := FRepositoryType;
end;

function TBaseRepository.GetSource : string;
begin
  result := FSourceUri;
end;

procedure TBaseRepository.SetEnabled(const value: boolean);
begin
  FEnabled := value;
end;

procedure TBaseRepository.Configure(const source : ISourceConfig);
begin
  FName := source.Name;
  FSourceUri := source.Source;
  FUserName := source.UserName;
  FPassword := source.Password;
  FRepositoryType := source.SourceType;
  FEnabled := source.IsEnabled;
end;

end.

