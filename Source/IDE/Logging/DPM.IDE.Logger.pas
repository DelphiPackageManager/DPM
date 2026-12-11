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


unit DPM.IDE.Logger;

interface

uses
  System.SyncObjs,
  Spring.Collections,
  ToolsApi,
  VSoft.Awaitable,
  DPM.Core.Types,
  DPM.Core.Logging,
  DPM.IDE.MessageService;

type
  IDPMIDELogger = interface(ILogger)
    ['{02CA41D0-F46A-4FB7-A743-DFCFA3E0EAD9}']
    procedure ShowMessageTab;

    procedure StartRestore(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndRestore(const success  : boolean);

    procedure StartInstall(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndInstall(const success  : boolean);

    procedure StartUnInstall(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndUnInstall(const success  : boolean);

    procedure StartVerifyCache(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndVerifyCache(const success  : boolean);

  end;

  TDPMIDELogger = class(TBaseLogger, IDPMIDELogger, ILogger)
  private
    {$IFDEF DEBUG}
    FMessageServices : IOTAMessageServices;
    FMessageGroup : IOTAMessageGroup;
    //Lines logged on a worker thread, waiting for the main thread - see AddIDEMessage.
    FPendingIDEMessages : IList<string>;
    FPendingIDEMessagesLock : TCriticalSection;
    {$ENDIF}
    FDPMMessageService : IDPMIDEMessageService;
    FTaskCancellation : ICancellationTokenSource;
    {$IFDEF DEBUG}
    procedure AddIDEMessage(const text : string);
    {$ENDIF}
    procedure TaskStarted(const cancellationTokenSource : ICancellationTokenSource; const task : TMessageTask);
    procedure TaskEnded(const success : boolean; const what : string);
  protected
    procedure WriteMessage(const level : TLogLevel; const text : string; const important : boolean); override;
    procedure DoClear; override;
    procedure DoNewLine; override;

    procedure ShowMessageTab;

    procedure StartProject(const fileName : string; const msg : string = '');
    procedure EndProject(const fileName : string; const msg : string = '');

    procedure StartRestore(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndRestore(const success  : boolean);

    procedure StartInstall(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndInstall(const success  : boolean);
    procedure StartUnInstall(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndUnInstall(const success  : boolean);

    procedure StartVerifyCache(const cancellationTokenSource : ICancellationTokenSource);
    procedure EndVerifyCache(const success  : boolean);


  public
    constructor Create(const dpmMessageService : IDPMIDEMessageService);
    destructor Destroy; override;
  end;


implementation

uses
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  DPM.Core.Diagnostics;

{$IFDEF DEBUG}
const
  //Bounded, as the log window's are - the oldest go first.
  cMaxPendingIDEMessages = 500;
{$ENDIF}

{ TDPMIDELogger }

constructor TDPMIDELogger.Create(const dpmMessageService : IDPMIDEMessageService);
begin
  inherited Create;
  FDPMMessageService := dpmMessageService;
  {$IFDEF DEBUG}
  FMessageServices := BorlandIDEServices as IOTAMessageServices;
  FMessageGroup := FMessageServices.AddMessageGroup('DPM');
  FMessageGroup.CanClose := false;
  FMessageGroup.AutoScroll := true;
  FPendingIDEMessages := TCollections.CreateList<string>;
  FPendingIDEMessagesLock := TCriticalSection.Create;
  {$ENDIF}
  Verbosity := TVerbosity.Normal; // we can set this from the options.
end;

destructor TDPMIDELogger.Destroy;
begin
{$IFDEF DEBUG}
  FMessageGroup := nil;
  FMessageServices := nil;
  FPendingIDEMessages := nil;
  FPendingIDEMessagesLock.Free;
{$ENDIF}
  inherited;
end;

{$IFDEF DEBUG}
//The IDE's message view is main thread only, like the rest of the IDE. Logging runs on worker threads too (the editor
//view's package feeds, searches and icon downloads, all at once) - adding to the view from one of those races the main
//thread and the other workers inside the IDE, and damages memory that isn't ours, at random. A worker's line waits here
//and goes in ahead of the next line the main thread logs, as the log window's do (TDPMIDEMessageService).
procedure TDPMIDELogger.AddIDEMessage(const text : string);
var
  lineRef : Pointer;
  pending : TArray<string>;
  i : integer;
begin
  if GetCurrentThreadId <> MainThreadID then
  begin
    FPendingIDEMessagesLock.Enter;
    try
      while FPendingIDEMessages.Count >= cMaxPendingIDEMessages do
        FPendingIDEMessages.Delete(0);
      FPendingIDEMessages.Add(text);
    finally
      FPendingIDEMessagesLock.Leave;
    end;
    exit;
  end;

  FPendingIDEMessagesLock.Enter;
  try
    pending := FPendingIDEMessages.ToArray;
    FPendingIDEMessages.Clear;
  finally
    FPendingIDEMessagesLock.Leave;
  end;
  for i := 0 to Length(pending) - 1 do
    FMessageServices.AddToolMessage('', pending[i], '', 0, 0, nil, lineRef, FMessageGroup);
  FMessageServices.AddToolMessage('', text, '', 0, 0, nil, lineRef, FMessageGroup);
end;
{$ENDIF}

procedure TDPMIDELogger.WriteMessage(const level : TLogLevel; const text : string; const important : boolean);
begin
{$IFDEF DEBUG}
  if level = TLogLevel.Debug then
    AddIDEMessage('DEBUG: ' + text)
  else
    AddIDEMessage(text);
{$ENDIF}
  case level of
    TLogLevel.Debug : FDPMMessageService.Debug('DEBUG: ' + text);
    TLogLevel.Verbose : FDPMMessageService.Verbose(text, important);
    TLogLevel.Information : FDPMMessageService.Information(text, important);
    TLogLevel.Success : FDPMMessageService.Success(text, important);
    TLogLevel.Warning : FDPMMessageService.Warning(text, important);
    TLogLevel.Error : FDPMMessageService.Error(text);
  end;
end;

procedure TDPMIDELogger.DoClear;
begin
{$IFDEF DEBUG}
  //only the main thread clears - as the log window does (see AddIDEMessage).
  if GetCurrentThreadId = MainThreadID then
    FMessageServices.ClearMessageGroup(FMessageGroup);
{$ENDIF}
  FDPMMessageService.Clear;
end;

procedure TDPMIDELogger.DoNewLine;
begin
{$IFDEF DEBUG}
  AddIDEMessage(' ');
{$ENDIF}
  FDPMMessageService.NewLine;
end;

procedure TDPMIDELogger.TaskStarted(const cancellationTokenSource : ICancellationTokenSource; const task : TMessageTask);
begin
  //a new task - an error the previous task reported must show again if this one hits it too.
  StartDiagnosticScope;
  FTaskCancellation := cancellationTokenSource;
  FDPMMessageService.TaskStarted(cancellationTokenSource, task);
end;

//The IDE action is the boundary that owns the cancellation token, so it is the one that says the action
//was cancelled - once, whatever was running when it stopped.
procedure TDPMIDELogger.TaskEnded(const success : boolean; const what : string);
begin
  if (FTaskCancellation <> nil) and FTaskCancellation.Token.IsCancelled then
    Warning(TWarningCode.W0004_OperationCancelled, what + ' was cancelled.', true);
  FTaskCancellation := nil;
  FDPMMessageService.TaskDone(success);
end;

procedure TDPMIDELogger.EndInstall(const success  : boolean);
begin
  TaskEnded(success, 'Install');
end;

procedure TDPMIDELogger.EndProject(const fileName : string; const msg : string);
{$IFDEF DEBUG}
var
  lineRef : Pointer;
{$ENDIF}
begin
{$IFDEF DEBUG}
  FMessageServices.AddToolMessage(fileName, 'Done.' + msg, '', 0, 0, nil, lineRef, FMessageGroup);
{$ENDIF}
end;

procedure TDPMIDELogger.EndRestore(const success  : boolean);
begin
{$IFDEF DEBUG}
  FMessageServices.AddTitleMessage('DPM Restore done.', FMessageGroup);
{$ENDIF}
  TaskEnded(success, 'Restore');
end;

procedure TDPMIDELogger.EndUnInstall(const success  : boolean);
begin
{$IFDEF DEBUG}
  FMessageServices.AddTitleMessage('DPM Install done.', FMessageGroup);
{$ENDIF}
  TaskEnded(success, 'Uninstall');
end;

procedure TDPMIDELogger.ShowMessageTab;
begin
{$IFDEF DEBUG}
 FMessageServices.ShowMessageView(FMessageGroup);
{$ENDIF}
end;

procedure TDPMIDELogger.StartInstall(const cancellationTokenSource : ICancellationTokenSource);
begin
  TaskStarted(cancellationTokenSource, mtInstall);
end;

procedure TDPMIDELogger.StartProject(const fileName : string; const msg : string);
var
  lineRef : Pointer;
begin
{$IFDEF DEBUG}
  FMessageServices.AddToolMessage(fileName, 'Restoring packages...' + msg, '', 0, 0, nil, lineRef, FMessageGroup);
{$ENDIF}
end;

procedure TDPMIDELogger.StartRestore(const cancellationTokenSource : ICancellationTokenSource);
begin
{$IFDEF DEBUG}
  FMessageServices.AddTitleMessage('Restoring DPM packages', FMessageGroup);
{$ENDIF}
  TaskStarted(cancellationTokenSource, mtRestore);
end;

procedure TDPMIDELogger.StartUnInstall(const cancellationTokenSource : ICancellationTokenSource);
begin
  TaskStarted(cancellationTokenSource, mtUninstall);
end;

procedure TDPMIDELogger.StartVerifyCache(const cancellationTokenSource : ICancellationTokenSource);
begin
  TaskStarted(cancellationTokenSource, mtVerifyCache);
end;

procedure TDPMIDELogger.EndVerifyCache(const success : boolean);
begin
  TaskEnded(success, 'Verifying the package cache');
end;

end.
