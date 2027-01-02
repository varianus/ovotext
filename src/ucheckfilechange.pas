{ Ovotext - simple text editor

  Copyright (C) 2015 Marco Caselli <marcocas@gmail.com>

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 2 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  A copy of the GNU General Public License is available on the World Wide Web
  at <http://www.gnu.org/copyleft/gpl.html>. You can also obtain it by writing
  to the Free Software Foundation, Inc., 59 Temple Place - Suite 330, Boston,
  MA 02111-1307, USA.
}
{$I codegen.inc}
unit uCheckFileChange;

interface

uses
  Classes, SysUtils, Forms, Generics.Collections, syncobjs, LazUTF8, platformpath;

type

  TFileInfo = record
    Exists: boolean;
    Time: longint;
    Size: int64;
  end;

  TFWStateChange = (fwscNone, fwscDeleted, fwscModified, fwscRenamed);

  TFWStateEvent = procedure(Sender: TObject; FileName: TFileName; Data: Pointer; State: TFWStateChange) of object;

  TFWStrategy = (fwsOnDemand, fwsRealTime);
  TWatcherThread = class;

  { TFileWatch }
  TFileWatch = class
  private
    FFileName: string;
    FileInfo: TFileInfo;
    FData: Pointer;
    FStrategy: TFWStrategy;
    function GetFileInfo(const FileName: string): TFileInfo;
  public
    property FileName: string read FFileName;
    property Data: Pointer read FData;
    constructor Create(AFileName: TFilename; Strategy: TFWStrategy; AData: Pointer = nil);
    function CheckFile: TFWStateChange;
    procedure Reset;
  end;

  TWatchList = specialize TFastObjectHashMap<string, TFileWatch>;

  TFileWatcher = class
  private
    WatchLock: TCriticalSection;
    FInSyncCallback: boolean;
    FStopMonitorPending: boolean;
    procedure EnsureMonitor;
    procedure StopMonitor;
  protected
    WatchList: TWatchList;
    FOnFileStateChange: TFWStateEvent;
    Monitor: TWatcherThread;
    procedure SetOnFileStateChange(AValue: TFWStateEvent);
    procedure TerminatedEvent(Aobject: Tobject);
  public
    procedure AddFile(const FileName: TFileName; Strategy: TFWStrategy; Data: Pointer);
    procedure RemoveFile(const FileName: TFileName);
    procedure Update(const FileName: TFileName);
    function GetWatch(const FileName: TFileName): TFileWatch;
    function TryGetWatchInfo(const FileName: TFileName; out OrigFileName: string; out AData: Pointer): boolean;
    function HasWatch(const FileName: TFileName): boolean;
    procedure ChangeStrategy(const FileName: TFileName; Strategy: TFWStrategy);

    procedure CheckFiles;
    property OnFileStateChange: TFWStateEvent read FOnFileStateChange write SetOnFileStateChange;

    constructor Create;
    destructor Destroy; override;

  end;

type

  { TWatcherThread }
  TWatcherThread = class(TThread)
  public
  type
    TPaths = specialize TFastObjectHashMap<string, TPlatformPath>;
    REventData = record
      Filename: string;
      NewName: string;
      Event: TFWStateChange;
      Data: pointer;
    end;
    TEventDataArray = array of REventData;

  private
    FInitialized: boolean;
    procedure DoWatcherEvent;
  protected
    lock: TCriticalSection;
    Paths: TPaths;
    FCurrentEventData: REventData;
    FMasterList: TFileWatcher;
    function Init: boolean; virtual; abstract;
    procedure Cleanup; virtual; abstract;
    procedure StartMonitoringPath(aPath: string; Data: TPlatformPath); virtual; abstract;
    procedure StopMonitoringPath(aPath: string; Data: TPlatformPath); virtual; abstract;
    procedure FreePath(Data: TPlatformPath); virtual;
    function IsActivePath(aObj: Pointer): boolean;
    procedure DoMonitor; virtual; abstract;
    procedure TriggerTerminateEvent; virtual; abstract;
    procedure SyncEvents(const Events: TEventDataArray);
  public
    procedure Execute; override;
    function AddWatch(aWatch: TFileWatch): integer;
    function RemoveWatch(aWatch: TFileWatch): integer;
    procedure SyncDoWatcherEvent;
    constructor Create(MasterList: TFileWatcher);
    destructor Destroy; override;
    procedure Terminate;

  end;

implementation

uses monitoringthread;

function NormalizeWatchKey(const FileName: TFileName): string;
begin
  {$IFDEF WINDOWS}
  Result := UTF8LowerCase(ExpandFileName(FileName));
  {$ELSE}
  Result := ExpandFileName(FileName);
  {$ENDIF}
end;

  { TWatcherThread }

procedure TWatcherThread.Execute;
begin
  if FInitialized then
    DoMonitor;
end;

procedure TWatcherThread.FreePath(Data: TPlatformPath);
begin
  Data.Free;
end;

function TWatcherThread.IsActivePath(aObj: Pointer): boolean;
var
  P: TPlatformPath;
begin
  Result := False;
  for P in Paths.Values do
    if pointer(P) = aObj then
    begin
      Result := True;
      Exit;
    end;
end;

function TWatcherThread.AddWatch(aWatch: TFileWatch): integer;
var
  aPath, aKey: string;
  Data: TPlatformPath;
begin
  Result := 0;
  lock.Acquire;
  try
    aPath := ExtractFilePath(aWatch.FFileName);
    aKey := NormalizeWatchKey(aPath);
    if Paths.TryGetValue(aKey, Data) then
    begin
      Inc(Data.RefCount);
      Result := Data.RefCount;
      Exit;
    end;
    Data := TPlatformPath.Create;
    Data.Path := aPath;
    Data.RefCount := 1;
    Paths.Add(aKey, Data);
    StartMonitoringPath(aPath, Data);
    if Data.Handle = feInvalidHandle then
    begin
      Paths.Remove(aKey);
      Data.Free;
      Result := 0;
    end
    else
      Result := Data.RefCount;
  finally
    lock.Release;
  end;
end;

function TWatcherThread.RemoveWatch(aWatch: TFileWatch): integer;
var
  aKey: string;
  Data: TPlatformPath;
  ShouldTerminate: boolean;
begin
  Result := 0;
  ShouldTerminate := False;
  lock.Acquire;
  try
    aKey := NormalizeWatchKey(ExtractFilePath(aWatch.FFileName));
    if not Paths.TryGetValue(aKey, Data) then
    begin
      Result := Paths.Count;
      Exit;
    end;

    if Data.RefCount > 1 then
    begin
      Dec(Data.RefCount);
      Result := Paths.Count;
    end
    else
    begin
      StopMonitoringPath(Data.Path, Data);
      Paths.Remove(aKey);
      FreePath(Data);
      Result := Paths.Count;
      ShouldTerminate := (Paths.Count = 0);
    end;
  finally
    lock.Release;
  end;

  if ShouldTerminate then
    Terminate;
end;

procedure TWatcherThread.SyncEvents(const Events: TEventDataArray);
var
  i: integer;
begin
  for i := 0 to High(Events) do
  begin
    if Terminated or Application.Terminated then
      Exit;
    FCurrentEventData := Events[i];
    SyncDoWatcherEvent;
  end;
end;

procedure TWatcherThread.SyncDoWatcherEvent;
begin
  if not Application.Terminated then
    Synchronize(@DoWatcherEvent);
end;

procedure TWatcherThread.DoWatcherEvent;
begin
  if Assigned(FMasterList) and Assigned(FMasterList.OnFileStateChange) and
     FMasterList.HasWatch(FCurrentEventData.Filename) then
  begin
    FMasterList.FInSyncCallback := True;
    try
      FMasterList.OnFileStateChange(FMasterList, FCurrentEventData.Filename, FCurrentEventData.Data, FCurrentEventData.Event);
    finally
      FMasterList.FInSyncCallback := False;
    end;
  end;
end;

constructor TWatcherThread.Create(MasterList: TFileWatcher);
begin
  FMasterList := MasterList;
  lock := TCriticalSection.Create;
  Paths := TPaths.Create([]);
  FInitialized := Init;
  inherited Create(False);
end;

destructor TWatcherThread.Destroy;
var
  P: TPlatformPath;
begin
  Cleanup;
  for P in Paths.Values do
    P.Free;
  Paths.Clear;
  Paths.Free;
  lock.Free;
  inherited Destroy;
end;

procedure TWatcherThread.Terminate;
begin
  inherited Terminate;
  TriggerTerminateEvent;
end;

{ TFileWatch }

function TFileWatch.GetFileInfo(const FileName: string): TFileInfo;
var
  Info: TSearchRec;
  A: integer;
begin
  Result := Default(TFileInfo);
  A := faAnyFile and not faDirectory;
  Result.Exists := FindFirst(FileName, A, Info) = 0;
  if Result.Exists then
  begin
    Result.Time := Info.Time;
    Result.Size := Info.Size;
    FindClose(Info);
  end;
end;

constructor TFileWatch.Create(AFileName: TFilename; Strategy: TFWStrategy;
  AData: Pointer);
begin
  FFileName := AFileName;
  FData := AData;
  FStrategy := Strategy;
  if Strategy = fwsOnDemand then
    Reset;
end;

function TFileWatch.CheckFile: TFWStateChange;
var
  wFileInfo: TFileInfo;
begin
  Result := fwscNone;
  wFileInfo := GetFileInfo(FFileName);

  try
    if not wFileInfo.Exists then
    begin
      if FileInfo.Exists then
      begin
        Result := fwscDeleted;
        Exit;
      end;
    end
    else
    begin
      if not FileInfo.Exists then
      begin
        Result := fwscModified;
        Exit;
      end;
    end;

    if wFileInfo.Exists and
      ((wFileInfo.Size <> FileInfo.Size) or
      (wFileInfo.Time <> FileInfo.Time))
    then
    begin
      Result := fwscModified;
    end;
  finally
    FileInfo := wFileInfo;
  end;
end;

procedure TFileWatch.Reset;
begin
  FileInfo := GetFileInfo(FFileName);
end;

{ TFileWatcher }

procedure TFileWatcher.SetOnFileStateChange(AValue: TFWStateEvent);
begin
  if FOnFileStateChange = AValue then Exit;
  FOnFileStateChange := AValue;
end;

procedure TFileWatcher.TerminatedEvent(Aobject: Tobject);
begin
  // Kept for backward compatibility; thread lifetime is managed by StopMonitor.
end;

procedure TFileWatcher.AddFile(const FileName: TFileName;
  Strategy: TFWStrategy; Data: Pointer);
var
  tmpFW: TFileWatch;
  Key: string;
begin
  Key := NormalizeWatchKey(FileName);
  WatchLock.Acquire;
  try
    if WatchList.ContainsKey(Key) then
      Exit;

    tmpFW := TFileWatch.Create(FileName, Strategy, Data);
    WatchList.Add(Key, tmpFW);
  finally
    WatchLock.Release;
  end;

  if Strategy = fwsRealTime then
  begin
    EnsureMonitor;
    if Monitor.AddWatch(tmpFW) = 0 then
    begin
      WatchLock.Acquire;
      try
        tmpFW.FStrategy := fwsOnDemand;
        tmpFW.Reset;
      finally
        WatchLock.Release;
      end;
    end;
  end;
end;

procedure TFileWatcher.RemoveFile(const FileName: TFileName);
var
  Data: TFileWatch;
  Key: string;
  WasRealTime, NeedStop: boolean;
begin
  Key := NormalizeWatchKey(FileName);
  NeedStop := False;
  WatchLock.Acquire;
  try
    if not WatchList.TryGetValue(Key, Data) then
      Exit;
    WasRealTime := (Data.FStrategy = fwsRealTime);
  finally
    WatchLock.Release;
  end;

  if WasRealTime and Assigned(Monitor) then
    NeedStop := (Monitor.RemoveWatch(Data) = 0);

  WatchLock.Acquire;
  try
    WatchList.Remove(Key);
  finally
    WatchLock.Release;
  end;

  if NeedStop then
    StopMonitor;
end;

procedure TFileWatcher.Update(const FileName: TFileName);
var
  Data: TFileWatch;
  Key: string;
begin
  Key := NormalizeWatchKey(FileName);
  WatchLock.Acquire;
  try
    if WatchList.TryGetValue(Key, Data) then
      Data.Reset;
  finally
    WatchLock.Release;
  end;
end;

function TFileWatcher.GetWatch(const FileName: TFileName): TFileWatch;
var
  Key: string;
begin
  Key := NormalizeWatchKey(FileName);
  WatchLock.Acquire;
  try
    if not WatchList.TryGetValue(Key, Result) then
      Result := nil;
  finally
    WatchLock.Release;
  end;
end;

function TFileWatcher.TryGetWatchInfo(const FileName: TFileName;
  out OrigFileName: string; out AData: Pointer): boolean;
var
  Data: TFileWatch;
  Key: string;
begin
  Key := NormalizeWatchKey(FileName);
  WatchLock.Acquire;
  try
    Result := WatchList.TryGetValue(Key, Data);
    if Result then
    begin
      OrigFileName := Data.FFileName;
      AData := Data.FData;
    end
    else
    begin
      OrigFileName := '';
      AData := nil;
    end;
  finally
    WatchLock.Release;
  end;
end;

function TFileWatcher.HasWatch(const FileName: TFileName): boolean;
var
  Key: string;
begin
  Key := NormalizeWatchKey(FileName);
  WatchLock.Acquire;
  try
    Result := WatchList.ContainsKey(Key);
  finally
    WatchLock.Release;
  end;
end;

procedure TFileWatcher.ChangeStrategy(const FileName: TFileName;
  Strategy: TFWStrategy);
var
  Data: TFileWatch;
  Key: string;
  NeedStop: boolean;
begin
  Key := NormalizeWatchKey(FileName);
  NeedStop := False;
  WatchLock.Acquire;
  try
    if not WatchList.TryGetValue(Key, Data) then
      Exit;
    if Data.FStrategy = Strategy then
      Exit;
  finally
    WatchLock.Release;
  end;

  case Strategy of
    fwsOnDemand:
    begin
      if Assigned(Monitor) then
        NeedStop := (Monitor.RemoveWatch(Data) = 0);
      WatchLock.Acquire;
      try
        Data.Reset;
        Data.FStrategy := fwsOnDemand;
      finally
        WatchLock.Release;
      end;
      if NeedStop then
        StopMonitor;
    end;
    fwsRealTime:
    begin
      EnsureMonitor;
      if Monitor.AddWatch(Data) > 0 then
      begin
        WatchLock.Acquire;
        try
          Data.FStrategy := fwsRealTime;
        finally
          WatchLock.Release;
        end;
      end;
    end;
  end;
end;

procedure TFileWatcher.EnsureMonitor;
begin
  if (FStopMonitorPending or (Assigned(Monitor) and Monitor.Finished)) and (not FInSyncCallback) then
    StopMonitor;
  if not Assigned(Monitor) then
  begin
    FStopMonitorPending := False;
    Monitor := TPlatformMonitoring.Create(Self);
  end;
end;

procedure TFileWatcher.StopMonitor;
var
  T: TWatcherThread;
begin
  if FInSyncCallback then
  begin
    // Cannot WaitFor the watcher thread from inside its own Synchronize callback.
    if Assigned(Monitor) then
      Monitor.Terminate;
    FStopMonitorPending := True;
    Exit;
  end;

  FStopMonitorPending := False;
  T := Monitor;
  Monitor := nil;
  if Assigned(T) then
  begin
    T.Terminate;
    T.WaitFor;
    T.Free;
  end;
end;

procedure TFileWatcher.CheckFiles;
type
  TPendingEvent = record
    Key: string;
    FileName: string;
    Data: Pointer;
    State: TFWStateChange;
  end;
var
  fState: TFWStateChange;
  i, Count: integer;
  Pair: specialize TPair<string, TFileWatch>;
  Pending: array of TPendingEvent;
begin
  if FStopMonitorPending and (not FInSyncCallback) then
    StopMonitor;
  Pending := nil;
  Count := 0;
  WatchLock.Acquire;
  try
    for Pair in WatchList do
    begin
      if Pair.Value.FStrategy = fwsOnDemand then
      begin
        fState := Pair.Value.CheckFile;
        if fState <> fwscNone then
        begin
          SetLength(Pending, Count + 1);
          Pending[Count].Key := Pair.Key;
          Pending[Count].FileName := Pair.Value.FFileName;
          Pending[Count].Data := Pair.Value.Data;
          Pending[Count].State := fState;
          Inc(Count);
        end;
      end;
    end;
  finally
    WatchLock.Release;
  end;

  for i := 0 to Count - 1 do
  begin
    if Assigned(FOnFileStateChange) and HasWatch(Pending[i].FileName) then
      FOnFileStateChange(Self, Pending[i].FileName, Pending[i].Data, Pending[i].State);
  end;
end;

constructor TFileWatcher.Create;
begin
  WatchLock := TCriticalSection.Create;
  WatchList := TWatchList.Create([doOwnsValues]);
end;

destructor TFileWatcher.Destroy;
begin
  StopMonitor;
  WatchLock.Acquire;
  try
    WatchList.Clear;
  finally
    WatchLock.Release;
  end;
  WatchList.Free;
  WatchLock.Free;
  inherited Destroy;
end;

end.
