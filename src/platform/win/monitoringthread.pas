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
unit monitoringthread;

interface

uses
  Classes, SysUtils, uCheckFileChange, Windows, JwaWinNT, JwaWinBase, platformpath;

type

  { TPlatformMonitoring }

  TPlatformMonitoring = class(TWatcherThread)
  private
    FCompletionPort: HANDLE;
    FRetiredPaths: TList;
    function ReadChanges(const DirectoryHandle: THandle; var Overlapped: TOverlapped; Buffer: pbyte): boolean;
    function TryFreeRetiredPath(aObj: Pointer; aOverlapped: POverlapped): boolean;
  protected
    function Init: boolean; override;
    procedure Cleanup; override;
    procedure TriggerTerminateEvent; override;
    procedure DoMonitor; override;
    procedure StartMonitoringPath(aPath: string; Data: TPlatformPath); override;
    procedure StopMonitoringPath(aPath: string; Data: TPlatformPath); override;
    procedure FreePath(Data: TPlatformPath); override;

  end;

implementation


{ TPlatformMonitoring }

function TPlatformMonitoring.Init: boolean;
begin
  FCompletionPort := CreateIoCompletionPort(INVALID_HANDLE_VALUE, 0, 0, 0);
  Result := FCompletionPort <> 0;
  if Result then
    FRetiredPaths := TList.Create;
end;

procedure TPlatformMonitoring.Cleanup;
var
  i: integer;
begin
  if Assigned(FRetiredPaths) then
  begin
    for i := 0 to FRetiredPaths.Count - 1 do
      TPlatformPath(FRetiredPaths[i]).Free;
    FreeAndNil(FRetiredPaths);
  end;
  if FCompletionPort <> 0 then
  begin
    CloseHandle(FCompletionPort);
    FCompletionPort := 0;
  end;
end;

function TPlatformMonitoring.TryFreeRetiredPath(aObj: Pointer; aOverlapped: POverlapped): boolean;
var
  Idx: integer;
  P: TPlatformPath;
begin
  Result := False;
  if not Assigned(FRetiredPaths) then
    Exit;
  Idx := FRetiredPaths.IndexOf(aObj);
  if Idx >= 0 then
  begin
    P := TPlatformPath(FRetiredPaths[Idx]);
    if (aOverlapped = nil) or (aOverlapped = @P.fOverlapped) then
    begin
      FRetiredPaths.Delete(Idx);
      P.Free;
    end;
    Result := True;
  end;
end;

procedure TPlatformMonitoring.FreePath(Data: TPlatformPath);
begin
  if Data.PendingIO and Assigned(FRetiredPaths) then
    FRetiredPaths.Add(Pointer(Data))
  else
    Data.Free;
end;

procedure TPlatformMonitoring.TriggerTerminateEvent;
begin
  if FCompletionPort <> 0 then
    PostQueuedCompletionStatus(FCompletionPort, 0, 0, nil);
end;

procedure TPlatformMonitoring.DoMonitor;
var
  BytesTransferred: DWORD;
  CompletionKey: nativeuint;
  aOverlapped: POverlapped;
  NotifyInfo: PFILE_NOTIFY_INFORMATION;
  Offset, NameLen: DWORD;
  aPath: TPlatformPath;
  WideFileName: UnicodeString;
  FileNameUTF8, OrigFileName: string;
  WData: Pointer;
  Ev: REventData;
  Events: TEventDataArray;
  EvCount: integer;
  Ok: boolean;
begin
  while not Terminated do
  begin
    Events := nil;
    EvCount := 0;
    Ok := GetQueuedCompletionStatus(FCompletionPort, BytesTransferred, CompletionKey, aOverlapped, INFINITE);

    if not Ok then
    begin
      if aOverlapped = nil then
      begin
        OutputDebugString('GetQueuedCompletionStatus failed');
        Break;
      end;
      // Single directory operation was canceled/aborted; retire it and continue monitoring others.
      lock.Acquire;
      try
        TryFreeRetiredPath(Pointer(CompletionKey), aOverlapped);
      finally
        lock.Release;
      end;
      Continue;
    end;

    // Terminate sentinel
    if (CompletionKey = 0) and (aOverlapped = nil) then
      Break;

    lock.Acquire;
    try
      if TryFreeRetiredPath(Pointer(CompletionKey), aOverlapped) then
        Continue;
      if not IsActivePath(Pointer(CompletionKey)) then
        Continue;

      aPath := TPlatformPath(CompletionKey);
      aPath.PendingIO := False;

      if BytesTransferred > 0 then
      begin
        Offset := 0;
        while Offset < BytesTransferred do
        begin
          if Offset + SizeOf(DWORD) * 3 > BytesTransferred then
            Break;
          NotifyInfo := PFILE_NOTIFY_INFORMATION(aPath.Buffer + Offset);
          NameLen := NotifyInfo^.FileNameLength;
          if Offset + SizeOf(DWORD) * 3 + NameLen > BytesTransferred then
            Break;

          SetString(WideFileName, NotifyInfo^.FileName, NameLen div SizeOf(WideChar));
          FileNameUTF8 := UTF8Encode(WideFileName);

          if FMasterList.TryGetWatchInfo(IncludeTrailingPathDelimiter(aPath.Path) + FileNameUTF8, OrigFileName, WData) then
          begin
            Ev := Default(REventData);
            Ev.Filename := OrigFileName;
            Ev.Data := WData;
            case NotifyInfo^.Action of
              FILE_ACTION_MODIFIED,
              FILE_ACTION_ADDED,
              FILE_ACTION_RENAMED_NEW_NAME:
                Ev.Event := fwscModified;
              FILE_ACTION_REMOVED:
                Ev.Event := fwscDeleted;
              FILE_ACTION_RENAMED_OLD_NAME:
                Ev.Event := fwscRenamed;
              else
                Ev.Event := fwscNone;
            end;
            if Ev.Event <> fwscNone then
            begin
              SetLength(Events, EvCount + 1);
              Events[EvCount] := Ev;
              Inc(EvCount);
            end;
          end;

          if NotifyInfo^.NextEntryOffset = 0 then
            Break;
          Inc(Offset, NotifyInfo^.NextEntryOffset);
        end;
      end;

      // Reissue ReadDirectoryChangesW if still active (also handles BytesTransferred = 0 overflow).
      if (not Terminated) and (aPath.Handle <> feInvalidHandle) then
        aPath.PendingIO := ReadChanges(aPath.Handle, aPath.fOverlapped, aPath.Buffer);
    finally
      lock.Release;
    end;

    if EvCount > 0 then
      SyncEvents(Events);
  end;
end;

procedure TPlatformMonitoring.StartMonitoringPath(aPath: string; Data: TPlatformPath);
begin
  Data.PendingIO := False;
  Data.Handle := CreateFileW(pwidechar(UTF8Decode('\\?\' + Data.Path)),
    FILE_LIST_DIRECTORY,
    FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
    nil,
    OPEN_EXISTING,
    FILE_FLAG_BACKUP_SEMANTICS or FILE_FLAG_OVERLAPPED,
    0);

  if Data.Handle = INVALID_HANDLE_VALUE then
  begin
    Data.Handle := feInvalidHandle;
    Exit;
  end;

  if CreateIoCompletionPort(Data.Handle, FCompletionPort, nativeuint(Data), 0) = 0 then
  begin
    CloseHandle(Data.Handle);
    Data.Handle := feInvalidHandle;
    Exit;
  end;

  if not ReadChanges(Data.Handle, Data.fOverlapped, Data.Buffer) then
  begin
    CloseHandle(Data.Handle);
    Data.Handle := feInvalidHandle;
    Data.PendingIO := False;
  end
  else
    Data.PendingIO := True;
end;

function TPlatformMonitoring.ReadChanges(const DirectoryHandle: THandle; var Overlapped: TOverlapped; Buffer: pbyte): boolean;
begin
  // hEvent is not used with IOCP and must remain 0 to avoid leaking kernel handles.
  ZeroMemory(@Overlapped, SizeOf(TOverlapped));

  Result := ReadDirectoryChangesW(
    DirectoryHandle,
    Buffer,
    READDIRECTORYCHANGESW_BUFFERSIZE,
    False,
    FILE_NOTIFY_CHANGE_FILE_NAME or
    FILE_NOTIFY_CHANGE_DIR_NAME or
    FILE_NOTIFY_CHANGE_ATTRIBUTES or
    FILE_NOTIFY_CHANGE_SIZE or
    FILE_NOTIFY_CHANGE_LAST_WRITE,
    nil,
    @Overlapped,
    nil
    );

  if not Result then
    OutputDebugString(PChar('ReadDirectoryChangesW failed: ' + SysErrorMessage(GetLastError)));
end;

procedure TPlatformMonitoring.StopMonitoringPath(aPath: string; Data: TPlatformPath);
var
  tmpHandle: THandle;
begin
  if Data.Handle <> feInvalidHandle then
  begin
    tmpHandle := Data.Handle;
    Data.Handle := feInvalidHandle;
    CloseHandle(tmpHandle);
  end;
  if Data.fOverlapped.hEvent <> 0 then
  begin
    CloseHandle(Data.fOverlapped.hEvent);
    Data.fOverlapped.hEvent := 0;
  end;
end;

end.
