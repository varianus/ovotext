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
{$I ..\..\codegen.inc}
unit monitoringthread;
interface

uses
  Classes, SysUtils, uCheckFileChange, BaseUnix, Linux, platformpath;

type

  { TPlatformMonitoring }

  TPlatformMonitoring = class(TWatcherThread)
  private
    FNotifyHandle: THandle;
    FEventPipe: TFilDes;
  protected
    function Init: boolean; override;
    procedure Cleanup; override;
    procedure TriggerTerminateEvent; override;
    procedure DoMonitor; override;
    procedure StartMonitoringPath(aPath: string; Data: TPlatformPath); override;
    procedure StopMonitoringPath(aPath: string; Data: TPlatformPath); override;

  end;

implementation

{ TPlatformMonitoring }

function TPlatformMonitoring.Init: boolean;
begin
  FEventPipe[0] := -1;
  FEventPipe[1] := -1;
  FNotifyHandle := inotify_init();
  Result := FNotifyHandle >= 0;
  if not Result then
  begin
    FNotifyHandle := feInvalidHandle;
    Exit;
  end;
  // create pipe for user triggered fake event
  if FpPipe(FEventPipe) = 0 then
  begin
    FpFcntl(FEventPipe[0], F_SETFD, FpFcntl(FEventPipe[0], F_GETFD) or 1);
    FpFcntl(FEventPipe[1], F_SETFD, FpFcntl(FEventPipe[1], F_GETFD) or 1);
    FpFcntl(FEventPipe[0], F_SetFl, FpFcntl(FEventPipe[0], F_GetFl) or O_NONBLOCK);
    FpFcntl(FEventPipe[1], F_SetFl, FpFcntl(FEventPipe[1], F_GetFl) or O_NONBLOCK);
  end
  else
  begin
    FileClose(FNotifyHandle);
    FNotifyHandle := feInvalidHandle;
    Result := False;
  end;
end;

procedure TPlatformMonitoring.Cleanup;
begin
  if FEventPipe[0] <> -1 then
  begin
    FileClose(FEventPipe[0]);
    FEventPipe[0] := -1;
  end;
  if FEventPipe[1] <> -1 then
  begin
    FileClose(FEventPipe[1]);
    FEventPipe[1] := -1;
  end;
  if FNotifyHandle <> feInvalidHandle then
  begin
    FileClose(FNotifyHandle);
    FNotifyHandle := feInvalidHandle;
  end;
end;

procedure TPlatformMonitoring.TriggerTerminateEvent;
var
  buf: char;
begin
  if (FNotifyHandle <> feInvalidHandle) and (FEventPipe[1] <> -1) then
  begin
    buf := #0;
    FileWrite(FEventPipe[1], buf, 1);
  end;
end;

procedure TPlatformMonitoring.DoMonitor;
const
  buffer_size = (sizeof(inotify_event) + MAX_PATH) * 8;
var
  bytes_to_parse, p, k: integer;
  buf: pchar = nil;
  ev, v: pinotify_event;
  fds: array[0..1] of tpollfd;
  ret: cint;
  ActivePath: TPlatformPath;
  FileName, OrigFileName: string;
  WData: Pointer;
  EvData: REventData;
  Events: TEventDataArray;
  EvCount: integer;
begin
  if (FNotifyHandle = feInvalidHandle) or
    (FEventPipe[0] = -1) or
    (FEventPipe[1] = -1) then
    Exit;

  try
    buf := GetMem(buffer_size);

    // set file descriptors
    fds[0].fd := FEventPipe[0];
    fds[0].events := POLLIN;

    fds[1].fd := FNotifyHandle;
    fds[1].events := POLLIN;

    while not Terminated do
    begin
      // wait for events
      repeat
        ret := fpPoll(@fds[0], Length(fds), -1);
      until (ret <> -1) or (fpGetErrNo <> ESysEINTR);

      if ret = -1 then
        Exit;

      if (fds[0].revents and POLLIN <> 0) then
      begin
        // clear pipe
        while FileRead(FEventPipe[0], buf^, 1) > 0 do ;
      end;

      if (fds[1].revents and POLLIN = 0) then
        Continue;

      // Read events.
      bytes_to_parse := FileRead(FNotifyHandle, buf^, buffer_size);
      if bytes_to_parse <= 0 then
        Continue;

      Events := nil;
      EvCount := 0;

      lock.Acquire;
      try
        p := 0;
        while p < bytes_to_parse do
        begin
          ev := pinotify_event(buf + p);

          if (ev^.mask and (IN_IGNORED or IN_Q_OVERFLOW)) = 0 then
          begin
            for ActivePath in Paths.Values do
            begin
              if ev^.wd = ActivePath.Handle then
              begin
                FileName := StrPas(PChar(@ev^.Name));
                if FMasterList.TryGetWatchInfo(IncludeTrailingPathDelimiter(ActivePath.Path) + FileName, OrigFileName, WData) then
                begin
                  EvData := Default(REventData);
                  EvData.Filename := OrigFileName;
                  EvData.Data := WData;

                  if (ev^.mask and (IN_MODIFY or IN_CLOSE_WRITE or IN_ATTRIB)) <> 0 then
                    EvData.Event := fwscModified
                  else if (ev^.mask and IN_DELETE) <> 0 then
                    EvData.Event := fwscDeleted
                  else if (ev^.mask and IN_MOVED_FROM) <> 0 then
                  begin
                    EvData.Event := fwscDeleted;
                    // Try to find related IN_MOVED_TO event in the same buffer
                    k := p + sizeof(inotify_event) + ev^.len;
                    while k < bytes_to_parse do
                    begin
                      v := pinotify_event(buf + k);
                      if ((v^.mask and IN_MOVED_TO) <> 0) and (v^.cookie = ev^.cookie) and (v^.wd = ev^.wd) then
                      begin
                        v^.mask := IN_IGNORED;
                        EvData.Event := fwscRenamed;
                        EvData.NewName := StrPas(PChar(@v^.Name));
                        Break;
                      end;
                      k := k + sizeof(inotify_event) + v^.len;
                    end;
                  end
                  else if (ev^.mask and IN_MOVED_TO) <> 0 then
                    EvData.Event := fwscModified
                  else if (ev^.mask and (IN_DELETE_SELF or IN_MOVE_SELF)) <> 0 then
                    EvData.Event := fwscNone
                  else
                    EvData.Event := fwscNone;

                  if EvData.Event <> fwscNone then
                  begin
                    SetLength(Events, EvCount + 1);
                    Events[EvCount] := EvData;
                    Inc(EvCount);
                  end;
                end;
                Break;
              end;
            end;
          end;

          p := p + sizeof(inotify_event) + ev^.len;
        end;
      finally
        lock.Release;
      end;

      if EvCount > 0 then
        SyncEvents(Events);
    end;

  finally
    if Assigned(buf) then
      FreeMem(buf);
  end;
end;

procedure TPlatformMonitoring.StartMonitoringPath(aPath: string; Data: TPlatformPath);
var
  hNotifyFilter: cuint32;
begin
  hNotifyFilter := IN_DELETE_SELF or IN_MOVE_SELF or
    IN_CREATE or IN_DELETE or IN_MOVE or
    IN_ATTRIB or IN_MODIFY or IN_CLOSE_WRITE;

  Data.Handle := inotify_add_watch(FNotifyHandle, PChar(aPath), hNotifyFilter);
  if Data.Handle < 0 then
    Data.Handle := feInvalidHandle;
end;

procedure TPlatformMonitoring.StopMonitoringPath(aPath: string; Data: TPlatformPath);
begin
  if Data.Handle <> feInvalidHandle then
  begin
    inotify_rm_watch(FNotifyHandle, Data.Handle);
    Data.Handle := feInvalidHandle;
  end;
end;

end.
