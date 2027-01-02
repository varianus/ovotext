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
unit platformfocus;

interface

procedure AllowForegroundWindow;
procedure BringWindowToFront(AHandle: PtrUInt);

implementation

uses
  Windows;

const
  ASFW_ANY = DWORD(-1);

function AllowSetForegroundWindow(dwProcessId: DWORD): BOOL; stdcall; external 'user32' name 'AllowSetForegroundWindow';

procedure AllowForegroundWindow;
begin
  AllowSetForegroundWindow(ASFW_ANY);
end;

procedure BringWindowToFront(AHandle: PtrUInt);
var
  Wnd: HWND;
begin
  Wnd := HWND(AHandle);
  if IsIconic(Wnd) then
    ShowWindow(Wnd, SW_RESTORE);
  SetForegroundWindow(Wnd);
end;

end.
