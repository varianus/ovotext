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
unit uScriptHandler;

interface

uses
  Classes, SysUtils, ueditor, ActnList, LCLProc, Config, Stringcostants, lclversion, generics.Collections,
  ReplaceDialog, JsonTools, uTextScript;

type

  { TScriptHandler }
  TScript = class
  public
    Name: string;
    Source: string;
    ShortCut: TShortCut;
    Limit:int64;
    UnNamed: boolean;
    Constructor Create;
  end;

  { TScriptList }

  TScriptList = class(specialize TObjectList<TScript>)
  public
    function ScriptNames(AList: TStrings): integer;
  end;


  TScriptHandler = class
  private
    fFactory: TEditorFactory;
    fOnListChange: TNotifyEvent;
    fOnStateChange: TNotifyEvent;
    fCurrentScript: TScript;
    InExecute: boolean;
    TextScript: TTextScript;

    FScripts: TScriptList;

  protected
    function LoadScripts: integer;
  public
    constructor Create(Factory: TEditorFactory);
    destructor Destroy; override;
    procedure SaveScript(NewName: string);
    procedure SaveScripts;
    procedure SignalChange;
    procedure RemoveUnsaved;
    property LastScript: TScript read fCurrentScript;
    property Scripts: TScriptList read FScripts;
    property Factory: TEditorFactory read ffactory;
    Property OnListChange: TNotifyEvent read fOnListChange write fOnListChange;
    procedure Add;
    procedure Execute(Script: TScript);
  end;

implementation

uses
  umain, Dialogs;

{ TScript }

constructor TScript.Create;
begin
  UnNamed := true;
  Limit := -1;
end;

  { TScriptList }

function TScriptList.ScriptNames(AList: TStrings): integer;
var
  i: integer;
begin
  AList.Clear;
  for i := 0 to Count - 1 do
    AList.AddObject(Items[I].Name, Items[i]);
end;

constructor TScriptHandler.Create(Factory: TEditorFactory);
begin
  inherited Create;
  fFactory := Factory;
  FScripts := TScriptList.Create(True);
  LoadScripts;
  fCurrentScript := nil;
end;

destructor TScriptHandler.Destroy;
begin
  RemoveUnsaved;
  FScripts.Free;
  TextScript.Free;

  inherited Destroy;
end;

procedure TScriptHandler.SaveScript(NewName: string);
begin
  fCurrentScript.Name := NewName;
  fCurrentScript.UnNamed := True;
  fCurrentScript := nil;
  SaveScripts;

end;

{ TScriptHandler }

procedure TScriptHandler.Add;
begin
  fCurrentScript      := TScript.Create;
  fCurrentScript.Name := RSScriptDefaultName;
  fCurrentScript.UnNamed := False;
  FScripts.Add(fCurrentScript);
  SaveScripts;
end;

procedure TScriptHandler.Execute(Script: TScript);
var
  CurrRow, i: integer;
  ed: TEditor;
begin
  ed := fFactory.CurrentEditor;
  if not Assigned(ed) then
    exit;

  ed.SetFocus;
  If not Assigned(TextScript) then
    TextScript := TTextScript.Create;

  TextScript.LoadScript(Script.Source);
  try
    ed.TextOperation(@TextScript.Execute, [tomSelection,tomFullText]);
  Except
    on e: exception do
      ShowMessageFmt(RSScriptError,[Script.Name,E.Message]);
  end;

end;


function TScriptHandler.LoadScripts: integer;
var
  NewScript: TScript;
  ArrayNode: TJsonNode;
  ScriptNode: TJsonNode;
begin

  FScripts.Clear;
  ArrayNode := ConfigObj.ConfigHolder.Find('Scripts');
  if not Assigned(ArrayNode) then
    exit;

  for ScriptNode in ArrayNode do
  begin
    NewScript      := TScript.Create;
    NewScript.Name := ScriptNode.GetValueDef('Name', '');
    NewScript.Source := ScriptNode.GetValueDef('Source', '');
    NewScript.ShortCut := ScriptNode.GetValueDef('Shortcut', 0);
    NewScript.UnNamed := True;
    FScripts.Add(NewScript);
  end;

end;

procedure TScriptHandler.SaveScripts;
var
  Script: TScript;
  ArrayNode: TJsonNode;
  ScriptNode: TJsonNode;
begin

  ArrayNode      := ConfigObj.ConfigHolder.Find('Scripts', True);
  ArrayNode.Kind := nkArray;
  ArrayNode.Clear;

  for Script in Scripts do
  begin
 //   if Script.UnNamed = False then
 //     Continue;

    ScriptNode := ArrayNode.Add('Script', nkObject);
    ScriptNode.Find('Name', True).AsString := Script.Name;
    ScriptNode.Find('Source', True).AsString := Script.Source;
    ScriptNode.Find('ShortCut', True).AsInteger := Script.ShortCut;
  end;

end;

procedure TScriptHandler.SignalChange;
begin
  if Assigned(fOnListChange) then
    fOnListChange(self);
end;

procedure TScriptHandler.RemoveUnsaved;
begin
  if not Assigned(fCurrentScript) then exit;

  FScripts.Remove(fCurrentScript);
  fCurrentScript := nil;

end;

initialization

finalization

end.
