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
unit uScriptEditor;

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, StdCtrls, Spin, ComCtrls, ueditor,
  SynEditKeyCmds, SynEdit, SynGutter, SynGutterBase, SynGutterChanges, SynGutterLineNumber, SynCompletion, ActnList,
  LCLProc, Stringcostants, SynHighlighterTextScript, uScriptHandler, SynEditMarks;

type

  { TFScriptEditor }

  TFScriptEditor = class(TForm)
    btnDelete: TButton;
    btnAdd: TButton;
    btnPlay: TButton;
    btnRename: TButton;
    lbScriptView: TListView;
    pnlTop: TPanel;
    PanelRepeat: TPanel;
    pnlButtons: TPanel;
    SynAutoComplete1: TSynAutoComplete;
    SynCompletion1: TSynCompletion;
    SynEdit1: TSynEdit;
    procedure btnAddClick(Sender: TObject);
    procedure btnDeleteClick(Sender: TObject);
    procedure btnPlayClick(Sender: TObject);
    procedure btnRenameClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormCreate(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure lbScriptViewSelectItem(Sender: TObject; Item: TListItem; Selected: boolean);
    procedure SynEdit1Change(Sender: TObject);
  private
    Handler: TScriptHandler;
    fUpdating: boolean;
    procedure ReloadScripts;

  public

  end;

procedure ShowScriptEditor(Handler: TScriptHandler);

implementation

uses
  Config;

var
  FScriptEditor: TFScriptEditor;

procedure ShowScriptEditor(Handler: TScriptHandler);
begin
  if not Assigned(FScriptEditor) then
    FScriptEditor := TFScriptEditor.Create(nil);
  FScriptEditor.Handler := Handler;
  FScriptEditor.ReloadScripts;
  FScriptEditor.Show;

end;


{$R *.lfm}

{ TFScriptEditor }

procedure TFScriptEditor.btnPlayClick(Sender: TObject);
var
  ed: TEditor;
begin
  ed := Handler.Factory.CurrentEditor;
  if not Assigned(ed) then
    exit;

  ed.SetFocus;

  Handler.Execute(TScript(lbScriptView.Selected.Data));

  //RUN

end;

procedure TFScriptEditor.btnDeleteClick(Sender: TObject);
var
  idx: integer;
begin
  if not Assigned(lbScriptView.Selected) then
    exit;
  idx := lbScriptView.Selected.Index;

  if MessageDlg(RSScript, format(RSScriptDelete, [lbScriptView.Selected.Caption]), mtConfirmation, [mbYes, mbNo], 0) = mrYes then
  begin
    Handler.Scripts.Remove(TScript(lbScriptView.Selected.Data));
    ReloadScripts;
    if idx < Handler.Scripts.Count then
      lbScriptView.Selected := lbScriptView.Items[idx]
    else
    if (Handler.Scripts.Count <> 0) then
      lbScriptView.Selected := lbScriptView.Items[idx - 1];
  end;

end;

procedure TFScriptEditor.btnAddClick(Sender: TObject);
begin
  Handler.Add;
  ReloadScripts;
end;

procedure TFScriptEditor.btnRenameClick(Sender: TObject);
var
  NewName: string;
begin
  if not Assigned(lbScriptView.Selected) then
    exit;

  NewName := trim(InputBox(RSScript, RSScriptNewName, lbScriptView.Selected.Caption));
  if (NewName <> '') and (NewName <> lbScriptView.Selected.Caption) then
    TScript(lbScriptView.Selected.Data).Name := NewName;
  ReloadScripts;

end;

procedure TFScriptEditor.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  if Assigned(lbScriptView.Selected) then
    TScript(lbScriptView.Selected.Data).Source := SynEdit1.Lines.Text;
  Handler.SaveScripts;
end;

procedure TFScriptEditor.FormCreate(Sender: TObject);
begin
  fUpdating := False;
end;

procedure TFScriptEditor.FormShow(Sender: TObject);
var
  DefaultAttr: TFontAttributes;
begin
  ReloadScripts;
  SynEdit1.Highlighter := ConfigObj.getHighLighter('.tsc');
  SynEdit1.Font.Assign(ConfigObj.Font);
  DefaultAttr := ConfigObj.ReadFontAttributes('Schema/Default/Text/', FontAttributes());

  SynEdit1.Font.Color := DefaultAttr.Foreground;
  SynEdit1.Font.Style := DefaultAttr.Styles;

  SynEdit1.Color := DefaultAttr.Background;

end;

procedure TFScriptEditor.lbScriptViewSelectItem(Sender: TObject; Item: TListItem; Selected: boolean);
begin
  try
    fUpdating := True;
    if Selected and Assigned(Item) and Assigned(Item.Data) then
    begin
      SynEdit1.Lines.Text := TScript(Item.Data).Source;
      SynEdit1.Enabled    := True;
    end
    else
    begin
      SynEdit1.Clear;
      SynEdit1.Enabled := False;
    end;

  finally
    fUpdating := False;
  end;

end;

procedure TFScriptEditor.SynEdit1Change(Sender: TObject);
begin
  if fUpdating then
    exit;

  if Assigned(lbScriptView.Selected) and Assigned(lbScriptView.Selected.Data) then
    TScript(lbScriptView.Selected.Data).Source := SynEdit1.Lines.Text;
end;

procedure TFScriptEditor.ReloadScripts;
var
  Script: TScript;
  Item: TListItem;
  i: integer;
begin
  lbScriptView.Clear;
  for i := 0 to Handler.Scripts.Count - 1 do
  begin
    Script    := Handler.Scripts[i];
    item      := lbScriptView.Items.Add;
    item.Caption := Script.Name;
    item.Data := Script;
    item.SubItems.Add(ShortCutToText(Script.ShortCut));
  end;
  Handler.SignalChange;
end;

initialization
  FScriptEditor := nil;

finalization
  if Assigned(FScriptEditor) then
    FScriptEditor.Free;

end.
