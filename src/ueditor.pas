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
unit ueditor;

{$IFDEF WINDOWS}
{$DEFINE NEEDCLOSEBTN}
{$ENDIF}

interface

uses
  Classes, SysUtils, Controls, Dialogs, ComCtrls, LCLProc, LCLType,
  Generics.Collections,
  SynEditTypes, SynEdit, SynGutter, SynGutterMarks, SynGutterLineNumber,
  SynPluginMultiCaret, SynPluginSyncroEdit, SynEditKeyCmds, SynEditSearch, SynEditMarks,
  SynEditMouseCmds, SynEditLines, SynEditWrappedView, Stringcostants, Forms, Graphics, Config, udmmain,
  uCheckFileChange, Clipbrd, LConvEncoding, LazStringUtils, LazUTF16, LazEditHighlighter,
  ReplaceDialog, SupportFuncs, JsonTools, LCLVersion, Comparer;

type

  TEditor = class;
  TEditorTabSheet = class;
  TEditorFactory = class;

  TTextLevel = (tomSelection, tomLines, tomFullText);
  TTextOperationLevel = set of TTextLevel;

const
  DefaultOperationLevel = [tomSelection, tomLines];

var
  LineEndings: array[TSynLinesFileLineEndType] of string = (lineending, '', #13#10, #13, #10);

type
  TTextOperation = function(const Param: string): string;
  TTextOperationMethod = function(const Param: string): string of object;

type
  TMatch = record
    Column: integer;
    Length: integer;
  end;

  { TFindResult }

  { TFoundFile }

  TFoundFile = class
  public
    FileName:TFileName;
    constructor Create(AFileName:TFileName); overload;
  end;



  TFindResult = class
  private
    FCount: integer;
  public
    Line: integer;
    Text: string;
    Matches: array of TMatch;
    property Count: integer read FCount;
    procedure AddMatch(Column, Length: integer);
    constructor Create;
  end;

  TFindAllResults = class(specialize TObjectList<TFindResult>)
  public
    LinesCount: integer;
    SearchTerm: string;
    FileName: TFileName;
  end;

type
  { TEditor }
  TOnBeforeClose = procedure(Editor: TEditor; var Cancel: boolean) of object;
  TOnEditorEvent = procedure(Editor: TEditor) of object;
  TOnSearchReplaceEvent = procedure(Sender: TObject; const ASearch, AReplace: string; AOptions: TMySynSearchOptions) of object;

  TEditor = class(TSynEdit)
  private
    FFileName: TFilename;
    fMonitoring: boolean;
    FOnSearchReplace: TOnSearchReplaceEvent;
    FSheet: TEditorTabSheet;
    FUntitled: boolean;
    fCaretPos: TPoint;
    FWordWrap: boolean;
    MultiCaret: TSynPluginMultiCaret;
    SyncEdit: TSynPluginSyncroEdit;
    fOldDiskEncoding: string;
    FDiskEncoding: string;
    fDiskLineEndingType: TSynLinesFileLineEndType;
    fOldDiskLineEndingType: TSynLinesFileLineEndType;
    FilePos: int64;
    IncompleteLine: boolean;
    WordWrapper: TLazSynEditLineWrapPlugin;
    procedure CreateDefaultGutterParts;
    procedure PartialReload;
    procedure GetDialogPosition(AWidth, AHeight: integer; out _Left, _Top: integer);
    function GetDiskEncoding: string;
    function GetLineEndingType: TSynLinesFileLineEndType;
    function GuessLineEndType(AString: string): TSynLinesFileLineEndType;
    procedure OnReplace(Sender: TObject; const ASearch, AReplace: string; Line, Column: integer; var _Action: TSynReplaceAction);
    procedure QuickSort(L, R: integer; CompareFn: TCompareString);
    procedure SetDiskEncoding(AValue: string);
    procedure SetFileName(AValue: TFileName);
    procedure SetLineEndingType(AValue: TSynLinesFileLineEndType);
    procedure SetOnSearcReplace(AValue: TOnSearchReplaceEvent);
    procedure SetText(NewText: string);
    procedure SetUntitled(AValue: boolean);
    procedure SetWordWrap(AValue: boolean);
  protected
    procedure SetHighlighter(const Value: TLazEditCustomHighlighter); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    property Sheet: TEditorTabSheet read FSheet;
    property OnSearchReplace: TOnSearchReplaceEvent read FOnSearchReplace write SetOnSearcReplace;
    function FindAll(const SearchText: string; SearchOptions: TMySynSearchOptions): TFindAllResults;
    //-- Helper functions//
    procedure SetLineText(Index: integer; NewText: string);
    // -- File handling//
    property FileName: TFileName read FFileName write SetFileName;
    property Untitled: boolean read FUntitled write SetUntitled;
    property DiskEncoding: string read GetDiskEncoding write SetDiskEncoding;
    property LineEndingType: TSynLinesFileLineEndType read GetLineEndingType write SetLineEndingType;
    property WordWrap: boolean read FWordWrap write SetWordWrap;
    property Monitoring: boolean read fMonitoring;
    procedure LoadFromFile(AFileName: TFileName);
    procedure Sort(Ascending: boolean = True);
    procedure CustomSort(f: TCompareString);
    procedure TextOperation(Operation: TTextOperation; const Level: TTextOperationLevel = DefaultOperationLevel); overload;
    procedure TextOperation(Operation: TTextOperationMethod; const Level: TTextOperationLevel = DefaultOperationLevel); overload;
    procedure PushPos;
    procedure PopPos;
    function Save: boolean;
    function SaveAs(AFileName: TFileName): boolean;
    function StartMonitoring: boolean;
    procedure StopMonitoring;
    property KeyStrokes;
  end;

  { TEditorTabSheet }

  TEditorTabSheet = class(TTabSheet)
  private
    FEditor: TEditor;
  protected
    procedure DoShow; override;

  public
    property Editor: TEditor read FEditor;
    //--//
  end;

  { TEditorFactory }

  TEditorFactory = class(TPageControl)
  private
    FOnBeforeClose: TOnBeforeClose;
    FOnNewEditor: TOnEditorEvent;
    FonStatusChange: TStatusChangeEvent;
    fUntitledCounter: integer;
    FWatcher: TFileWatcher;
    FInFileChange: boolean;
    function GetCurrentEditor: TEditor;
    procedure LoadProject(FileName: TFileName);
    procedure PlaceBookmark(Sender: TObject; var Mark: TSynEditMark);
    procedure SaveProject(FileName: TFileNAme);
    procedure SetOnBeforeClose(AValue: TOnBeforeClose);
    procedure SetOnNewEditor(AValue: TOnEditorEvent);
    procedure ShowHintEvent(Sender: TObject; HintInfo: PHintInfo);
    function CreateEmptyFile(AFileName: TFileName): boolean;
    procedure OnFileChange(Sender: TObject; FileName: TFileName; Data: Pointer; State: TFWStateChange);
  protected
    procedure DoChange; override;
    procedure DragOver(Source: TObject; X, Y: integer; State: TDragState;
      var Accept: boolean); override;

  public
    property CurrentEditor: TEditor read GetCurrentEditor;
    property OnStatusChange: TStatusChangeEvent read FonStatusChange write FOnStatusChange;
    property OnBeforeClose: TOnBeforeClose read FOnBeforeClose write SetOnBeforeClose;
    property OnNewEditor: TOnEditorEvent read FOnNewEditor write SetOnNewEditor;
    //--//
    procedure DoCloseTabClicked(APage: TCustomPage); override;
    procedure DragDrop(Source: TObject; X, Y: integer); override;
    function AddEditor(FileName: TFilename = ''): TEditor;
    function CloseEditor(Editor: TEditor; Force: boolean = False): boolean;
    function CloseAll(KeepCurrent: boolean = False): boolean;
    function CloseAfter: boolean;
    function CloseBefore: boolean;
    function SaveAll: boolean;
    procedure SaveSession;
    procedure RestoreSession;
    procedure DoCheckFileChanges;
    procedure ReloadHighLighters;
    procedure ChangeOptions(Option: TSynEditorOption; Add: boolean);
    //{$IF LCL_FULLVERSION>=2000400}
    //function TabRect(AIndex: Integer): TRect; reintroduce;
    //{$ENDIF}
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: integer); override;
    procedure StartMonitoring(Editor: TEditor);
    procedure StopMonitoring(Editor: TEditor);
    function FindIndexByFile(const FileName: TFileName): integer;
    {$IFDEF NEEDCLOSEBTN}
    procedure PaintWindow(DC: HDC); override;
    {$ENDIF}
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
  end;

implementation
  uses umain;

{ TEditorTabSheet }

procedure TEditorTabSheet.DoShow;
begin
  inherited DoShow;

end;

{ TEditor }

procedure TEditor.SetFileName(AValue: TFileName);
begin
  if FFileName = AValue then
    Exit;

  FFileName := AValue;
  if FFileName <> EmptyStr then
  begin
    FUntitled      := False;
    Highlighter    := ConfigObj.getHighLighter(ExtractFileExt(fFileName));
    FSheet.Caption := ExtractFileName(fFileName)
    {$IFDEF NEEDCLOSEBTN}
      // reserve spaces for emulated close button
      + Space(6)
    {$ENDIF}
    ;
  end
  else
    FUntitled := True;

end;

procedure TEditor.SetLineEndingType(AValue: TSynLinesFileLineEndType);
begin
  fDiskLineEndingType := AValue;
  Modified := True;
end;

procedure TEditor.SetOnSearcReplace(AValue: TOnSearchReplaceEvent);
begin
  if FOnSearchReplace = AValue then Exit;
  FOnSearchReplace := AValue;
end;

procedure TEditor.SetUntitled(AValue: boolean);
begin
  if FUntitled = AValue then
    Exit;

  FUntitled := AValue;
  if FUntitled then
    FFileName := EmptyStr;
end;

procedure TEditor.PartialReload;
var
  fStream: TFileStream;
  wSize, BytesToRead: int64;
  RawBuf: rawbytestring;
  Utf8Buf, LineBuffer: string;
  b: boolean;
  i, j, Len: integer;

  procedure CommitLine(const ALine: string; Completed: boolean);
  begin
    if IncompleteLine and (Lines.Count > 0) then
      Lines[Lines.Count - 1] := Lines[Lines.Count - 1] + ALine
    else
      Lines.Add(ALine);
    IncompleteLine := not Completed;
  end;

begin
  fStream := nil;
  try
    fStream := TFileStream.Create(FFileName, fmOpenRead, fmShareDenyNone);
  except
    on EFOpenError do
      Exit;
  end;
  try
    wSize := fStream.Size;
    if wSize < FilePos then
    begin
      // File was truncated or rewritten; reload cleanly instead of duplicating content.
      FreeAndNil(fStream);
      LoadFromFile(FFileName);
      ScrollBy(0, MaxInt);
      Exit;
    end;

    BytesToRead := wSize - FilePos;
    if (FDiskEncoding = EncodingUCS2LE) or (FDiskEncoding = EncodingUCS2BE) then
      BytesToRead := BytesToRead - (BytesToRead mod 2);
    if BytesToRead <= 0 then
      Exit;

    fStream.Seek(FilePos, fsFromBeginning);
    SetLength(RawBuf, BytesToRead);
    BytesToRead := fStream.Read(RawBuf[1], BytesToRead);
    if BytesToRead <= 0 then
      Exit;
    SetLength(RawBuf, BytesToRead);
    FilePos := fStream.Position;
  finally
    if Assigned(fStream) then
      fStream.Free;
  end;

  Utf8Buf := ConvertEncodingToUTF8(RawBuf, FDiskEncoding, b);
  Len := Length(Utf8Buf);
  if Len = 0 then
    Exit;

  BeginUpdate(False);
  try
    j := 1;
    i := 1;
    while i <= Len do
    begin
      if (Utf8Buf[i] = #13) or (Utf8Buf[i] = #10) then
      begin
        LineBuffer := Copy(Utf8Buf, j, i - j);
        CommitLine(LineBuffer, True);
        if (Utf8Buf[i] = #13) and (i < Len) and (Utf8Buf[i + 1] = #10) then
          Inc(i);
        Inc(i);
        j := i;
      end
      else
        Inc(i);
    end;
    if j <= Len then
    begin
      LineBuffer := Copy(Utf8Buf, j, Len - j + 1);
      CommitLine(LineBuffer, False);
    end;
    SetCaretY(MaxInt);
  finally
    EndUpdate;
  end;
end;


procedure TEditor.SetWordWrap(AValue: boolean);
begin
  if FWordWrap = AValue then Exit;
  FWordWrap := AValue;
  if FWordWrap then
    WordWrapper := TLazSynEditLineWrapPlugin.Create(self)
  else
    WordWrapper.Free;
end;

procedure TEditor.SetHighlighter(const Value: TLazEditCustomHighlighter);
begin
  inherited SetHighlighter(Value);
  DoOnStatusChange([]);
end;

constructor TEditor.Create(AOwner: TComponent);
var
  bm: TBitmap;

  procedure DeleteKeyStroke(keys: TSynEditKeyStrokes; Code: word; SS: TShiftState);
  var
    id: integer;
  begin
    id := keys.FindKeycode(code, ss);
    if id <> -1 then
      keys.Delete(id);
  end;

begin

  inherited Create(AOwner);
  TabWidth     := NUMBEROFSPACEFORTAB;
  Options      := Options + [eoAltSetsColumnMode];
  MouseOptions := MouseOptions + [emCtrlWheelZoom, emRightMouseMovesCursor];

  DeleteKeyStroke(Keystrokes, Ord('N'), [ssCtrl]);

  CreateDefaultGutterParts;

  multicaret := TSynPluginMultiCaret.Create(self);
  DeleteKeyStroke(MultiCaret.KeyStrokes, Ord('N'), [ssCtrl]);

  multicaret.EnableWithColumnSelection := True;
  multicaret.DefaultMode := mcmMoveAllCarets;
  multicaret.DefaultColumnSelectMode := mcmCancelOnCaretMove;

  bm := TBitmap.Create;
  fMain.ImgList.GetBitmap(53, bm);
  SyncEdit := TSynPluginSyncroEdit.Create(self);
  SyncEdit.Editor := self;
  SyncEdit.GutterGlyph.Assign(bm);

  //  SyncEdit.CaseSensitive := False;
  Gutter.Visible := ConfigObj.ShowRowNumber;
  WordWrap := ConfigObj.WrapLines;

  OnReplaceText := @OnReplace;
  fMonitoring   := False;
  bm.Free;
end;

destructor TEditor.Destroy;
begin
  MultiCaret.Free;
  SyncEdit.Free;
  inherited Destroy;
end;


procedure TEditor.SetLineText(Index: integer; NewText: string);
begin
  TextBetweenPoints[Point(1, Index + 1), PhysicalToLogicalPos(Point(Length(Lines[Index]) + 1, Index + 1))] := NewText;
end;

procedure TEditor.SetText(NewText: string);
begin
  TextBetweenPoints[Point(1, 1), PhysicalToLogicalPos(Point(Length(Lines[Lines.Count - 1]) + 1, Lines.Count))] := NewText;
end;

function TEditor.GuessLineEndType(AString: string): TSynLinesFileLineEndType;
var
  i: integer;
begin
  Result := sfleSystem;
  i      := 1;
  while i <= length(AString) do
  begin
    if AString[i] in [#10, #13] then
    begin
      if AString[i] = #10 then Result := sfleLf
      else if (i < length(AString)) and (AString[i + 1] = #10) then Result := sfleCrLf
      else
        Result := sfleCr;
      break;
    end;
    Inc(i);
  end;
end;

procedure TEditor.LoadFromFile(AFileName: TFileName);
var
  fStream: TFileStream;
  s: rawbytestring = '';
  b: boolean;
  Error: integer;
begin
  SetFileName(AFileName);
  fStream := nil;
  try
    fStream := TFileStream.Create(FFileName, fmOpenRead, fmShareDenyNone);

    FilePos := fStream.Size;
    if FilePos > 20 * 1024 * 1024 then
      Highlighter := nil;

    SetLength(s, FilePos);
    if FilePos > 0 then
      fStream.Read(s[1], FilePos);
    FDiskEncoding := NormalizeEncoding(GuessEncoding(s));

    S := ConvertEncodingToUTF8(s, FDiskEncoding, b);

    fDiskLineEndingType := GuessLineEndType(S);
    if fDiskLineEndingType = sfleSystem then
      fDiskLineEndingType := GuessLineEndType(LineEnding);
    Lines.Text := S;
    IncompleteLine := (Length(S) > 0) and not (S[Length(S)] in [#10, #13]);

    fOldDiskEncoding := FDiskEncoding;
    fOldDiskLineEndingType := fDiskLineEndingType;


  except
    on e: EFOpenError do
    begin
      Error := GetLastOSError;
      MessageDlg(RSError, Format(RSCannotOpen, [fFileName, Error, SysErrorMessage(Error)]), mtError, [mbRetry, mbCancel, mbIgnore], 0);
    end
    else
      raise;

  end;
  DoOnStatusChange([]);

  if Assigned(fStream) then
    fStream.Free;

end;

procedure TEditor.Sort(Ascending: boolean);
var
  Cmp: TSimpleComparer;
begin
  cmp := TSimpleComparer.Create;
  try
    Cmp.Ascending := Ascending;
    QuickSort(0, Lines.Count - 1, @(Cmp.Compare));
  finally
    cmp.Free
  end;
end;

procedure TEditor.CustomSort(f: TCompareString);
begin
  QuickSort(0, Lines.Count - 1, f);
end;

function TEditor.Save: boolean;
begin
  Result := SaveAs(FFileName);
  TEditorFactory(Sheet.Owner).FWatcher.Update(FFileName);
end;

function TEditor.SaveAs(AFileName: TFileName): boolean;
var
  Retry: boolean;
  s: rawbytestring = '';
  fStream: TFileStream;
  b, WasMonitoring: boolean;
  Error: integer;
begin
  WasMonitoring := fMonitoring;
  repeat
    Retry := False;
  try
    if FFileName <> EmptyStr then
      TEditorFactory(Sheet.Owner).FWatcher.RemoveFile(FFileName);
    SetFileName(AFileName);
    s := Lines.Text;

    if fDiskLineEndingType <> GuessLineEndType(LineEnding) then
      s := ChangeLineEndings(s, LineEndings[fDiskLineEndingType]);

    if FDiskEncoding <> EncodingUTF8 then
      s := ConvertEncodingFromUTF8(S, FDiskEncoding, b);

    fStream := TFileStream.Create(FFileName, fmOpenWrite + fmCreate, fmShareExclusive);
    try
      if FDiskEncoding = EncodingUCS2LE then
        fStream.Write(UTF16LEBOM,2)
      else
        if FDiskEncoding = EncodingUCS2BE then
          fStream.Write(UTF16BEBOM,2);

      fStream.Write(S[1], Length(s));
    finally
      FreeAndNil(fStream);
    end;
    if WasMonitoring then
      TEditorFactory(Sheet.Owner).FWatcher.AddFile(FFileName, fwsRealTime, Self)
    else
      TEditorFactory(Sheet.Owner).FWatcher.AddFile(FFileName, fwsOnDemand, Self);
    Result    := True;
    FUntitled := False;
    Modified  := False;
  except
    Result := False;
  end;

    if not Result then
    begin
      Error := GetLastOSError;
      case MessageDlg(RSError, Format(RSCannotSave, [fFileName, Error, SysErrorMessage(Error)]), mtError, [mbRetry, mbCancel, mbIgnore], 0) of
        mrAbort: Result  := False;
        mrIgnore: Result := True;
        mrRetry: Retry   := True;
      end;
    end;
  until not Retry;

end;

function TEditor.StartMonitoring: boolean;
begin
  Result := False;
  if Modified then
    case MessageDlg(RSMonitoring, Format(RSAskSave, [fFileName]), mtConfirmation, mbYesNoCancel, 0) of
      mrCancel:
        Exit;
      mrYes:
        if not Save then
          Exit;
      mrNo: ;
    end;

  FMonitoring := True;
  LoadFromFile(FileName);
  ReadOnly := True;
  Modified := False;
  ScrollBy(0, MaxInt);
  Result := True;
end;

procedure TEditor.StopMonitoring;
begin
  fMonitoring := False;
  ReadOnly    := False;
  IncompleteLine := False;

end;

function TEditorFactory.CreateEmptyFile(AFileName: TFileName): boolean;
var
  fs: TFileStream;
  Retry: boolean;
begin
  repeat
    Retry := False;
  try
    fs := TFileStream.Create(AFileName, fmCreate);
    fs.Free;
    Result := True;
  except
    Result := False;
  end;

    if not Result then
      case MessageDlg(RSError, Format(RSCannotCreate, [AFileName]), mtError, [mbRetry, mbAbort], 0) of
        mrAbort: Result := False;
        mrRetry: Retry  := True;
      end;
  until not Retry;

end;

procedure TEditorFactory.OnFileChange(Sender: TObject; FileName: TFileName; Data: Pointer; State: TFWStateChange);
var
  ed: TEditor;
  dlgText: string;
  EffectiveState: TFWStateChange;
begin
  ed := TEditor(Data);
  if not Assigned(ed) then
    Exit;

  EffectiveState := State;
  if EffectiveState = fwscRenamed then
  begin
    if FileExists(FileName) then
      EffectiveState := fwscModified
    else
      EffectiveState := fwscDeleted;
  end;

  if (EffectiveState = fwscModified) and ed.Monitoring then
  begin
    ed.PartialReload;
    FWatcher.Update(FileName);
    Exit;
  end;

  if FInFileChange then
    Exit;
  FInFileChange := True;
  try
    case EffectiveState of
      fwscModified:
      begin
        if ed.Modified then
          dlgText := RSReloadModified
        else
          dlgText := RSReloadsimple;

        if MessageDlg(RSReload, Format(dlgText, [FileName]), mtConfirmation, [mbYes, mbNo], 0) = mrYes then
        begin
          ed.PushPos;
          ed.LoadFromFile(FileName);
          ed.Modified := False;
          ed.PopPos;
        end
        else
          ed.Modified := True;
      end;
      fwscDeleted:
      begin
        if ed.Monitoring then
          StopMonitoring(ed);

        if MessageDlg(RSReload, Format(RSKeepDeleted, [FileName]), mtConfirmation, [mbYes, mbNo], 0) = mrYes then
          ed.Modified := True
        else
        begin
          CloseEditor(ed, True);
          Exit;
        end;
      end;
    end;
    FWatcher.Update(FileName);
  finally
    FInFileChange := False;
  end;
end;

procedure TEditor.CreateDefaultGutterParts;
var
  SpecialAttr: TFontAttributes;
  DefaultAttr: TFontAttributes;
  j: integer;
begin
  DefaultAttr  := ConfigObj.ReadFontAttributes('Schema/Default/Gutter/', FontAttributes());
  SpecialAttr  := ConfigObj.ReadFontAttributes('Schema/Default/LineNumber/', FontAttributes());
  Gutter.Color := DefaultAttr.Background;

  for j := 0 to Gutter.Parts.Count - 1 do
  begin
    if gutter.Parts[j] is TSynGutterMarks then
    begin
      gutter.Parts[j].MarkupInfo.BeginUpdate;
      gutter.Parts[j].MarkupInfo.Background := DefaultAttr.Background;
      gutter.Parts[j].MarkupInfo.Foreground := DefaultAttr.Foreground;
      gutter.Parts[j].MarkupInfo.Style      := DefaultAttr.Styles;
      gutter.Parts[j].MarkupInfo.EndUpdate;
    end;

    if (gutter.Parts[j] is TSynGutterLineNumber) or
      (gutter.Parts[j] is TSynGutterSeparator) then
    begin
      gutter.Parts[j].MarkupInfo.BeginUpdate;
      gutter.Parts[j].MarkupInfo.Background := SpecialAttr.Background;
      gutter.Parts[j].MarkupInfo.Foreground := SpecialAttr.Foreground;
      gutter.Parts[j].MarkupInfo.Style      := SpecialAttr.Styles;
      gutter.Parts[j].MarkupInfo.EndUpdate;
    end;
  end;

end;

function TEditor.GetDiskEncoding: string;
begin
  //if FDiskEncoding = EncodingUCS2LE then
  //  Result := 'UTF16LE'
  //else
  //if FDiskEncoding = EncodingUCS2BE then
  //  Result := 'UTF16BE'
  //else
  Result := FDiskEncoding;

end;

function TEditor.GetLineEndingType: TSynLinesFileLineEndType;
begin
  Result := fDiskLineEndingType;
end;

procedure TEditor.QuickSort(L, R: integer; CompareFn: TCompareString);
var
  Pivot, vL, vR: integer;
begin
  if R - L <= 1 then
  begin // a little bit of time saver
    if L < R then
      if CompareFn(Lines[L], Lines[R]) > 0 then
        Lines.Exchange(L, R);
    Exit;
  end;

  vL := L;
  vR := R;

  Pivot := L + Random(R - L); // they say random is best

  while vL < vR do
  begin
    while (vL < Pivot) and (CompareFn(Lines[vL], Lines[Pivot]) <= 0) do
      Inc(vL);

    while (vR > Pivot) and (CompareFn(Lines[vR], Lines[Pivot]) > 0) do
      Dec(vR);

    Lines.Exchange(vL, vR);

    if Pivot = vL then // swap pivot if we just hit it from one side
      Pivot := vR
    else if Pivot = vR then
      Pivot := vL;
  end;

  if Pivot - 1 >= L then
    QuickSort(L, Pivot - 1, CompareFn);
  if Pivot + 1 <= R then
    QuickSort(Pivot + 1, R, CompareFn);
end;

procedure TEditor.SetDiskEncoding(AValue: string);
begin
  if FDiskEncoding = AValue then Exit;
  FDiskEncoding := AValue;
  DoOnStatusChange([]);
end;

procedure TEditor.TextOperation(Operation: TTextOperation; const Level: TTextOperationLevel = DefaultOperationLevel);
var
  i: integer;
  tmpst: TStringList;
begin

  if (tomSelection in Level) and SelAvail then
  begin
    tmpst      := TStringList.Create;
    tmpst.Text := SelText;
    for i := 0 to tmpst.Count - 1 do
      tmpst[i] := Operation(tmpst[i]);
    SelText    := copy(tmpst.Text, 1, Length(tmpst.Text) - Length(LineEnding));
  end
  else
  if (tomLines in Level) then
  begin
    BeginUpdate(True);
    try
      for i := 0 to Lines.Count - 1 do
        SetLineText(i, Operation(Lines[i]));

    finally
      EndUpdate;
    end;
  end
  else
  begin
    BeginUpdate(True);
    try
      //   for i := 0 to Lines.Count - 1 do
      begin
        SetText(Operation(Text));
      end;
    finally
      EndUpdate;
    end;
  end;
end;

procedure TEditor.TextOperation(Operation: TTextOperationMethod; const Level: TTextOperationLevel);
var
  i: integer;
  tmpText: String;
begin

  if (tomSelection in Level) and SelAvail then
  begin
    tmpText := Operation(SelText);
    SelText    := tmpText;
  end
  else
  begin
    BeginUpdate(True);
    try
      begin
        SetText(Operation(Text));
      end;
    finally
      EndUpdate;
    end;
  end;
end;

procedure TEditor.PushPos;
begin
  fCaretPos := CaretXY;
end;

procedure TEditor.PopPos;
begin
  CaretXY := fCaretPos;
end;

procedure TEditor.GetDialogPosition(AWidth, AHeight: integer;
  out _Left, _Top: integer);
var
  P: TPoint;
  ABounds: TRect;
begin
  P     := ClientToScreen(Point(CaretXPix, CaretYPix));
  ABounds := Screen.MonitorFromPoint(P).WorkareaRect;
  _Left := ClientOrigin.X + (AWidth - AWidth) div 2;
  _Top  := P.Y - AHeight - 3 * LineHeight;
  if _Top < ABounds.Top + 10 then
    _Top := P.Y + 2 * LineHeight;
  if _Top + AHeight > ABounds.Bottom then
    _Top := (ABounds.Bottom + ABounds.Top - AHeight) div 2;
  if _Top < ABounds.Top then _Top := ABounds.Top;
end;

function TEditor.FindAll(const SearchText: string; SearchOptions: TMySynSearchOptions): TFindAllResults;
var
  SearchEngine: TSynEditSearch;
  FoundStart: TPoint;
  FoundEnd: TPoint;
  StartPos, EndPos: TPoint;
  FoundItem: TFindResult;
  CurrLine: integer;
begin
  Result := TFindAllResults.Create(True);
  Result.SearchTerm := SearchText;
  Result.LinesCount := Lines.Count;
  Result.FileName := FileName;

  if (SearchText = '') or (Lines.Count = 0) then
    Exit;
  StartPos := Point(1, 1);
  EndPos   := Point(Length(Lines[Lines.Count - 1]), Lines.Count);
  CurrLine := -1;
  SearchEngine := TSynEditSearch.Create;
  try
    // Set search options
    SearchEngine.Sensitive := ssoMatchCase in SearchOptions;
    SearchEngine.Whole     := ssoWholeWord in SearchOptions;
    SearchEngine.Pattern   := SearchText;
    SearchEngine.RegularExpressions := ssoRegExpr in SearchOptions;
    SearchEngine.RegExprMultiLine := ssoRegExprMultiLine in SearchOptions;

    while SearchEngine.FindNextOne(Lines, StartPos, EndPos, FoundStart, FoundEnd) do
    begin
      if CurrLine <> FoundStart.Y then
      begin
        FoundItem := TFindResult.Create;
        Result.Add(FoundItem);
        FoundItem.Text := Lines[FoundStart.Y - 1];
        FoundItem.Line := FoundStart.Y;
        CurrLine := FoundStart.Y;
      end;
      FoundItem.AddMatch(FoundStart.X, FoundEnd.X - FoundStart.X);
      StartPos := FoundEnd;
    end;

  finally
    SearchEngine.Free;
  end;

end;

procedure TEditor.OnReplace(Sender: TObject; const ASearch, AReplace:
  string; Line, Column: integer; var _Action: TSynReplaceAction);

  function Shorten(const s: string): string;
  const
    MAX_LEN = 300;
  begin
    Result := s;
    if Length(Result) > MAX_LEN then
      Result := LeftStr(Result, MAX_LEN) + '...';
  end;

var
  a, x, y: integer;
  AText: ansistring;
begin

  AText := Format(lisUEReplaceThisOccurrenceOfWith, [Shorten(ASearch), LineEnding, Shorten(AReplace)]);

  GetDialogPosition(300, 150, X, Y);
  a := MessageDlgPos(AText, mtConfirmation,
    [mbYes, mbYesToAll, mbNo, mbCancel], 0, X, Y);

  case a of
    mrYes: _Action := raReplace;
    mrNo: _Action  := raSkip;
    mrAll, mrYesToAll: _Action := raReplaceAll;
    else
      _Action := raCancel;
  end;
end;


{ TEditorFactory }

function TEditorFactory.GetCurrentEditor: TEditor;
begin
  Result := nil;
  if (PageCount > 0) and (ActivePageIndex >= 0) then
    Result := TEditorTabSheet(ActivePage).Editor;

end;

procedure TEditorFactory.SetOnBeforeClose(AValue: TOnBeforeClose);
begin
  if FOnBeforeClose = AValue then
    Exit;
  FOnBeforeClose := AValue;
end;

procedure TEditorFactory.SetOnNewEditor(AValue: TOnEditorEvent);
begin
  if FOnNewEditor = AValue then
    Exit;
  FOnNewEditor := AValue;
end;

procedure TEditorFactory.DoChange;
begin
  inherited DoChange;
  //  Hint := TEditorTabSheet(ActivePage).Editor.FileName;
  if Assigned(OnStatusChange) then
    OnStatusChange(GetCurrentEditor, [scCaretX, scCaretY, scModified, scInsertMode]);

  TEditorTabSheet(ActivePage).Editor.SetFocus;
end;

procedure TEditorFactory.DragDrop(Source: TObject; X, Y: integer);
var
  r: TRect;
  i: integer;
begin
  inherited DragDrop(Source, X, Y);
  if (Source is TPageControl) then
    for i := 0 to PageCount - 1 do
    begin
      r := TabRect(i);
      if r.Contains(Point(X, Y)) then
      begin
        if ActivePage.PageIndex <> i then
          ActivePage.PageIndex := i;
        Exit;
      end;
    end;
end;

procedure TEditorFactory.DragOver(Source: TObject; X, Y: integer; State: TDragState; var Accept: boolean);
begin
  inherited DragOver(Source, X, Y, State, Accept);
  if (Source is TPageControl) then Accept := True;
end;

procedure TEditorFactory.DoCloseTabClicked(APage: TCustomPage);
begin
  inherited DoCloseTabClicked(APage);
  if Assigned(APage) and (APage is TEditorTabSheet) then
    CloseEditor(TEditorTabSheet(APage).FEditor);
end;

procedure TEditorFactory.PlaceBookmark(Sender: TObject; var Mark: TSynEditMark);
begin
  Mark.ImageIndex := Mark.BookmarkNumber +43;
end;


function TEditorFactory.AddEditor(FileName: TFilename = ''): TEditor;
var
  Sheet: TEditorTabSheet;
  i: integer;
  DefaultAttr: TFontAttributes;
begin
  Result := nil;
  if FileName <> EmptyStr then
  begin
    // do not reopen same file
    for i := 0 to PageCount - 1 do
    begin
      Sheet := TEditorTabSheet(Pages[i]);
      if SameFileName(Sheet.Editor.FileName, FileName) then
      begin
        ActivePageIndex := i;
        exit;
      end;
    end;

    if (FileName <> EmptyStr) and not FileExists(FileName) then
      case MessageDlg('', format(RSAskFileCreation, [FileName]), mtConfirmation, [mbYes, mbNo], 0) of
        mrNo: Exit;
        mrYes: if not CreateEmptyFile(FileName) then
            Exit;
      end;

    // try to reuse an empty sheet
    for i := 0 to PageCount - 1 do
    begin
      Sheet := TEditorTabSheet(Pages[i]);
      if (Sheet.Editor.Untitled) and not Sheet.Editor.Modified then
      begin
        Sheet.Editor.LoadFromfile(FileName);
        FWatcher.AddFile(FileName, fwsOnDemand, Sheet.Editor);
        ActivePageIndex := i;
        Result := Sheet.Editor;
        exit;
      end;
    end;

  end;

  Sheet := TEditorTabSheet.Create(Self);
  Sheet.DoubleBuffered := DoubleBuffered;
  Sheet.PageControl := Self;

  Result := TEditor.Create(Sheet);
  Result.DoubleBuffered := DoubleBuffered;

  Result.Font.Assign(ConfigObj.Font);
  DefaultAttr := ConfigObj.ReadFontAttributes('Schema/Default/Text/', FontAttributes());

  Result.FSheet := Sheet;

  Result.Align  := alClient;
  Sheet.FEditor := Result;

  Result.Font.Color := DefaultAttr.Foreground;
  Result.Font.Style := DefaultAttr.Styles;

  Result.Color := DefaultAttr.Background;

  Result.Options := Result.Options + [eoHideRightMargin];
  Result.BookMarkOptions.BookmarkImages := fmain.ImgList;
  Result.OnPlaceBookmark := @PlaceBookmark;

  Result.OnStatusChange := OnStatusChange;
  if Assigned(OnStatusChange) then
    OnStatusChange(Result, [scCaretX, scCaretY, scModified, scInsertMode]);

  Result.Parent := Sheet;
  if FileName = EmptyStr then
  begin
    Sheet.Caption    := Format(RSNewFile, [fUntitledCounter])
      {$IFDEF NEEDCLOSEBTN}
      // reserve spaces for emulated close button
      + Space(6)
    {$ENDIF}
    ;
    Result.FUntitled := True;
    Inc(fUntitledCounter);
    Text := EmptyStr;
  end
  else
  begin
    Result.LoadFromfile(FileName);
    FWatcher.AddFile(FileName, fwsOnDemand, Result);
  end;

  ActivePage := Sheet;

  if Assigned(FOnNewEditor) then
    FOnNewEditor(Result);

end;

function TEditorFactory.CloseEditor(Editor: TEditor; Force: boolean = False): boolean;
var
  Sheet: TEditorTabSheet;
  Cancel: boolean;
begin
  Result := True;
  // if last tab in unused
  if (PageCount = 1) and Editor.Untitled and not Editor.Modified and not ConfigObj.AppSettings.CloseWithLastTab then
    exit;

  Cancel := False;
  if Assigned(FOnBeforeClose) and not Force then
    FOnBeforeClose(Editor, Cancel);

  if (not Cancel) or Force then
  begin
    Sheet := Editor.FSheet;
    Editor.PopupMenu := nil;
    FWatcher.RemoveFile(Editor.FileName);
    Application.ReleaseComponent(Editor);
    Application.ReleaseComponent(Sheet);
    Application.ProcessMessages;
    if (PageCount = 0) and not ConfigObj.AppSettings.CloseWithLastTab then
      AddEditor();
  end
  else
    Result := False;

end;

function TEditorFactory.CloseAll(KeepCurrent: boolean = False): boolean;
var
  i: integer;
begin
  Result := True;
  for i := PageCount - 1 downto 0 do
  begin
    if KeepCurrent and (I = ActivePageIndex) then
      continue;

    if not CloseEditor(TEditorTabSheet(Pages[i]).Editor) then
    begin
      Result := False;
      break;
    end;

  end;
end;

function TEditorFactory.CloseBefore: boolean;
var
  i: integer;
begin
  Result := True;
  for i := ActivePageIndex - 1 downto 0 do
    if not CloseEditor(TEditorTabSheet(Pages[i]).Editor) then
    begin
      Result := False;
      break;
    end;
end;

function TEditorFactory.CloseAfter: boolean;
var
  i: integer;
begin
  Result := True;
  for i := PageCount - 1 downto ActivePageIndex + 1 do
    if not CloseEditor(TEditorTabSheet(Pages[i]).Editor) then
    begin
      Result := False;
      break;
    end;
end;

function TEditorFactory.SaveAll: boolean;
var
  i: integer;
begin
  Result := True;
  for i := PageCount - 1 downto 0 do
    if not TEditorTabSheet(Pages[i]).Editor.Save then
    begin
      Result := False;
      break;
    end;

end;

procedure TEditorFactory.SaveSession;
begin
  SaveProject(ConfigObj.ConfigDir + 'session.sav');
end;

procedure TEditorFactory.SaveProject(FileName:TFileNAme);
var
  Node, Files, Data: TJsonNode;
  i: integer;
  Editor: TEditor;
begin
  Node    := TJsonNode.Create;
  Files   := Node.Add('Files', nkArray);
  for i := 0 to PageCount - 1 do
  begin
    Editor := TEditorTabSheet(Pages[i]).Editor;
    Data   := Files.Add('Data');
    Data.Add('File', Editor.FileName);
    Data.Add('Row', Editor.CaretY);
    Data.Add('Col', Editor.CaretX);
  end;
  Node.SaveToFile(FileName, True);
  Node.Free;

end;

procedure TEditorFactory.LoadProject(FileName:TFileName);
var
  Node, Files, Data: TJsonNode;
  i, X, Y: integer;
  Editor: TEditor;
begin
  Node   := TJsonNode.Create;
  try
    try
      Node.LoadFromFile(FileName);
      Files := Node.Child('Files');
      for i := 0 to Files.Count - 1 do
      begin
        Data   := Files.Child(i);
        Editor := AddEditor(Data.Child('File').AsString);
        X      := Data.Child('Col').AsInteger;
        Y      := Data.Child('Row').AsInteger;
        Editor.CaretXY := Point(X, Y);
      end;

    except
      ShowMessage('Error loading project ');
    end;

  finally
    Node.Free;
  end;

end;

procedure TEditorFactory.RestoreSession;
var
  InName: string;
  Node, Files, Data: TJsonNode;
  i, X, Y: integer;
  Editor: TEditor;
begin
  InName := ConfigObj.ConfigDir + 'session.sav';
  if FileExists(InName) then
    LoadProject(InName);
end;

procedure TEditorFactory.DoCheckFileChanges;
begin
  FWatcher.CheckFiles;
end;

procedure TEditorFactory.ChangeOptions(Option: TSynEditorOption; Add: boolean);
var
  i: integer;
  ed: TEditor;
begin
  for i := PageCount - 1 downto 0 do
  begin
    ed := TEditorTabSheet(Pages[i]).Editor;
    if Add then
      ed.Options := ed.Options + [Option]
    else
      ed.Options := ed.Options - [Option];
  end;
end;

procedure TEditorFactory.ReloadHighLighters;
var
  i, j: integer;
  fhg: TLazEditCustomHighlighter;
  DefaultAttr: TFontAttributes;
  DefaultAttrGutter: TFontAttributes;
  SpecialAttrGutter: TFontAttributes;
  ed: TEditor;
begin
  DefaultAttr := ConfigObj.ReadFontAttributes('Schema/Default/Text/', FontAttributes());
  DefaultAttrGutter := ConfigObj.ReadFontAttributes('Schema/Default/Gutter/', FontAttributes());
  SpecialAttrGutter := ConfigObj.ReadFontAttributes('Schema/Default/LineNumber/', FontAttributes());

  for i := PageCount - 1 downto 0 do
  begin
    ed := TEditorTabSheet(Pages[i]).Editor;
    ed.Font.Color := DefaultAttr.Foreground;
    ed.Font.Style := DefaultAttr.Styles;
    ed.Color := DefaultAttr.Background;
    ed.Gutter.Color := DefaultAttrGutter.Background;

    if assigned(Ed.Highlighter) then
    begin
      fhg := ed.Highlighter;
      ed.Highlighter := nil;
      ed.Highlighter := fhg;
    end;

    for j := 0 to ed.Gutter.Parts.Count - 1 do
    begin
      if ed.gutter.Parts[j] is TSynGutterMarks then
      begin
        ed.gutter.Parts[j].MarkupInfo.BeginUpdate;
        ed.gutter.Parts[j].MarkupInfo.Background := DefaultAttrGutter.Background;
        ed.gutter.Parts[j].MarkupInfo.Foreground := DefaultAttrGutter.Foreground;
        ed.gutter.Parts[j].MarkupInfo.Style      := DefaultAttrGutter.Styles;
        ed.gutter.Parts[j].MarkupInfo.EndUpdate;
      end;

      if (ed.gutter.Parts[j] is TSynGutterLineNumber) or
        (ed.gutter.Parts[j] is TSynGutterSeparator) then
      begin
        ed.gutter.Parts[j].MarkupInfo.BeginUpdate;
        ed.gutter.Parts[j].MarkupInfo.Background := SpecialAttrGutter.Background;
        ed.gutter.Parts[j].MarkupInfo.Foreground := SpecialAttrGutter.Foreground;
        ed.gutter.Parts[j].MarkupInfo.Style      := SpecialAttrGutter.Styles;
        ed.gutter.Parts[j].MarkupInfo.EndUpdate;
      end;

      ed.InvalidateGutter;
      ed.invalidate;
    end;
  end;

end;

procedure TEditorFactory.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: integer);
var
  r: TRect;
  i, h: integer;
begin
  if Button = mbLeft then
  begin
    i := IndexOfTabAt(Point(X, Y));
    {$IFDEF NEEDCLOSEBTN}
    r := TabRect(i);
    h := (r.Bottom - r.Top);
    if (X > r.right - h) and (Y > r.bottom - h) then
    begin
      CloseEditor(TEditorTabSheet(Page[i]).Editor);
      Invalidate;
    end
    else
      {$ENDIF}
      BeginDrag(False, 20);
  end;
end;

procedure TEditorFactory.StartMonitoring(Editor: TEditor);
begin
  if Editor.StartMonitoring then
    FWatcher.ChangeStrategy(Editor.FileName, fwsRealTime);
end;

procedure TEditorFactory.StopMonitoring(Editor: TEditor);
begin
  FWatcher.ChangeStrategy(Editor.FileName, fwsOnDemand);
  editor.StopMonitoring;
end;

function TEditorFactory.FindIndexByFile(const FileName: TFileName): integer;
var
  i: integer;
  Sheet: TEditorTabSheet;
begin
  Result := -1;
  for i := 0 to PageCount - 1 do
  begin
    Sheet := TEditorTabSheet(Pages[i]);
    if SameFileName(Sheet.Editor.FileName, FileName) then
    begin
      Result := i;
      Exit;
    end;
  end;
end;

{$IFDEF NEEDCLOSEBTN}
procedure TEditorFactory.PaintWindow(DC: HDC);
var
  r: TRect;
  i, h, h2: integer;
  c: Tcanvas;
  offs: integer;
begin
  inherited PaintWindow(DC);
  c    := TCanvas.Create;
  c.Handle := dc;
  offs := Scale96ToScreen(16);

  for i := 0 to PageCount - 1 do
  begin
    r  := TabRect(i);
    h  := (r.Bottom - r.Top - offs) div 2;
    h2 := offs + h;
    Images.DrawForPPI(c, r.Right - h2, r.Top + h, 7, 16, Screen.PixelsPerInch, 1);
  end;
  c.Free;
end;

{$ENDIF}

procedure TEditorFactory.ShowHintEvent(Sender: TObject; HintInfo: PHintInfo);
var
  Tab: integer;
begin
  if (PageCount = 0) or (HintInfo = nil) then
    Exit;
  Tab := IndexOfTabAt(ScreenToClient(Mouse.CursorPos));

  if Tab < 0 then
    Exit;

  HintInfo^.HintStr := TEditorTabSheet(Pages[Tab]).Editor.FileName;

end;

//{$IF LCL_FULLVERSION>=2000400}

//function TEditorFactory.TabRect(AIndex: Integer): TRect;
//var
//  ORect: TRect;
//begin
//  Result := inherited TabRect(AIndex);
//  ORect:= self.BoundsRect;
//  Result.Top := Result.Top - Orect.Top;
//  Result.Bottom := Result.Bottom - Orect.Top;
//  Result.Left := Result.Left - Orect.Left;
//  Result.Right := Result.Right - Orect.Left;
//end;
//{$ENDIF}



constructor TEditorFactory.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  DoubleBuffered := True;
  //Style :=  tsFlatButtons;
  FWatcher   := TFileWatcher.Create;
  FWatcher.OnFileStateChange := @OnFileChange;
  fUntitledCounter := 0;
  Options    := Options + [nboShowCloseButtons];
  OnShowHint := @ShowHintEvent;
end;

destructor TEditorFactory.Destroy;
begin
  FWatcher.Free;
  inherited Destroy;
end;

{ TFoundFile }

constructor TFoundFile.Create(AFileName: TFileName);
begin
  FileName := AFileName;
end;

{ TFindResult }

procedure TFindResult.AddMatch(Column, Length: integer);
begin
  Inc(FCount);
  SetLength(Matches, FCount);
  Matches[FCount - 1].Column := Column;
  Matches[FCount - 1].Length := Length;
end;

constructor TFindResult.Create;
begin
  FCount := 0;
end;



end.
