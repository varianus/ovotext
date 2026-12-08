{
  TextScript FreePascal Interpreter - Text Buffer Engine
  Copyright (c) 2026 TextScript Contributors
  SPDX-License-Identifier: MIT

  Permission is hereby granted, free of charge, to any person obtaining a copy
  of this software and associated documentation files (the "Software"), to deal
  in the Software without restriction, including without limitation the rights
  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
  copies of the Software, and to permit persons to whom the Software is
  furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included in
  all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN
  THE SOFTWARE.
}
unit uBuffer;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, StrUtils;

type
  TTextBuffer = class
  private
    FLines: TStringList;
    FCurLine: Integer; // 1-based
    FCurCol: Integer;  // 1-based, 1..Length(Line)+1
    FFound: Boolean;
    FFoundEndCol: Integer;
    FReplacedCount: Integer;
    procedure ClampCursor;
    function GetLineText(Index: Integer): string;
    procedure SetLineText(Index: Integer; const Value: string);
  public
    constructor Create;
    destructor Destroy; override;

    procedure LoadFromFile(const FileName: string);
    procedure SaveToFile(const FileName: string);
    procedure LoadFromString(const Content: string);
    function AsString: string;

    // Cursor inspection
    function LineCount: Integer;
    function CurrentLineLength: Integer;
    function CurrentLineText: string;
    function CurrentChar: string;
    function AtEOF: Boolean;
    function AtEOL: Boolean;
    function AtSOL: Boolean;

    // Whole-text movement
    procedure MoveTop;
    procedure MoveBottom;
    procedure GotoLine(ALine: Integer);
    procedure GotoCol(ACol: Integer);
    procedure GotoPos(ALine, ACol: Integer);
    procedure MoveUp(Count: Integer = 1);
    procedure MoveDown(Count: Integer = 1);
    procedure NextLine;
    procedure PrevLine;

    // Current-row movement
    procedure LineStart;
    procedure LineEnd;
    procedure MoveLeft(Count: Integer = 1);
    procedure MoveRight(Count: Integer = 1);
    procedure NextWord(Count: Integer = 1);
    procedure PrevWord(Count: Integer = 1);
    procedure SkipWhitespace;

    // Insertion & deletion
    procedure InsertText(const S: string);
    procedure InsertChar(Ch: Char);
    procedure InsertNewline;
    procedure InsertLineBelow(const S: string);
    procedure PrependLineAbove(const S: string);
    procedure AppendLineToEnd(const S: string);
    procedure DeleteCharsForward(Count: Integer = 1);
    procedure BackspaceChars(Count: Integer = 1);
    procedure DeleteLines(Count: Integer = 1);
    procedure ClearLine;
    procedure TrimCurrentLine;

    // Find & replace
    function FindForward(const Needle: string): Boolean;
    function FindBackward(const Needle: string): Boolean;
    function FindInLine(const Needle: string): Boolean;
    function ReplaceNext(const OldStr, NewStr: string): Boolean;
    function ReplaceAll(const OldStr, NewStr: string): Integer;
    function ReplaceInLine(const OldStr, NewStr: string): Integer;

    property CurLine: Integer read FCurLine;
    property CurCol: Integer read FCurCol;
    property Found: Boolean read FFound;
    property FoundEndCol: Integer read FFoundEndCol;
    property ReplacedCount: Integer read FReplacedCount;
    property Lines[Index: Integer]: string read GetLineText write SetLineText;
  end;

implementation

function IsWordChar(C: Char): Boolean;
begin
  Result := C in ['A'..'Z', 'a'..'z', '0'..'9', '_'];
end;

constructor TTextBuffer.Create;
begin
  inherited Create;
  FLines := TStringList.Create;
  FLines.Add('');
  FCurLine := 1;
  FCurCol := 1;
  FFound := False;
  FFoundEndCol := 0;
  FReplacedCount := 0;
end;

destructor TTextBuffer.Destroy;
begin
  FLines.Free;
  inherited Destroy;
end;

procedure TTextBuffer.ClampCursor;
var
  Len: Integer;
begin
  if FLines.Count = 0 then
    FLines.Add('');
  if FCurLine < 1 then
    FCurLine := 1
  else if FCurLine > FLines.Count then
    FCurLine := FLines.Count;

  Len := Length(FLines[FCurLine - 1]);
  if FCurCol < 1 then
    FCurCol := 1
  else if FCurCol > Len + 1 then
    FCurCol := Len + 1;
end;

function TTextBuffer.GetLineText(Index: Integer): string;
begin
  if (Index >= 1) and (Index <= FLines.Count) then
    Result := FLines[Index - 1]
  else
    Result := '';
end;

procedure TTextBuffer.SetLineText(Index: Integer; const Value: string);
begin
  if (Index >= 1) and (Index <= FLines.Count) then
  begin
    FLines[Index - 1] := Value;
    ClampCursor;
  end;
end;

procedure TTextBuffer.LoadFromFile(const FileName: string);
begin
  FLines.LoadFromFile(FileName);
  if FLines.Count = 0 then
    FLines.Add('');
  FCurLine := 1;
  FCurCol := 1;
  FFound := False;
  FFoundEndCol := 0;
  FReplacedCount := 0;
end;

procedure TTextBuffer.SaveToFile(const FileName: string);
begin
  FLines.SaveToFile(FileName);
end;

procedure TTextBuffer.LoadFromString(const Content: string);
var
  Normalized: string;
begin
  Normalized := StringReplace(Content, #13#10, #10, [rfReplaceAll]);
  Normalized := StringReplace(Normalized, #13, #10, [rfReplaceAll]);
  FLines.Text := Normalized;
  if (Content <> '') and (Content[Length(Content)] = #10) then
    FLines.Add('');
  if FLines.Count = 0 then
    FLines.Add('');
  FCurLine := 1;
  FCurCol := 1;
  FFound := False;
  FFoundEndCol := 0;
  FReplacedCount := 0;
end;

function TTextBuffer.AsString: string;
var
  I: Integer;
begin
  Result := '';
  for I := 0 to FLines.Count - 1 do
  begin
    if I > 0 then
      Result := Result + LineEnding;
    Result := Result + FLines[I];
  end;
end;

function TTextBuffer.LineCount: Integer;
begin
  Result := FLines.Count;
end;

function TTextBuffer.CurrentLineLength: Integer;
begin
  ClampCursor;
  Result := Length(FLines[FCurLine - 1]);
end;

function TTextBuffer.CurrentLineText: string;
begin
  ClampCursor;
  Result := FLines[FCurLine - 1];
end;

function TTextBuffer.CurrentChar: string;
var
  Line: string;
begin
  ClampCursor;
  Line := FLines[FCurLine - 1];
  if FCurCol <= Length(Line) then
    Result := Line[FCurCol]
  else
    Result := '';
end;

function TTextBuffer.AtEOF: Boolean;
begin
  ClampCursor;
  Result := (FCurLine = FLines.Count) and (FCurCol > Length(FLines[FCurLine - 1]));
end;

function TTextBuffer.AtEOL: Boolean;
begin
  ClampCursor;
  Result := FCurCol > Length(FLines[FCurLine - 1]);
end;

function TTextBuffer.AtSOL: Boolean;
begin
  Result := FCurCol = 1;
end;

procedure TTextBuffer.MoveTop;
begin
  FCurLine := 1;
  FCurCol := 1;
end;

procedure TTextBuffer.MoveBottom;
begin
  if FLines.Count = 0 then
    FLines.Add('');
  FCurLine := FLines.Count;
  FCurCol := Length(FLines[FCurLine - 1]) + 1;
end;

procedure TTextBuffer.GotoLine(ALine: Integer);
begin
  FCurLine := ALine;
  ClampCursor;
end;

procedure TTextBuffer.GotoCol(ACol: Integer);
begin
  FCurCol := ACol;
  ClampCursor;
end;

procedure TTextBuffer.GotoPos(ALine, ACol: Integer);
begin
  FCurLine := ALine;
  FCurCol := ACol;
  ClampCursor;
end;

procedure TTextBuffer.MoveUp(Count: Integer);
begin
  FCurLine := FCurLine - Count;
  ClampCursor;
end;

procedure TTextBuffer.MoveDown(Count: Integer);
begin
  FCurLine := FCurLine + Count;
  ClampCursor;
end;

procedure TTextBuffer.NextLine;
begin
  if FCurLine < FLines.Count then
  begin
    Inc(FCurLine);
    FCurCol := 1;
  end
  else
    LineEnd;
end;

procedure TTextBuffer.PrevLine;
begin
  if FCurLine > 1 then
  begin
    Dec(FCurLine);
    FCurCol := 1;
  end
  else
    FCurCol := 1;
end;

procedure TTextBuffer.LineStart;
begin
  FCurCol := 1;
end;

procedure TTextBuffer.LineEnd;
begin
  ClampCursor;
  FCurCol := Length(FLines[FCurLine - 1]) + 1;
end;

procedure TTextBuffer.MoveLeft(Count: Integer);
begin
  FCurCol := FCurCol - Count;
  if FCurCol < 1 then
    FCurCol := 1;
end;

procedure TTextBuffer.MoveRight(Count: Integer);
var
  MaxCol: Integer;
begin
  ClampCursor;
  MaxCol := Length(FLines[FCurLine - 1]) + 1;
  FCurCol := FCurCol + Count;
  if FCurCol > MaxCol then
    FCurCol := MaxCol;
end;

procedure TTextBuffer.NextWord(Count: Integer);
var
  I, Len: Integer;
  Line: string;
begin
  for I := 1 to Count do
  begin
    ClampCursor;
    Line := FLines[FCurLine - 1];
    Len := Length(Line);
    if FCurCol > Len then
    begin
      if FCurLine < FLines.Count then
      begin
        Inc(FCurLine);
        FCurCol := 1;
        Line := FLines[FCurLine - 1];
        Len := Length(Line);
        while (FCurCol <= Len) and not IsWordChar(Line[FCurCol]) do
          Inc(FCurCol);
      end;
      Continue;
    end;
    if IsWordChar(Line[FCurCol]) then
    begin
      while (FCurCol <= Len) and IsWordChar(Line[FCurCol]) do
        Inc(FCurCol);
    end;
    while (FCurCol <= Len) and not IsWordChar(Line[FCurCol]) do
      Inc(FCurCol);
  end;
  ClampCursor;
end;

procedure TTextBuffer.PrevWord(Count: Integer);
var
  I: Integer;
  Line: string;
begin
  for I := 1 to Count do
  begin
    ClampCursor;
    if FCurCol <= 1 then
    begin
      if FCurLine > 1 then
      begin
        Dec(FCurLine);
        Line := FLines[FCurLine - 1];
        FCurCol := Length(Line) + 1;
      end
      else
        Continue;
    end;
    Line := FLines[FCurLine - 1];
    if FCurCol > Length(Line) + 1 then
      FCurCol := Length(Line) + 1;
    while (FCurCol > 1) and not IsWordChar(Line[FCurCol - 1]) do
      Dec(FCurCol);
    while (FCurCol > 1) and IsWordChar(Line[FCurCol - 1]) do
      Dec(FCurCol);
  end;
  ClampCursor;
end;

procedure TTextBuffer.SkipWhitespace;
var
  Line: string;
  Len: Integer;
begin
  ClampCursor;
  Line := FLines[FCurLine - 1];
  Len := Length(Line);
  while (FCurCol <= Len) and (Line[FCurCol] in [' ', #9]) do
    Inc(FCurCol);
end;

procedure TTextBuffer.InsertText(const S: string);
var
  Normalized, BeforeText, AfterText, Segment: string;
  Parts: TStringList;
  I: Integer;
begin
  if S = '' then Exit;
  ClampCursor;
  Normalized := StringReplace(S, #13#10, #10, [rfReplaceAll]);
  Normalized := StringReplace(Normalized, #13, #10, [rfReplaceAll]);

  if Pos(#10, Normalized) = 0 then
  begin
    Segment := FLines[FCurLine - 1];
    BeforeText := Copy(Segment, 1, FCurCol - 1);
    AfterText := Copy(Segment, FCurCol, MaxInt);
    FLines[FCurLine - 1] := BeforeText + Normalized + AfterText;
    FCurCol := FCurCol + Length(Normalized);
    Exit;
  end;

  Parts := TStringList.Create;
  try
    // Split manually on #10 so trailing empty lines are preserved
    Segment := '';
    for I := 1 to Length(Normalized) do
    begin
      if Normalized[I] = #10 then
      begin
        Parts.Add(Segment);
        Segment := '';
      end
      else
        Segment := Segment + Normalized[I];
    end;
    Parts.Add(Segment);

    BeforeText := Copy(FLines[FCurLine - 1], 1, FCurCol - 1);
    AfterText := Copy(FLines[FCurLine - 1], FCurCol, MaxInt);

    FLines[FCurLine - 1] := BeforeText + Parts[0];
    for I := 1 to Parts.Count - 2 do
      FLines.Insert(FCurLine - 1 + I, Parts[I]);

    FLines.Insert(FCurLine - 1 + Parts.Count - 1, Parts[Parts.Count - 1] + AfterText);
    FCurLine := FCurLine + Parts.Count - 1;
    FCurCol := Length(Parts[Parts.Count - 1]) + 1;
  finally
    Parts.Free;
  end;
  ClampCursor;
end;

procedure TTextBuffer.InsertChar(Ch: Char);
begin
  InsertText(Ch);
end;

procedure TTextBuffer.InsertNewline;
begin
  InsertText(#10);
end;

procedure TTextBuffer.InsertLineBelow(const S: string);
begin
  ClampCursor;
  FLines.Insert(FCurLine, S);
  Inc(FCurLine);
  FCurCol := 1;
end;

procedure TTextBuffer.PrependLineAbove(const S: string);
begin
  ClampCursor;
  FLines.Insert(FCurLine - 1, S);
  FCurCol := 1;
end;

procedure TTextBuffer.AppendLineToEnd(const S: string);
begin
  FLines.Add(S);
  FCurLine := FLines.Count;
  FCurCol := Length(S) + 1;
end;

procedure TTextBuffer.DeleteCharsForward(Count: Integer);
var
  Remaining: Integer;
  Line, NextL: string;
  Avail: Integer;
begin
  Remaining := Count;
  while Remaining > 0 do
  begin
    ClampCursor;
    Line := FLines[FCurLine - 1];
    if FCurCol <= Length(Line) then
    begin
      Avail := Length(Line) - FCurCol + 1;
      if Remaining <= Avail then
      begin
        Delete(Line, FCurCol, Remaining);
        FLines[FCurLine - 1] := Line;
        Remaining := 0;
      end
      else
      begin
        Delete(Line, FCurCol, Avail);
        FLines[FCurLine - 1] := Line;
        Remaining := Remaining - Avail;
      end;
    end
    else if FCurLine < FLines.Count then
    begin
      // Join with next line (consumes 1 newline char)
      NextL := FLines[FCurLine];
      FLines[FCurLine - 1] := Line + NextL;
      FLines.Delete(FCurLine);
      Dec(Remaining);
    end
    else
      Break;
  end;
  ClampCursor;
end;

procedure TTextBuffer.BackspaceChars(Count: Integer);
var
  Remaining: Integer;
  Line, PrevL: string;
  CanDel, PrevLen: Integer;
begin
  Remaining := Count;
  while Remaining > 0 do
  begin
    ClampCursor;
    if FCurCol > 1 then
    begin
      Line := FLines[FCurLine - 1];
      CanDel := FCurCol - 1;
      if Remaining <= CanDel then
      begin
        Delete(Line, FCurCol - Remaining, Remaining);
        FLines[FCurLine - 1] := Line;
        FCurCol := FCurCol - Remaining;
        Remaining := 0;
      end
      else
      begin
        Delete(Line, 1, CanDel);
        FLines[FCurLine - 1] := Line;
        FCurCol := 1;
        Remaining := Remaining - CanDel;
      end;
    end
    else if FCurLine > 1 then
    begin
      PrevL := FLines[FCurLine - 2];
      PrevLen := Length(PrevL);
      Line := FLines[FCurLine - 1];
      FLines[FCurLine - 2] := PrevL + Line;
      FLines.Delete(FCurLine - 1);
      Dec(FCurLine);
      FCurCol := PrevLen + 1;
      Dec(Remaining);
    end
    else
      Break;
  end;
  ClampCursor;
end;

procedure TTextBuffer.DeleteLines(Count: Integer);
var
  I: Integer;
begin
  for I := 1 to Count do
  begin
    if FLines.Count <= 1 then
    begin
      FLines[0] := '';
      FCurLine := 1;
      FCurCol := 1;
      Break;
    end;
    FLines.Delete(FCurLine - 1);
    ClampCursor;
  end;
  FCurCol := 1;
  ClampCursor;
end;

procedure TTextBuffer.ClearLine;
begin
  ClampCursor;
  FLines[FCurLine - 1] := '';
  FCurCol := 1;
end;

procedure TTextBuffer.TrimCurrentLine;
begin
  ClampCursor;
  FLines[FCurLine - 1] := Trim(FLines[FCurLine - 1]);
  ClampCursor;
end;

function TTextBuffer.FindForward(const Needle: string): Boolean;
var
  L, P, StartCol: Integer;
  Line: string;
begin
  FFound := False;
  FFoundEndCol := 0;
  if Needle = '' then
  begin
    Result := False;
    Exit;
  end;
  ClampCursor;
  for L := FCurLine to FLines.Count do
  begin
    Line := FLines[L - 1];
    if L = FCurLine then
      StartCol := FCurCol
    else
      StartCol := 1;
    if StartCol <= Length(Line) then
    begin
      P := PosEx(Needle, Line, StartCol);
      if P > 0 then
      begin
        FCurLine := L;
        FCurCol := P;
        FFound := True;
        FFoundEndCol := P + Length(Needle);
        Result := True;
        Exit;
      end;
    end;
  end;
  Result := False;
end;

function TTextBuffer.FindBackward(const Needle: string): Boolean;
var
  L, LimitCol, P, LastMatch: Integer;
  Line, Sub: string;
begin
  FFound := False;
  FFoundEndCol := 0;
  if Needle = '' then
  begin
    Result := False;
    Exit;
  end;
  ClampCursor;
  for L := FCurLine downto 1 do
  begin
    Line := FLines[L - 1];
    if L = FCurLine then
      LimitCol := FCurCol - 1
    else
      LimitCol := Length(Line);
    if LimitCol < Length(Needle) then
      Continue;
    Sub := Copy(Line, 1, LimitCol);
    LastMatch := 0;
    P := PosEx(Needle, Sub, 1);
    while P > 0 do
    begin
      LastMatch := P;
      P := PosEx(Needle, Sub, P + 1);
    end;
    if LastMatch > 0 then
    begin
      FCurLine := L;
      FCurCol := LastMatch;
      FFound := True;
      FFoundEndCol := LastMatch + Length(Needle);
      Result := True;
      Exit;
    end;
  end;
  Result := False;
end;

function TTextBuffer.FindInLine(const Needle: string): Boolean;
var
  Line: string;
  P: Integer;
begin
  FFound := False;
  FFoundEndCol := 0;
  if Needle = '' then
  begin
    Result := False;
    Exit;
  end;
  ClampCursor;
  Line := FLines[FCurLine - 1];
  P := PosEx(Needle, Line, FCurCol);
  if P > 0 then
  begin
    FCurCol := P;
    FFound := True;
    FFoundEndCol := P + Length(Needle);
    Result := True;
  end
  else
    Result := False;
end;

function TTextBuffer.ReplaceNext(const OldStr, NewStr: string): Boolean;
var
  Line: string;
begin
  if OldStr = '' then
  begin
    FFound := False;
    FFoundEndCol := 0;
    Result := False;
    Exit;
  end;
  if FindForward(OldStr) then
  begin
    Line := FLines[FCurLine - 1];
    Delete(Line, FCurCol, Length(OldStr));
    Insert(NewStr, Line, FCurCol);
    FLines[FCurLine - 1] := Line;
    FCurCol := FCurCol + Length(NewStr);
    FFoundEndCol := FCurCol;
    ClampCursor;
    FReplacedCount := 1;
    FFound := True;
    Result := True;
  end
  else
  begin
    FReplacedCount := 0;
    FFound := False;
    FFoundEndCol := 0;
    Result := False;
  end;
end;

function TTextBuffer.ReplaceAll(const OldStr, NewStr: string): Integer;
var
  L, P, StartPos, Count: Integer;
  Line: string;
begin
  Count := 0;
  FFoundEndCol := 0;
  if OldStr = '' then
  begin
    FReplacedCount := 0;
    FFound := False;
    Result := 0;
    Exit;
  end;
  for L := 0 to FLines.Count - 1 do
  begin
    Line := FLines[L];
    StartPos := 1;
    P := PosEx(OldStr, Line, StartPos);
    while P > 0 do
    begin
      Delete(Line, P, Length(OldStr));
      Insert(NewStr, Line, P);
      Inc(Count);
      StartPos := P + Length(NewStr);
      if StartPos > Length(Line) then Break;
      P := PosEx(OldStr, Line, StartPos);
    end;
    FLines[L] := Line;
  end;
  FReplacedCount := Count;
  FFound := Count > 0;
  ClampCursor;
  Result := Count;
end;

function TTextBuffer.ReplaceInLine(const OldStr, NewStr: string): Integer;
var
  Line: string;
  P, StartPos, Count, LastEndCol: Integer;
begin
  Count := 0;
  LastEndCol := 0;
  FFoundEndCol := 0;
  if OldStr = '' then
  begin
    FReplacedCount := 0;
    FFound := False;
    Result := 0;
    Exit;
  end;
  ClampCursor;
  Line := FLines[FCurLine - 1];
  StartPos := 1;
  P := PosEx(OldStr, Line, StartPos);
  while P > 0 do
  begin
    Delete(Line, P, Length(OldStr));
    Insert(NewStr, Line, P);
    Inc(Count);
    StartPos := P + Length(NewStr);
    LastEndCol := StartPos;
    if StartPos > Length(Line) then Break;
    P := PosEx(OldStr, Line, StartPos);
  end;
  FLines[FCurLine - 1] := Line;
  FReplacedCount := Count;
  FFound := Count > 0;
  FFoundEndCol := LastEndCol;
  ClampCursor;
  Result := Count;
end;

end.
