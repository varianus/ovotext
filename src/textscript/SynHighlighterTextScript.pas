{
  TextScript SynEdit Syntax Highlighter (Lazarus 5.0 Compatible)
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
unit SynHighlighterTextScript;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics,
  SynEditTypes, SynEditHighlighter, SynEditStrConst,
  LazEditTextAttributes, LazEditHighlighter;

resourcestring
  SYNS_LangTextScript     = 'TextScript';
  SYNS_FilterTextScript   = 'TextScript Files (*.tsl;*.tsc)|*.tsl;*.tsc';
  SYNS_AttrCommand        = 'Command';
  SYNS_AttrBuiltinVar     = 'Built-in Variable';
  SYNS_AttrBuiltinFunc    = 'Built-in Function';

type
  TtkTokenKind = (
    tkNull,
    tkSpace,
    tkComment,
    tkString,
    tkNumber,
    tkKeyword,
    tkCommand,
    tkBuiltinVar,
    tkBuiltinFunc,
    tkIdentifier,
    tkSymbol,
    tkUnknown
  );

  TProcTableProc = procedure of object;

  { TSynTextScriptSyn }

  TSynTextScriptSyn = class(TSynCustomHighlighter)
  private type
    TSynTSAttribute = (
      attribComment,
      attribKeyword,
      attribCommand,
      attribBuiltinVar,
      attribBuiltinFunc,
      attribIdentifier,
      attribNumber,
      attribSpace,
      attribString,
      attribSymbol
    );
  private
    FProcTable: array[#0..#255] of TProcTableProc;
    FRun: LongInt;
    FTokenPos: Integer;
    FTokenID: TtkTokenKind;

    FCommentAttri: TLazEditHighlighterAttributes;
    FKeywordAttri: TLazEditHighlighterAttributes;
    FCommandAttri: TLazEditHighlighterAttributes;
    FBuiltinVarAttri: TLazEditHighlighterAttributes;
    FBuiltinFuncAttri: TLazEditHighlighterAttributes;
    FIdentifierAttri: TLazEditHighlighterAttributes;
    FNumberAttri: TLazEditHighlighterAttributes;
    FSpaceAttri: TLazEditHighlighterAttributes;
    FStringAttri: TLazEditHighlighterAttributes;
    FSymbolAttri: TLazEditHighlighterAttributes;

    procedure SetAttribute(AnIndex: TSynTSAttribute; AValue: TLazEditHighlighterAttributes);
    procedure MakeMethodTables;
    function ClassifyIdentifier(const Ident: string): TtkTokenKind;

    procedure NullProc;
    procedure LFProc;
    procedure CRProc;
    procedure SpaceProc;
    procedure HashCommentProc;
    procedure SlashProc;
    procedure StringDoubleProc;
    procedure StringSingleProc;
    procedure NumberProc;
    procedure IdentProc;
    procedure SymbolProc;
    procedure UnknownProc;
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetSampleSource: String; override;
    function GetInitialDefaultFileFilterMask: string; override;
  public
    class function GetLanguageName: string; override;
  public
    constructor Create(AOwner: TComponent); override;

    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetTokenID: TtkTokenKind;
    procedure InitForScanningLine; override;
    function GetToken: String; override;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    function GetTokenPos: Integer; override;
    procedure Next; override;
  published
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read FCommentAttri write SetAttribute;
    property KeywordAttri: TLazEditHighlighterAttributes index attribKeyword read FKeywordAttri write SetAttribute;
    property CommandAttri: TLazEditHighlighterAttributes index attribCommand read FCommandAttri write SetAttribute;
    property BuiltinVarAttri: TLazEditHighlighterAttributes index attribBuiltinVar read FBuiltinVarAttri write SetAttribute;
    property BuiltinFuncAttri: TLazEditHighlighterAttributes index attribBuiltinFunc read FBuiltinFuncAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read FIdentifierAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read FNumberAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read FSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read FStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read FSymbolAttri write SetAttribute;
  end;

implementation

procedure TSynTextScriptSyn.MakeMethodTables;
var
  Ch: Char;
begin
  for Ch := #0 to #255 do
    case Ch of
      #0:        FProcTable[Ch] := @NullProc;
      #10:       FProcTable[Ch] := @LFProc;
      #13:       FProcTable[Ch] := @CRProc;
      #1..#9,
      #11, #12,
      #14..#32:  FProcTable[Ch] := @SpaceProc;
      '#':       FProcTable[Ch] := @HashCommentProc;
      '/':       FProcTable[Ch] := @SlashProc;
      '"':       FProcTable[Ch] := @StringDoubleProc;
      '''':      FProcTable[Ch] := @StringSingleProc;
      '0'..'9':  FProcTable[Ch] := @NumberProc;
      'A'..'Z',
      'a'..'z',
      '_':       FProcTable[Ch] := @IdentProc;
      '=', '!',
      '<', '>',
      '+', '-',
      '*', '(',
      ')', ',',
      ';':       FProcTable[Ch] := @SymbolProc;
    else
      FProcTable[Ch] := @UnknownProc;
    end;
end;

constructor TSynTextScriptSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FCommentAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrComment);
  FCommentAttri.Style := [fsItalic];
  FCommentAttri.Foreground := clGreen;
  AddAttribute(FCommentAttri);

  FKeywordAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  FKeywordAttri.Style := [fsBold];
  FKeywordAttri.Foreground := clNavy;
  AddAttribute(FKeywordAttri);

  FCommandAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrCommand);
  FCommandAttri.Style := [fsBold];
  FCommandAttri.Foreground := clBlue;
  AddAttribute(FCommandAttri);

  FBuiltinVarAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrBuiltinVar);
  FBuiltinVarAttri.Style := [fsBold];
  FBuiltinVarAttri.Foreground := clTeal;
  AddAttribute(FBuiltinVarAttri);

  FBuiltinFuncAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrBuiltinFunc);
  FBuiltinFuncAttri.Foreground := clPurple;
  AddAttribute(FBuiltinFuncAttri);

  FIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(FIdentifierAttri);

  FNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  FNumberAttri.Foreground := clMaroon;
  AddAttribute(FNumberAttri);

  FSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(FSpaceAttri);

  FStringAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrString);
  FStringAttri.Foreground := clOlive;
  AddAttribute(FStringAttri);

  FSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  FSymbolAttri.Foreground := clGray;
  AddAttribute(FSymbolAttri);

  SetAttributesOnChange(@DefHighlightChange);
  MakeMethodTables;
end;

procedure TSynTextScriptSyn.SetAttribute(AnIndex: TSynTSAttribute; AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment:     FCommentAttri.Assign(AValue);
    attribKeyword:     FKeywordAttri.Assign(AValue);
    attribCommand:     FCommandAttri.Assign(AValue);
    attribBuiltinVar:  FBuiltinVarAttri.Assign(AValue);
    attribBuiltinFunc: FBuiltinFuncAttri.Assign(AValue);
    attribIdentifier:  FIdentifierAttri.Assign(AValue);
    attribNumber:      FNumberAttri.Assign(AValue);
    attribSpace:       FSpaceAttri.Assign(AValue);
    attribString:      FStringAttri.Assign(AValue);
    attribSymbol:      FSymbolAttri.Assign(AValue);
  end;
end;

function TSynTextScriptSyn.ClassifyIdentifier(const Ident: string): TtkTokenKind;
begin
  case UpperCase(Ident) of
    // Control flow & expression keywords
    'SET', 'LET',
    'IF', 'THEN', 'ELSEIF', 'ELIF', 'ELSE', 'ENDIF',
    'WHILE', 'DO', 'ENDWHILE',
    'FOR', 'TO', 'STEP', 'ENDFOR',
    'REPEAT', 'TIMES', 'ENDREPEAT',
    'FOREACH_LINE', 'ENDFOREACH',
    'BREAK', 'CONTINUE',
    'AND', 'OR', 'NOT', 'MOD',
    'TRUE', 'FALSE', 'PRINT':
      Result := tkKeyword;

    // TextScript buffer commands
    'TOP', 'BOTTOM',
    'GOTO_LINE', 'GOTOLINE', 'GOTO_COL', 'GOTOCOL', 'GOTO',
    'MOVE_UP', 'UP', 'MOVE_DOWN', 'DOWN', 'NEXT_LINE', 'PREV_LINE',
    'LINE_START', 'HOME', 'LINE_END', 'END',
    'MOVE_LEFT', 'LEFT', 'MOVE_RIGHT', 'RIGHT',
    'NEXT_WORD', 'PREV_WORD', 'SKIP_WS',
    'INSERT', 'INSERT_CHAR', 'NEWLINE',
    'INSERT_LINE', 'PREPEND_LINE', 'APPEND_LINE',
    'DELETE_CHAR', 'DEL_CHAR', 'DELETE', 'BACKSPACE',
    'DELETE_LINE', 'CLEAR_LINE', 'TRIM_LINE',
    'FIND', 'FIND_NEXT', 'FIND_PREV', 'FIND_IN_LINE',
    'REPLACE', 'REPLACE_ALL', 'REPLACE_LINE':
      Result := tkCommand;

    // Read-only buffer state variables
    'LINE', 'COL', 'LINE_COUNT', 'LINES', 'LINE_LEN',
    'AT_EOF', 'AT_EOL', 'AT_SOL',
    'FOUND', 'FOUND_END_COL', 'REPLACED',
    'CUR_CHAR', 'CUR_LINE':
      Result := tkBuiltinVar;

    // Built-in functions
    'LEN', 'UPPER', 'LOWER', 'TRIM', 'SUBSTR',
    'CONTAINS', 'STARTS_WITH', 'ENDS_WITH', 'POS',
    'STR', 'INT', 'CHR', 'UTF8_CHR', 'UCHR', 'ORD', 'GET_LINE':
      Result := tkBuiltinFunc;
  else
    Result := tkIdentifier;
  end;
end;

procedure TSynTextScriptSyn.InitForScanningLine;
begin
  inherited;
  FRun := 0;
  Next;
end;

procedure TSynTextScriptSyn.Next;
begin
  FTokenPos := FRun;
  FProcTable[LinePtr[FRun]];
end;

procedure TSynTextScriptSyn.NullProc;
begin
  FTokenID := tkNull;
end;

procedure TSynTextScriptSyn.LFProc;
begin
  FTokenID := tkSpace;
  Inc(FRun);
end;

procedure TSynTextScriptSyn.CRProc;
begin
  FTokenID := tkSpace;
  if LinePtr[FRun + 1] = #10 then
    Inc(FRun, 2)
  else
    Inc(FRun);
end;

procedure TSynTextScriptSyn.SpaceProc;
begin
  FTokenID := tkSpace;
  Inc(FRun);
  while LinePtr[FRun] in [#1..#9, #11, #12, #14..#32] do
    Inc(FRun);
end;

procedure TSynTextScriptSyn.HashCommentProc;
begin
  FTokenID := tkComment;
  Inc(FRun);
  while not (LinePtr[FRun] in [#0, #10, #13]) do
    Inc(FRun);
end;

procedure TSynTextScriptSyn.SlashProc;
begin
  if LinePtr[FRun + 1] = '/' then
  begin
    FTokenID := tkComment;
    Inc(FRun, 2);
    while not (LinePtr[FRun] in [#0, #10, #13]) do
      Inc(FRun);
  end
  else
  begin
    FTokenID := tkSymbol;
    Inc(FRun);
  end;
end;

procedure TSynTextScriptSyn.StringDoubleProc;
begin
  FTokenID := tkString;
  Inc(FRun);
  while not (LinePtr[FRun] in [#0, #10, #13]) do
  begin
    if LinePtr[FRun] = '\' then
    begin
      Inc(FRun);
      if not (LinePtr[FRun] in [#0, #10, #13]) then
        Inc(FRun);
    end
    else if LinePtr[FRun] = '"' then
    begin
      Inc(FRun);
      Break;
    end
    else
      Inc(FRun);
  end;
end;

procedure TSynTextScriptSyn.StringSingleProc;
begin
  FTokenID := tkString;
  Inc(FRun);
  while not (LinePtr[FRun] in [#0, #10, #13]) do
  begin
    if LinePtr[FRun] = '\' then
    begin
      Inc(FRun);
      if not (LinePtr[FRun] in [#0, #10, #13]) then
        Inc(FRun);
    end
    else if LinePtr[FRun] = '''' then
    begin
      Inc(FRun);
      Break;
    end
    else
      Inc(FRun);
  end;
end;

procedure TSynTextScriptSyn.NumberProc;
begin
  FTokenID := tkNumber;
  Inc(FRun);
  while LinePtr[FRun] in ['0'..'9'] do
    Inc(FRun);
end;

procedure TSynTextScriptSyn.IdentProc;
var
  StartPos: Integer;
  IdentStr: string;
begin
  StartPos := FRun;
  Inc(FRun);
  while LinePtr[FRun] in ['A'..'Z', 'a'..'z', '0'..'9', '_'] do
    Inc(FRun);
  SetString(IdentStr, LinePtr + StartPos, FRun - StartPos);
  FTokenID := ClassifyIdentifier(IdentStr);
end;

procedure TSynTextScriptSyn.SymbolProc;
var
  C, N: Char;
begin
  FTokenID := tkSymbol;
  C := LinePtr[FRun];
  N := LinePtr[FRun + 1];
  if ((C = '!') and (N = '=')) or
     ((C = '<') and ((N = '>') or (N = '='))) or
     ((C = '>') and (N = '=')) or
     ((C = '=') and (N = '=')) then
    Inc(FRun, 2)
  else
    Inc(FRun);
end;

procedure TSynTextScriptSyn.UnknownProc;
begin
  FTokenID := tkUnknown;
  Inc(FRun);
  // Keep UTF-8 continuation bytes grouped with the leading byte
  while LinePtr[FRun] in [#128..#191] do
    Inc(FRun);
end;

function TSynTextScriptSyn.GetEol: Boolean;
begin
  Result := FTokenID = tkNull;
end;

function TSynTextScriptSyn.GetTokenID: TtkTokenKind;
begin
  Result := FTokenID;
end;

function TSynTextScriptSyn.GetToken: String;
var
  Len: LongInt;
begin
  Len := FRun - FTokenPos;
  SetString(Result, LinePtr + FTokenPos, Len);
end;

procedure TSynTextScriptSyn.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := FRun - FTokenPos;
  TokenStart := LinePtr + FTokenPos;
end;

function TSynTextScriptSyn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case FTokenID of
    tkComment:     Result := FCommentAttri;
    tkKeyword:     Result := FKeywordAttri;
    tkCommand:     Result := FCommandAttri;
    tkBuiltinVar:  Result := FBuiltinVarAttri;
    tkBuiltinFunc: Result := FBuiltinFuncAttri;
    tkIdentifier:  Result := FIdentifierAttri;
    tkNumber:      Result := FNumberAttri;
    tkSpace:       Result := FSpaceAttri;
    tkString:      Result := FStringAttri;
    tkSymbol:      Result := FSymbolAttri;
    tkUnknown:     Result := FIdentifierAttri;
  else
    Result := nil;
  end;
end;

function TSynTextScriptSyn.GetTokenClass: TLazEditTokenClass;
begin
  case FTokenID of
    tkSpace:       Result := tcWhiteSpace;
    tkComment:     Result := tcComment;
    tkString:      Result := tcString;
    tkNumber:      Result := tcNumber;
    tkKeyword,
    tkCommand:     Result := tcKeyword;
    tkBuiltinVar:  Result := tcVariable;
    tkBuiltinFunc,
    tkIdentifier:  Result := tcIdentifier;
    tkSymbol:      Result := tcSymbol;
  else
    Result := tcUnknown;
  end;
end;

function TSynTextScriptSyn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment:    Result := FCommentAttri;
    tcKeyword:    Result := FKeywordAttri;
    tcVariable:   Result := FBuiltinVarAttri;
    tcIdentifier: Result := FIdentifierAttri;
    tcNumber:     Result := FNumberAttri;
    tcWhiteSpace: Result := FSpaceAttri;
    tcString:     Result := FStringAttri;
    tcSymbol:     Result := FSymbolAttri;
  else
    Result := nil;
  end;
end;

function TSynTextScriptSyn.GetTokenKind: integer;
begin
  Result := Ord(FTokenID);
end;

function TSynTextScriptSyn.GetTokenPos: Integer;
begin
  Result := FTokenPos;
end;

function TSynTextScriptSyn.GetIdentChars: TSynIdentChars;
begin
  Result := ['A'..'Z', 'a'..'z', '0'..'9', '_'];
end;

class function TSynTextScriptSyn.GetLanguageName: string;
begin
  Result := SYNS_LangTextScript;
end;

function TSynTextScriptSyn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterTextScript;
end;

function TSynTextScriptSyn.GetSampleSource: String;
begin
  Result :=
    '# TextScript sample automation'#13#10 +
    'TOP'#13#10 +
    'SET count = 0'#13#10 +
    'FIND "TODO"'#13#10 +
    'WHILE FOUND DO'#13#10 +
    '  GOTO_COL FOUND_END_COL'#13#10 +
    '  INSERT " [OK]"'#13#10 +
    '  SET count = count + 1'#13#10 +
    '  FIND "TODO"'#13#10 +
    'ENDWHILE'#13#10 +
    'PRINT "Updated: " + STR(count)';
end;

initialization
  RegisterPlaceableHighlighter(TSynTextScriptSyn);

end.
