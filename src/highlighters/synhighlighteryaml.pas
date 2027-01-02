{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

Code template generated with SynGen.
The original code is: SynGen\yaml.pas, released 2008-06-13.
Description: YAML Syntax Parser/Highlighter
The initial author of this file is Kiriakos.
Copyright (c) 2008, all rights reserved.

Contributors to the SynEdit and mwEdit projects are listed in the
Contributors.txt file.

Alternatively, the contents of this file may be used under the terms of the
GNU General Public License Version 2 or later (the "GPL"), in which case
the provisions of the GPL are applicable instead of those above.
If you wish to allow use of your version of this file only under the terms
of the GPL and not to allow others to use your version of this file
under the MPL, indicate your decision by deleting the provisions above and
replace them with the notice and other provisions required by the GPL.
If you do not delete the provisions above, a recipient may use your version
of this file under either the MPL or the GPL.

$Id: $

You may retrieve the latest version of this file at the SynEdit home page,
located at http://SynEdit.SourceForge.net

-------------------------------------------------------------------------------}

unit SynHighlighterYAML;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, Graphics, SynEditHighlighter,
  LazEditTextAttributes, LazEditHighlighter, SynEditTypes;

const
  rsUnknown = 0;
  rsValue = 1;
  rsLiteralStart = 2;
  rsLiteral = 3;
  rsString1 = 4;
  rsString2 = 5;
  rsDirective = 6;
  rsDocDelimiter = 7;

type
  TtkTokenKind = (
    tkComment,
    tkDocDelimiter,
    tkKey,
    tkNull,
    tkNumericValue,
    tkSpace,
    tkSymbol,
    tkTag,
    tkLiteral,
    tkString,
    tkAnchor,
    tkDirective,
    tkUnknown
    );

type

  { TSynYAMLSyn }

  TSynYAMLSyn = class(TSynCustomHighlighter)
  private
  type
    TSynYAMLAttribute = (
      attribComment,
      attribDocDelimiter,
      attribKey,
      attribNumericValue,
      attribSpace,
      attribSymbol,
      attribTag,
      attribTextValue,
      attribString,
      attribDirective,
      attribAnchor,
      attribError
    );
  private
    Run: longint;
    fRange: longword;
    fLineLen: integer;
    fTokenPos: integer;
    fTokenID: TtkTokenKind;
    fCommentAttri: TLazEditHighlighterAttributes;
    fDocDelimiterAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fNumericValueAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    fTagAttri: TLazEditHighlighterAttributes;
    fTextValueAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fDirectiveAttri: TLazEditHighlighterAttributes;
    fAnchorAttri: TLazEditHighlighterAttributes;
    fErrorAttri: TLazEditHighlighterAttributes;
    fTempSpaceAttri: TLazEditHighlighterAttributes;
    procedure SetAttribute(AnIndex: TSynYAMLAttribute; AValue: TLazEditHighlighterAttributes);
    procedure KeyProc;
    procedure LiteralProc;
    procedure LiteralMarkProc;
    procedure FoldedLiteralMarkProc;
    procedure ValueProc;
    procedure StringProc1;
    procedure StringProc2;
    procedure UnknownProc;
    procedure NullProc;
    procedure SpaceProc;
    procedure CRProc;
    procedure LFProc;
    procedure ListItemProc;
    procedure TagProc;
    procedure CommentProc;
    procedure DirectiveProc;
    procedure AnchorProc;
    procedure DocDelimiterProc;
  protected
    function IsLineEnd(ARun: integer): boolean;
    function GetSampleSource: string; override;
    function GetInitialDefaultFileFilterMask: string; override;
    function GetIdentChars: TSynIdentChars; override;
    procedure InitForScanningLine; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    class function GetLanguageName: string; override;
    function GetRange: Pointer; override;
    procedure ResetRange; override;
    procedure SetRange(Value: Pointer); override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: boolean; override;
    function GetTokenID: TtkTokenKind;

    function GetToken: string; override;
    function GetTokenPos: integer; override;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;

    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    procedure Next; override;
  published
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read fCommentAttri write SetAttribute;
    property DocDelimiterAttri: TLazEditHighlighterAttributes index attribDocDelimiter read fDocDelimiterAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property NumericValueAttri: TLazEditHighlighterAttributes index attribNumericValue read fNumericValueAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
    property TagAttri: TLazEditHighlighterAttributes index attribTag read fTagAttri write SetAttribute;
    property TextValueAttri: TLazEditHighlighterAttributes index attribTextValue read fTextValueAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property DirectiveAttri: TLazEditHighlighterAttributes index attribDirective read fDirectiveAttri write SetAttribute;
    property AnchorAttri: TLazEditHighlighterAttributes index attribAnchor read fAnchorAttri write SetAttribute;
    property ErrorAttri: TLazEditHighlighterAttributes index attribError read fErrorAttri write SetAttribute;
  end;

const
  SYNS_XML_LangYAML = 'YAML';
  SYNS_XML_AttrAnchor = 'Anchor';
  SYNS_XML_AttrDelimiter = 'Delimiter';
  SYNS_XML_AttrTag = 'Tag';

resourcestring
  SYNS_FilterYAML = 'YAML files (*.yaml;*.yml)|*.yaml;*.yml';
  SYNS_AttrAnchor = 'Anchor';
  SYNS_AttrDelimiter = 'Delimiter';
  SYNS_AttrTag = 'Tag';

implementation

uses
  Math, SynEditStrConst;

function StrIsLeft(AText, ALeft: PChar): boolean;
begin
  while (ALeft^ <> #0) and (AText^ <> #0) and (ALeft^ = AText^) do
  begin
    Inc(ALeft);
    Inc(AText);
  end;
  Result := ALeft^ = #0;
end;

function CalcIndent(P: PChar; TabWidth: integer = 4): integer;
begin
  Result := 0;
  while P^ <> #0 do
  begin
    if P^ = #9 then
      Inc(Result, TabWidth)
    else if P^ = ' ' then
      Inc(Result)
    else
      Break;
    Inc(P);
  end;
end;

procedure TSynYAMLSyn.SetAttribute(AnIndex: TSynYAMLAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment: fCommentAttri.Assign(AValue);
    attribDocDelimiter: fDocDelimiterAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribNumericValue: fNumericValueAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
    attribTag: fTagAttri.Assign(AValue);
    attribTextValue: fTextValueAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribDirective: fDirectiveAttri.Assign(AValue);
    attribAnchor: fAnchorAttri.Assign(AValue);
    attribError: fErrorAttri.Assign(AValue);
  end;
end;

function TSynYAMLSyn.IsLineEnd(ARun: integer): boolean;
begin
  Result := LinePtr[ARun] in [#0, #10, #13];
end;

procedure TSynYAMLSyn.SpaceProc;
begin
  Inc(Run);
  fTokenID := tkSpace;
  while (LinePtr[Run] <= #32) and not IsLineEnd(Run) do Inc(Run);
end;

procedure TSynYAMLSyn.StringProc1;
begin
  fTokenID := tkString;
  while not IsLineEnd(Run) do
  begin
    if LinePtr[Run] = '"' then
    begin
      Inc(Run);
      LongRec(fRange).Lo := rsUnknown;
      Exit;
    end;
    if LinePtr[Run] = '\' then
      if LinePtr[Run + 1] = '"' then
        Inc(Run);
    Inc(Run);
  end;
  LongRec(fRange).Lo := rsString1;
end;

procedure TSynYAMLSyn.StringProc2;
begin
  fTokenID := tkString;
  while not IsLineEnd(Run) do
  begin
    if LinePtr[Run] = '''' then
    begin
      Inc(Run);
      if LinePtr[Run] <> '''' then
      begin
        LongRec(fRange).Lo := rsUnknown;
        Exit;
      end;
    end;
    Inc(Run);
  end;
  LongRec(fRange).Lo := rsString2;
end;

procedure TSynYAMLSyn.TagProc;
begin
  while not (IsLineEnd(Run) or (LinePtr[Run] <= #32)) do
    Inc(Run);
  fTokenID := tkTag;
end;

procedure TSynYAMLSyn.NullProc;
begin
  fTokenID := tkNull;
  Inc(Run);
end;

procedure TSynYAMLSyn.CRProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
  if LinePtr[Run] = #10 then
    Inc(Run);
end;

destructor TSynYAMLSyn.Destroy;
begin
  fTempSpaceAttri.Free;
  inherited Destroy;
end;

procedure TSynYAMLSyn.DirectiveProc;
begin
  fTokenID := tkDirective;
  while not IsLineEnd(Run) do
    Inc(Run);
  LongRec(fRange).Lo := rsUnknown;
end;

procedure TSynYAMLSyn.DocDelimiterProc;
begin
  fTokenID := tkDocDelimiter;
  while not IsLineEnd(Run) do
    Inc(Run);
end;

procedure TSynYAMLSyn.InitForScanningLine;
const
  sDocStart: PChar = '---';
  sDocEnd: PChar = '...';
var
  NewIndent: integer;
begin
  inherited;
  Run      := 0;
  fLineLen := StrLen(LinePtr);
  NewIndent := CalcIndent(LinePtr);

  if LongRec(fRange).Lo = rsDocDelimiter then
    LongRec(fRange).Lo := rsUnknown;

  if LinePtr^ = '%' then
  begin
    LongRec(fRange).Lo := rsDirective;
    LongRec(fRange).Hi := NewIndent;
  end
  else if StrIsLeft(LinePtr, sDocStart) or StrIsLeft(LinePtr, sDocEnd) then
  begin
    LongRec(fRange).Lo := rsDocDelimiter;
    LongRec(fRange).Hi := NewIndent;
  end
  else if (LongRec(fRange).Lo = rsLiteralStart) then
  begin
    LongRec(fRange).Lo := rsLiteral;
    LongRec(fRange).Hi := NewIndent;
  end
  else if (LongRec(fRange).Lo = rsLiteral) then
  begin
    if (LongRec(fRange).Hi > NewIndent) then
    begin
      LongRec(fRange).Lo := rsUnknown;
      LongRec(fRange).Hi := NewIndent;
    end
    else
      LongRec(fRange).Hi := Min(LongRec(fRange).Hi, NewIndent);
  end
  else
  begin
    if not (LongRec(fRange).Lo in [rsString1, rsString2]) then
      LongRec(fRange).Lo := rsUnknown;
    LongRec(fRange).Hi   := NewIndent;
  end;
  Next;
end;

procedure TSynYAMLSyn.FoldedLiteralMarkProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
  LongRec(fRange).Lo := rsLiteralStart;
end;

procedure TSynYAMLSyn.LFProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
end;

procedure TSynYAMLSyn.ListItemProc;
begin
  Inc(Run);
  if CharInSet(LinePtr[Run], [' ', #0, #13, #10]) then
  begin
    fTokenID := tkSymbol;
    LongRec(fRange).Lo := rsUnknown;
  end
  else
    Next;
end;

procedure TSynYAMLSyn.LiteralMarkProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
  if LinePtr[Run] = '+' then
    Inc(Run)
  else
    while CharInSet(LinePtr[Run], ['0'..'9']) do
      Inc(Run);
  LongRec(fRange).Lo := rsLiteralStart;
end;

procedure TSynYAMLSyn.LiteralProc;
begin
  fTokenID := tkLiteral;
  while (not IsLineEnd(Run)) and (LinePtr[Run] <> '#') do
    Inc(Run);
end;

procedure TSynYAMLSyn.AnchorProc;
begin
  while not (IsLineEnd(Run) or (LinePtr[Run] <= #32)) do
    Inc(Run);
  fTokenID := tkAnchor;
end;

procedure TSynYAMLSyn.CommentProc;
begin
  fTokenID := tkComment;
  while not IsLineEnd(Run) do
    Inc(Run);
end;

constructor TSynYAMLSyn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  fCommentAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrComment, SYNS_XML_AttrComment);
  fCommentAttri.Foreground := clGray;
  fCommentAttri.Style := [fsItalic];
  AddAttribute(fCommentAttri);

  fDocDelimiterAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrDelimiter, SYNS_XML_AttrDelimiter);
  fDocDelimiterAttri.Style := [fsBold];
  fDocDelimiterAttri.Foreground := clGray;
  fDocDelimiterAttri.Background := clSilver;
  AddAttribute(fDocDelimiterAttri);

  fKeyAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrKey, SYNS_XML_AttrKey);
  fKeyAttri.Style := [fsBold];
  fKeyAttri.Foreground := clGreen;
  AddAttribute(fKeyAttri);

  fNumericValueAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrNumber, SYNS_XML_AttrNumber);
  fNumericValueAttri.Foreground := clPurple;
  AddAttribute(fNumericValueAttri);

  fSpaceAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrSpace, SYNS_XML_AttrSpace);
  AddAttribute(fSpaceAttri);

  fSymbolAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrSymbol, SYNS_XML_AttrSymbol);
  fSymbolAttri.Style := [fsBold];
  fSymbolAttri.Foreground := clBlue;
  AddAttribute(fSymbolAttri);

  fTagAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrTag, SYNS_XML_AttrTag);
  fTagAttri.Foreground := clNavy;
  fTagAttri.Style := [fsBold];
  AddAttribute(fTagAttri);

  fTextValueAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrText, SYNS_XML_AttrText);
  AddAttribute(fTextValueAttri);

  fStringAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrString, SYNS_XML_AttrString);
  fStringAttri.Foreground := clBlue;
  AddAttribute(fStringAttri);

  fDirectiveAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrDirective, SYNS_XML_AttrDirective);
  fDirectiveAttri.Foreground := clTeal;
  AddAttribute(fDirectiveAttri);

  fAnchorAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrAnchor, SYNS_XML_AttrAnchor);
  fAnchorAttri.Foreground := clMaroon;
  fAnchorAttri.Style := [fsBold];
  AddAttribute(fAnchorAttri);

  fErrorAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrSyntaxError, SYNS_XML_AttrSyntaxError);
  fErrorAttri.Foreground := clRed;
  AddAttribute(fErrorAttri);

  SetAttributesOnChange(@DefHighlightChange);
  fRange := 0;

  // for coloring doc comment background
  fTempSpaceAttri := TLazEditHighlighterAttributes.Create({$IFDEF FPC} @{$ENDIF}SYNS_AttrSpace, SYNS_XML_AttrSpace);
end;

procedure TSynYAMLSyn.KeyProc;
begin
  fTokenID := tkLiteral;
  LongRec(fRange).Lo := rsValue;
  while not IsLineEnd(Run) do if (LinePtr[Run] = ':') and (CharInSet(LinePtr[Run + 1], [' ', #0, #13, #10])) then
    begin
      Inc(Run);
      if LinePtr[Run] = ' ' then
        Inc(Run);
      fTokenID := tkKey;
      Break;
    end
    else
      Inc(Run);
end;

procedure TSynYAMLSyn.UnknownProc;
begin
  Inc(Run);
  while LinePtr[Run] in [#128..#191] do
    Inc(Run);
  fTokenID := tkUnknown;
end;

procedure TSynYAMLSyn.ValueProc;
var
  Val: string;
  Start: integer;
  FloatVal: extended;
begin
  Start    := Run;
  fTokenID := tkLiteral;
  while (not IsLineEnd(Run)) and (LinePtr[Run] <> '#') do
    Inc(Run);
  SetString(Val, LinePtr + Start, Run - Start);
  if TryStrToFloat(Trim(Val), FloatVal) then
    fTokenID := tkNumericValue;
end;

procedure TSynYAMLSyn.Next;
begin
  fTokenPos := Run;

  case LongRec(fRange).Lo of
    rsDirective: DirectiveProc;
    rsString1:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        else
          StringProc1;
      end;
    rsString2:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        else
          StringProc2;
      end;
    rsDocDelimiter:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        else
          DocDelimiterProc;
      end;
    rsLiteralStart:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        '#': CommentProc;
        else
          UnknownProc;
      end;
    rsLiteral:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        '#': CommentProc;
        else
          LiteralProc;
      end;
    rsValue:
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        '#': CommentProc;
        '|': LiteralMarkProc;
        '>': FoldedLiteralMarkProc;
        '-': ListItemProc;
        '&', '*': AnchorProc;
        '"':
        begin
          Inc(Run);
          StringProc1;
        end;
        '''':
        begin
          Inc(Run);
          StringProc2;
        end;
        #1..#9, #11, #12, #14..#32: SpaceProc;
        else
          ValueProc;
      end;
    else
      case LinePtr[Run] of
        #0: NullProc;
        #10: LFProc;
        #13: CRProc;
        '#': CommentProc;
        '-': ListItemProc;
        '!': TagProc;
        '"':
        begin
          Inc(Run);
          StringProc1;
        end;
        '''':
        begin
          Inc(Run);
          StringProc2;
        end;
        #1..#9, #11, #12, #14..#32: SpaceProc;
        else
          KeyProc;
      end;
  end;
end;

function TSynYAMLSyn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment: Result := fCommentAttri;
    tcHeader: Result  := fDocDelimiterAttri;
    tcKeyword: Result := fKeyAttri;
    tcNumber: Result  := fNumericValueAttri;
    tcWhiteSpace:
    begin
      fTempSpaceAttri.Assign(fSpaceAttri);
      if LongRec(fRange).Lo = rsDocDelimiter then
        fTempSpaceAttri.Background := fDocDelimiterAttri.Background;
      Result := fTempSpaceAttri;
    end;
    tcSymbol: Result     := fSymbolAttri;
    tcDirective: Result  := fDirectiveAttri;
    tcIdentifier: Result := fTextValueAttri;
    tcString: Result     := fStringAttri;
    tcVariable: Result   := fAnchorAttri;
    tcError: Result      := fErrorAttri;
    else
      Result := nil;
  end;
end;

function TSynYAMLSyn.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkComment: Result := tcComment;
    tkDocDelimiter: Result := tcHeader;
    tkKey: Result     := tcKeyword;
    tkNumericValue: Result := tcNumber;
    tkSpace: Result   := tcWhiteSpace;
    tkSymbol: Result  := tcSymbol;
    tkTag, tkDirective: Result := tcDirective;
    tkLiteral: Result := tcIdentifier;
    tkString: Result  := tcString;
    tkAnchor: Result  := tcVariable;
    tkUnknown: Result := tcError;
    else
      Result := tcUnknown;
  end;
end;

function TSynYAMLSyn.GetEol: boolean;
begin
  Result := Run = fLineLen + 1;
end;

function TSynYAMLSyn.GetTokenID: TtkTokenKind;
begin
  Result := fTokenID;
end;

function TSynYAMLSyn.GetToken: string;
var
  Len: longint;
begin
  Len := Run - fTokenPos;
  SetString(Result, (LinePtr + fTokenPos), Len);
end;

function TSynYAMLSyn.GetTokenPos: integer;
begin
  Result := fTokenPos;
end;

procedure TSynYAMLSyn.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart  := LinePtr + fTokenPos;
end;

function TSynYAMLSyn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case GetTokenID of
    tkComment: Result := fCommentAttri;
    tkDocDelimiter: Result := fDocDelimiterAttri;
    tkKey: Result     := fKeyAttri;
    tkNumericValue: Result := fNumericValueAttri;
    tkSpace: Result   := fSpaceAttri;
    tkSymbol: Result  := fSymbolAttri;
    tkTag: Result     := fTagAttri;
    tkLiteral: Result := fTextValueAttri;
    tkString: Result  := fStringAttri;
    tkDirective: Result := fDirectiveAttri;
    tkAnchor: Result  := fAnchorAttri;
    tkUnknown: Result := fErrorAttri;
    else
      Result := nil;
  end;
end;

function TSynYAMLSyn.GetTokenKind: integer;
begin
  Result := Ord(fTokenID);
end;

function TSynYAMLSyn.GetSampleSource: string;
begin
  Result :=
    '---'#13#10 +
    'receipt:    Oz-Ware Purchase Invoice'#13#10 +
    'date:        2007-08-06'#13#10 +
    'customer:'#13#10 +
    '    given:   Dorothy'#13#10 +
    '    family:  Gale'#13#10 +
    #13#10 +
    'items:'#13#10 +
    '    - part_no:   A4786'#13#10 +
    '      descrip:   !!str Water Bucket (Filled)'#13#10 +
    '      price:     1.47'#13#10 +
    '      quantity:  4'#13#10 +
    #13#10 +
    '    - part_no:   E1628'#13#10 +
    '      descrip:   "High Heeled \"Ruby\" Slippers"'#13#10 +
    '      price:     100.27'#13#10 +
    '      quantity:  1'#13#10 +
    #13#10 +
    'bill-to:  &id001'#13#10 +
    '    street: |'#13#10 +
    '            123 Tornado Alley'#13#10 +
    '            Suite 16'#13#10 +
    '    city:   East Westville'#13#10 +
    '    state:  KS'#13#10 +
    #13#10 +
    'ship-to:  *id001'#13#10 +
    #13#10 +
    'specialDelivery:  >'#13#10 +
    '    Follow the Yellow Brick'#13#10 +
    '    Road to the Emerald City.'#13#10 +
    '...';
end;

function TSynYAMLSyn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterYAML;
end;

function TSynYAMLSyn.GetIdentChars: TSynIdentChars;
begin
  Result := ['_', '0'..'9', 'a'..'z', 'A'..'Z'];
end;

class function TSynYAMLSyn.GetLanguageName: string;
begin
  Result := SYNS_XML_LangYAML;
end;

procedure TSynYAMLSyn.ResetRange;
begin
  fRange := 0;
end;

procedure TSynYAMLSyn.SetRange(Value: Pointer);
begin
  {$PUSH}
  {$HINTS OFF}
  {$WARNINGS OFF}
  fRange := longword(PtrUInt(Value));
  {$POP}
end;

function TSynYAMLSyn.GetRange: Pointer;
begin
  {$PUSH}
  {$HINTS OFF}
  Result := Pointer(PtrUInt(fRange));
  {$POP}
end;

initialization
  RegisterPlaceableHighlighter(TSynYAMLSyn);

end.
