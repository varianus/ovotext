{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

The Original Code is: SynHighlighterM3.pas, released 2000-11-23.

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

$Id: SynHighlighterM3.pas,v 1.12 2005/01/28 16:53:24 maelh Exp $

You may retrieve the latest version of this file at the SynEdit home page,
located at http://SynEdit.SourceForge.net

Known Issues:
-------------------------------------------------------------------------------}
{
@abstract(Provides a Modula-3 syntax highlighter for SynEdit)
@author(Martin Pley <synedit@pley.de>)
@created(January 2000, converted to SynEdit November 23, 2000)
@lastmod(2000-11-23)
The SynHighlighterM3 unit provides SynEdit with a Modula-3 (.m3) highlighter.
}
unit SynHighlighterM3;

{.$I synedit.inc}
  //SynDefines.inc is the synedit.inc from laz 1.2.0 synedit package source if it has changed
  //in newer version you might need to copy it again. REmeber to redclare the syn_lazarus define.
{$I SynDefines.inc}

interface

uses
  Graphics,
  SynEditTypes,
  SynEditHighlighter,
  LazEditTextAttributes,
  LazEditHighlighter,
  SynHighlighterHashEntries,
  Classes;

type
  TtkTokenKind = (tkComment, tkIdentifier, tkKey, tkNull, tkNumber, tkPragma,
    tkReserved, tkSpace, tkString, tkSymbol, tkUnknown, tkSyntaxError);

  TTokenRange = (trNone, trComment, trPragma);

  TRangeState = packed record
    case boolean of
      FALSE: (p: pointer);
      TRUE: (TokenRange: word; Level: word);
    end;

  TProcTableProc = procedure of object;

  TSynM3Syn = class(TSynCustomHighLighter)
  private type
    TSynM3Attribute = (
      attribComment,
      attribIdentifier,
      attribKey,
      attribNumber,
      attribPragma,
      attribReserved,
      attribSpace,
      attribString,
      attribSymbol,
      attribSyntaxError
    );
  private
    fProcTable: array[#0..#255] of TProcTableProc;
    Run: LongInt;
    fRange: TRangeState;
    fStringLen: integer;
    fToIdent: PChar;
    fTokenPos: integer;
    FTokenID: TtkTokenKind;
    fCommentAttri: TLazEditHighlighterAttributes;
    fIdentifierAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fNumberAttri: TLazEditHighlighterAttributes;
    fPragmaAttri: TLazEditHighlighterAttributes;
    fReservedAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    fSyntaxErrorAttri: TLazEditHighlighterAttributes;
    fKeywords: TSynHashEntryList;
    procedure SetAttribute(AnIndex: TSynM3Attribute; AValue: TLazEditHighlighterAttributes);
    procedure DoAddKeyword(AKeyword: string; AKind: integer);
    function IdentKind(MayBe: PChar): TtkTokenKind;
    function KeyComp(AKey: string): boolean;
    function KeyHash(ToHash: PChar): integer;
    procedure MakeMethodTables;
    procedure SymAsciiCharProc;
    procedure SymCommentHelpProc;
    procedure SymCRProc;
    procedure SymIdentProc;
    procedure SymLFProc;
    procedure SymNestedHelperProc(AOpenChar, ACloseChar: char);
    procedure SymNullProc;
    procedure SymNumberProc;
    procedure SymPragmaProc;
    procedure SymPragmaHelpProc;
    procedure SymRoundOpenProc;
    procedure SymSpaceProc;
    procedure SymStringProc;
    procedure SymSymbolProc;
    procedure SymUnknownProc;
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetInitialDefaultFileFilterMask: string; override;
  public
    class function GetLanguageName: string; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetRange: Pointer; override;
    function GetTokenID: TtkTokenKind;
   procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    function GetToken: String; override;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    function GetTokenPos: Integer; override;
    procedure Next; override;
    procedure ResetRange; override;
    procedure InitForScanningLine; override;
    procedure SetRange(Value: Pointer); override;
    function GetSampleSource :string; override;
  published
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read fCommentAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read fIdentifierAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read fNumberAttri write SetAttribute;
    property PragmaAttri: TLazEditHighlighterAttributes index attribPragma read fPragmaAttri write SetAttribute;
    property ReservedAttri: TLazEditHighlighterAttributes index attribReserved read fReservedAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
    property SyntaxErrorAttri: TLazEditHighlighterAttributes index attribSyntaxError read fSyntaxErrorAttri write SetAttribute;
  end;

implementation

uses
  SynEditStrConst, SynEditStrConstExtra;

var
  Identifiers: array[#0..#255] of ByteBool;
  mHashTable: array[#0..#255] of integer;

const
  Keywords: string =
    'AS,AND,ANY,ARRAY,BEGIN,BITS,BRANDED,BY,CASE,CONST,DIV,DO,ELSE,ELSIF,END,' +
    'EVAL,EXCEPT,EXCEPTION,EXIT,EXPORTS,FINALLY,FOR,FROM,GENERIC,IF,IMPORT,' +
    'IN,INTERFACE,LOCK,LOOP,METHODS,MOD,MODULE,NOT,OBJECT,OF,OR,OVERRIDES,' +
    'PROCEDURE,RAISE,RAISES,READONLY,RECORD,REF,REPEAT,RETURN,REVEAL,ROOT,' +
    'SET,THEN,TO,TRY,TYPE,TYPECASE,UNSAFE,UNTIL,UNTRACED,VALUE,VAR,WHILE,WITH';

  ReservedWords: string =
    'ABS,ADDRESS,ADR,ADRSIZE,BITSIZE,BOOLEAN,BYTESIZE,CARDINAL,CEILING,CHAR,' +
    'DEC,DISPOSE,FALSE,FIRST,FLOAT,FLOOR,INC,INTEGER,ISTYPE,LAST,LONGFLOAT,' +
    'LONGREAL,LOOPHOLE,MAX,MIN,MUTEX,NARROW,NEW,NIL,NULL,NUMBER,ORD,REAL,' +
    'REFANY,ROUND,SUBARRAY,TEXT,TRUE,TRUNC,TYPECODE,VAL';

procedure MakeIdentTable;
var
  I: Char;
begin
  FillChar(Identifiers, SizeOf(Identifiers), 0);
  for I := 'a' to 'z' do
    Identifiers[i] := TRUE;
  for I := 'A' to 'Z' do
    Identifiers[i] := TRUE;
  for I := '0' to '9' do
    Identifiers[i] := TRUE;
  Identifiers['_'] := TRUE;

  FillChar(mHashTable, SizeOf(mHashTable), 0);
  for I := 'a' to 'z' do
    mHashTable[I] := 1 + Ord(I) - Ord('a');
  for I := 'A' to 'Z' do
    mHashTable[I] := 1 + Ord(I) - Ord('A');
  mHashTable['_'] := 27;
  for I := '0' to '9' do
    mHashTable[I] := 28 + Ord(I) - Ord('0');
end;

procedure TSynM3Syn.DoAddKeyword(AKeyword: string; AKind: integer);
var
  HashValue: integer;
begin
  HashValue := KeyHash(PChar(AKeyword));
  fKeywords[HashValue] := TSynHashEntry.Create(AKeyword, AKind);
end;

function TSynM3Syn.IdentKind(MayBe: PChar): TtkTokenKind;
var
  Entry: TSynHashEntry;
begin
  fToIdent := MayBe;
  Entry := fKeywords[KeyHash(MayBe)];
  while Assigned(Entry) do begin
    if Entry.KeywordLen > fStringLen then
      break
    else if Entry.KeywordLen = fStringLen then
      if KeyComp(Entry.Keyword) then begin
        Result := TtkTokenKind(Entry.Kind);
        exit;
      end;
    Entry := Entry.Next;
  end;
  Result := tkIdentifier;
end;

function TSynM3Syn.KeyComp(AKey: string): boolean;
var
  i: integer;
  pKey1, pKey2: PChar;
begin
  pKey1 := fToIdent;
  // Note: fStringLen is always > 0 !
  pKey2 := pointer(aKey);
  for i := 1 to fStringLen do
  begin
    if pKey1^ <> pKey2^ then begin
      Result := FALSE;
      exit;
    end;
    Inc(pKey1);
    Inc(pKey2);
  end;
  Result := TRUE;
end;

function TSynM3Syn.KeyHash(ToHash: PChar): integer;
begin
  Result := 0;
  while Identifiers[ToHash^] do begin
{$IFOPT Q-}
    Result := 7 * Result + mHashTable[ToHash^];
{$ELSE}
    Result := (7 * Result + mHashTable[ToHash^]) and $FFFFFF;
{$ENDIF}
    Inc(ToHash);
  end;
  Result := Result and $FF; // 255
  fStringLen := ToHash - fToIdent;
end;

procedure TSynM3Syn.MakeMethodTables;
var
  I: char;
begin
  for I := #0 to #255 do
    case I of
      #39: fProcTable[I] := @SymAsciiCharProc;
      #13: fProcTable[I] := @SymCRProc;
      'A'..'Z', 'a'..'z', '_':
        fProcTable[I] := @SymIdentProc;
      #10: fProcTable[I] := @SymLFProc;
       #0: fProcTable[I] := @SymNullProc;
      '0'..'9':
        fProcTable[I] := @SymNumberProc;
      '(': fProcTable[I] := @SymRoundOpenProc;
      #1..#9, #11, #12, #14..#32:
        fProcTable[I] := @SymSpaceProc;
      '{','}','|','!', #35..#38, #42..#47, #58, #59, #61..#64, #91..#94, ')':
        fProcTable[I] := @SymSymbolProc;
      '<' : fProcTable[I]:= @SymPragmaProc;
      #34: fProcTable[I] := @SymStringProc;
    else
      fProcTable[I] := @SymUnknownProc;
    end;
end;

procedure TSynM3Syn.SetAttribute(AnIndex: TSynM3Attribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment: fCommentAttri.Assign(AValue);
    attribIdentifier: fIdentifierAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribNumber: fNumberAttri.Assign(AValue);
    attribPragma: fPragmaAttri.Assign(AValue);
    attribReserved: fReservedAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
    attribSyntaxError: fSyntaxErrorAttri.Assign(AValue);
  end;
end;

constructor TSynM3Syn.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  fKeywords := TSynHashEntryList.Create;
  fCommentAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrComment);
  fCommentAttri.Style:= [fsItalic];
  AddAttribute(fCommentAttri);
  fIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(fIdentifierAttri);
  fKeyAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrKey);
  fKeyAttri.Style:= [fsBold];
  AddAttribute(fKeyAttri);
  fNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  AddAttribute(fNumberAttri);
  fPragmaAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrPreprocessor);
  fPragmaAttri.Style:= [fsBold];
  AddAttribute(fPragmaAttri);
  fReservedAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  AddAttribute(fReservedAttri);
  fSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(fSpaceAttri);
  fStringAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrString);
  AddAttribute(fStringAttri);
  fSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  AddAttribute(fSymbolAttri);
  fSyntaxErrorAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSyntaxError);
  fSyntaxErrorAttri.Foreground := clRed;
  AddAttribute(fSyntaxErrorAttri);
  SetAttributesOnChange(@DefHighlightChange);

  MakeMethodTables;
  EnumerateKeywords(Ord(tkKey), Keywords, IdentChars, @DoAddKeyword);
  EnumerateKeywords(Ord(tkReserved), ReservedWords, IdentChars, @DoAddKeyword);
end;

destructor TSynM3Syn.Destroy;
begin
  fKeywords.Free;
  inherited Destroy;
end;

procedure TSynM3Syn.SymAsciiCharProc;
begin
  fTokenID := tkString;
  Inc(Run);
  while not (LinePtr[Run] in [#0, #10, #13]) do begin
    case LinePtr[Run] of
      '\': if LinePtr[Run + 1] = #39 then
             Inc(Run);
      #39: begin
             Inc(Run);
             if LinePtr[Run] <> #39 then
               break;
           end;
    end;
    Inc(Run);
  end;
end;

procedure TSynM3Syn.SymCommentHelpProc;
begin
  fTokenID := tkComment;
  SymNestedHelperProc('(', ')');
end;

procedure TSynM3Syn.SymCRProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
  if LinePtr[Run] = #10 then
    Inc(Run);
end;

procedure TSynM3Syn.SymIdentProc;
begin
  fTokenID := IdentKind(LinePtr + Run);
  Inc(Run, fStringLen);
  while Identifiers[LinePtr[Run]] do
    Inc(Run);
end;

procedure TSynM3Syn.SymLFProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
end;

procedure TSynM3Syn.SymNestedHelperProc(AOpenChar, ACloseChar: char);
begin
  case LinePtr[Run] of
     #0: SymNullProc;
    #10: SymLFProc;
    #13: SymCRProc;
  else
    repeat
      if LinePtr[Run]= AOpenChar then begin
        Inc(Run);
        if LinePtr[Run] = '*' then begin
          Inc(Run);
          Inc(fRange.Level);
        end;
      end else if LinePtr[Run] = '*' then begin
        Inc(Run);
        if LinePtr[Run] = ACloseChar then begin
          Inc(Run);
          if fRange.Level > 0 then
            Dec(fRange.Level);
          if fRange.Level = 0 then begin
            fRange.TokenRange := Ord(trNone);
            break
          end;
        end;
      end else
        Inc(Run);
    until LinePtr[Run] in [#0, #10, #13];
  end;
end;

procedure TSynM3Syn.SymNullProc;
begin
  fTokenID := tkNull;
end;

procedure TSynM3Syn.SymNumberProc;
const
  Digits: array[0..15] of char = '0123456789abcdef';
var
  BasedNumber: boolean;
  i, MaxDigit: integer;
  ValidDigits: TSynIdentChars;
begin
  fTokenID := tkNumber;
  BasedNumber := FALSE;
  MaxDigit := 9;
  // skip leading zeros, but they can be numbers too
  while LinePtr[Run] = '0' do
    Inc(Run);
  if not Identifiers[LinePtr[Run]] then
    exit;
  // check for numbers with a base prefix
  if (LinePtr[Run] in ['2'..'9']) and (LinePtr[Run + 1] = '_') then begin
    BasedNumber := TRUE;
    MaxDigit := Ord(LinePtr[Run]) - Ord('0') - 1;
    Inc(Run, 2);
  end else if (LinePtr[Run] ='1') and (LinePtr[Run + 1] in ['0'..'6'])
    and (LinePtr[Run + 2] = '_')
  then begin
    BasedNumber := TRUE;
    MaxDigit := 10 + Ord(LinePtr[Run + 1]) - Ord('0') - 1;
    Inc(Run, 3);
  end;
  if BasedNumber then begin
    ValidDigits := [];
    i := MaxDigit;
    while i >= 10 do begin
      Include(ValidDigits, Digits[i]);
      Include(ValidDigits, UpCase(Digits[i]));
      Dec(i);
    end;
    while i >= 0 do begin
      Include(ValidDigits, Digits[i]);
      Dec(i);
    end;
    // advance over all valid digits, but at least one has to be there
    if LinePtr[Run] in ValidDigits then begin
      repeat
        Inc(Run);
      until not (LinePtr[Run] in ValidDigits);
    end else
      fTokenID := tkSyntaxError;
  end else begin
    // "normal" numbers
    repeat
      Inc(Run);
    until not (LinePtr[Run] in ['0'..'9']);
    // can include a decimal point and an exponent
    if LinePtr[Run] = '.' then begin
      Inc(Run);
      if LinePtr[Run] in ['0'..'9'] then begin
        repeat
          Inc(Run);
        until not (LinePtr[Run] in ['0'..'9']);
      end else
        fTokenID := tkSyntaxError; // must be a number after the '.'
    end;
    // can include an exponent
    if LinePtr[Run] in ['d', 'D', 'e', 'E', 'x', 'X'] then begin
      Inc(Run);
      if LinePtr[Run] in ['+', '-'] then
        Inc(Run);
      if LinePtr[Run] in ['0'..'9'] then begin
        repeat
          Inc(Run);
        until not (LinePtr[Run] in ['0'..'9']);
      end else // exponent must include a number
        fTokenID := tkSyntaxError;
    end;
  end;
  // it's a syntax error if there are any Identifier chars left
  if Identifiers[LinePtr[Run]] then begin
    fTokenID := tkSyntaxError;
    repeat
      Inc(Run);
    until not Identifiers[LinePtr[Run]];
  end;
end;

procedure TSynM3Syn.SymPragmaProc;
begin
  Inc(Run);
  if LinePtr[Run] = '*' then begin
    Inc(Run);
    fRange.TokenRange := Ord(trPragma);
    Inc(fRange.Level);
    if LinePtr[Run] in [#0, #10, #13] then
      fTokenID := tkPragma
    else
      SymPragmaHelpProc;
  end else
    fTokenID := tkSymbol;
end;

procedure TSynM3Syn.SymPragmaHelpProc;
begin
  fTokenID := tkPragma;
  SymNestedHelperProc('<', '>');
end;

procedure TSynM3Syn.SymRoundOpenProc;
begin
  Inc(Run);
  if LinePtr[Run] = '*' then begin
    Inc(Run);
    fRange.TokenRange := Ord(trComment);
    Inc(fRange.Level);
    if LinePtr[Run] in [#0, #10, #13] then
      fTokenID := tkComment
    else
      SymCommentHelpProc;
  end else begin
    fTokenID := tkSymbol;
    if LinePtr[Run] = '.' then
      Inc(Run);
  end;
end;

procedure TSynM3Syn.SymSpaceProc;
begin
  fTokenID := tkSpace;
  repeat
    Inc(Run);
  until (LinePtr[Run] > #32) or (LinePtr[Run] in [#0, #10, #13]);
end;

procedure TSynM3Syn.SymStringProc;
begin
  fTokenID := tkString;
  Inc(Run);
  while not (LinePtr[Run] in [#0, #10, #13]) do begin
    case LinePtr[Run] of
      #34: begin
             Inc(Run);
             break;
           end;
      '\': if LinePtr[Run + 1] in [#34, '\'] then
             Inc(Run);
    end;
    Inc(Run);
  end;
end;

procedure TSynM3Syn.SymSymbolProc;
begin
  Inc(Run);
  fTokenID := tkSymbol;
end;

procedure TSynM3Syn.SymUnknownProc;
begin
  inc(Run);
  fTokenID := tkUnknown;
end;

procedure TSynM3Syn.Next;
begin
  fTokenPos := Run;
  case TTokenRange(fRange.TokenRange) of
    trComment: SymCommentHelpProc;
    trPragma: SymPragmaHelpProc;
  else
    fProcTable[LinePtr[Run]];
  end;
end;

function TSynM3Syn.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkComment: Result := tcComment;
    tkIdentifier: Result := tcIdentifier;
    tkKey,
    tkReserved: Result := tcKeyword;
    tkNumber: Result := tcNumber;
    tkPragma: Result := tcDirective;
    tkSpace: Result := tcWhiteSpace;
    tkString: Result := tcString;
    tkSymbol: Result := tcSymbol;
    tkSyntaxError: Result := tcError;
  else
    Result := tcUnknown;
  end;
end;

function TSynM3Syn.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment: Result := fCommentAttri;
    tcIdentifier: Result := fIdentifierAttri;
    tcKeyword: Result := fKeyAttri;
    tcString: Result := fStringAttri;
    tcWhiteSpace: Result := fSpaceAttri;
    tcSymbol: Result := fSymbolAttri;
  else
    Result := nil;
  end;
end;

function TSynM3Syn.GetEol: Boolean;
begin
  Result := fTokenId = tkNull;
end;

function TSynM3Syn.GetIdentChars: TSynIdentChars;
begin
  Result := TSynValidStringChars;
end;

function TSynM3Syn.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterModula3;
end;

class function TSynM3Syn.GetLanguageName: string;
begin
  Result := SYNS_LangModula3;
end;

function TSynM3Syn.GetRange :Pointer;
begin
  result := fRange.p;
end;

function TSynM3Syn.GetToken :String;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, LinePtr + fTokenPos, Len);
end;

function TSynM3Syn.GetTokenAttribute: TLazEditTextAttribute;
begin
  case fTokenID of
    tkComment: Result := fCommentAttri;
    tkIdentifier: Result := fIdentifierAttri;
    tkKey: Result := fKeyAttri;
    tkNumber: Result := fNumberAttri;
    tkPragma: Result:= fPragmaAttri;
    tkReserved: Result := fReservedAttri;
    tkSpace: Result := fSpaceAttri;
    tkString: Result := fStringAttri;
    tkSymbol: Result := fSymbolAttri;
    tkSyntaxError: Result := fSyntaxErrorAttri;
    tkUnknown: Result := fIdentifierAttri;
  else
    Result := nil;
  end;
end;

function TSynM3Syn.GetTokenID: TtkTokenKind;
begin
  Result := fTokenId;
end;

procedure TSynM3Syn.GetTokenEx(out TokenStart :PChar; out TokenLength :integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart  := LinePtr + fTokenPos;
end;

function TSynM3Syn.GetTokenKind: integer;
begin
  Result := Ord(fTokenId);
end;

function TSynM3Syn.GetTokenPos :Integer;
begin
  Result := fTokenPos;
end;

procedure TSynM3Syn.ResetRange;
begin
  fRange.p := nil;
end;

procedure TSynM3Syn.InitForScanningLine;
begin
  inherited;
  Run := 0;
  Next;
end;

procedure TSynM3Syn.SetRange(Value :Pointer);
begin
  fRange.p := Value;
end;

function TSynM3Syn.GetSampleSource :string;
begin

  Result:='INTERFACE Shape;'+LineEnding+
          '   TYPE'+LineEnding+
          '      T <: Public;'+LineEnding+
          '      Public = ROOT OBJECT'+LineEnding+
          '         METHODS'+LineEnding+
          '            draw();'+LineEnding+
          '            moveTo(newx: INTEGER; newy: INTEGER);'+LineEnding+
          '            rMoveTo(deltax: INTEGER; deltay: INTEGER);'+LineEnding+
          '            getX(): INTEGER;'+LineEnding+
          '            getY(): INTEGER;'+LineEnding+
          '      END;'+LineEnding+
          'END Shape.'+LineEnding+LineEnding+
          '-------------------------------------------------------------------------------------------------------------'+LineEnding+
          '-------------------------------------------------------------------------------------------------------------'+LineEnding+
          '-------------------------------------------------------------------------------------------------------------'+LineEnding+LineEnding+
          'MODULE Shape;'+LineEnding+LineEnding+
          '   REVEAL'+LineEnding+
          '      T = Public BRANDED OBJECT'+LineEnding+
          '         x: INTEGER;'+LineEnding+
          '         y: INTEGER;'+LineEnding+
          '         METHODS'+LineEnding+
          '            setX(newx: INTEGER) := SetX;'+LineEnding+
          '            setY(newy: INTEGER) := SetY;'+LineEnding+
          '         OVERRIDES'+LineEnding+
          '            moveTo := MoveTo;'+LineEnding+
          '            rMoveTo := RMoveTo;'+LineEnding+
          '            getX := GetX;'+LineEnding+
          '            getY := GetY;'+LineEnding+
          '      END;'+LineEnding+LineEnding+
          '   (* accessors for x & y *)'+LineEnding+
          '   PROCEDURE GetX(self: T): INTEGER ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      RETURN self.x;'+LineEnding+
          '   END GetX;'+LineEnding+LineEnding+
          '   PROCEDURE GetY(self: T): INTEGER ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      RETURN self.y;'+LineEnding+
          '   END GetY;'+LineEnding+LineEnding+
          '   PROCEDURE SetX(self: T; newx: INTEGER) ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      self.x := newx;'+LineEnding+
          '   END SetX;'+LineEnding+LineEnding+
          '   PROCEDURE SetY(self: T; newy: INTEGER) ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      self.y := newy;'+LineEnding+
          '   END SetY;'+LineEnding+LineEnding+
          '   (* move the shape position *)'+LineEnding+
          '   PROCEDURE MoveTo(self: T; newx: INTEGER; newy: INTEGER) ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      self.setX(newx);'+LineEnding+
          '      self.setY(newy);'+LineEnding+
          '   END MoveTo;'+LineEnding+LineEnding+
          '   PROCEDURE RMoveTo(self: T; deltax: INTEGER; deltay: INTEGER) ='+LineEnding+
          '   BEGIN'+LineEnding+
          '      self.moveTo(self.getX() + deltax, self.getY() + deltay);'+LineEnding+
          '   END RMoveTo;'+LineEnding+LineEnding+
          'BEGIN'+LineEnding+
          'END Shape.'+LineEnding;
end;

initialization
  MakeIdentTable;
  RegisterPlaceableHighlighter(TSynM3Syn);

end.
