{-------------------------------------------------------------------------------
The contents of this file are subject to the Mozilla Public License
Version 1.1 (the "License"); you may not use this file except in compliance
with the License. You may obtain a copy of the License at
http://www.mozilla.org/MPL/

Software distributed under the License is distributed on an "AS IS" basis,
WITHOUT WARRANTY OF ANY KIND, either express or implied. See the License for
the specific language governing rights and limitations under the License.

Alternatively, the contents of this file may be used under the terms of the
GNU General Public License Version 2 or later (the "GPL"), in which case
the provisions of the GPL are applicable instead of those above.
If you wish to allow use of your version of this file only under the terms
of the GPL and not to allow others to use your version of this file
under the MPL, indicate your decision by deleting the provisions above and
replace them with the notice and other provisions required by the GPL.
If you do not delete the provisions above, a recipient may use your version
of this file under either the MPL or the GPL.
-------------------------------------------------------------------------------}
unit MySEHighlighterGO;

{$I SynDefines.inc}

interface

uses
  Graphics,
  SynEditTypes,
  SynEditHighlighter,
  LazEditTextAttributes,
  LazEditHighlighter,
  SynHighlighterHashEntries,
  SysUtils,
  Classes;

type
  TtkTokenKind = (
    tkComment,
    tkDataType,
    tkIdentifier,
    tkKey,
    tkNull,
    tkNumber,
    tkSpace,
    tkString,
    tkSymbol,
    tkUnknown
  );

  TRangeState = (
    rsUnknown,
    rsBlockComment,
    rsRawString
  );

  TProcTableProc = procedure of object;

  { TMySEHighlighterGO }

  TMySEHighlighterGO = class(TSynCustomHighlighter)
  private type
    TMySEGoAttribute = (
      attribComment,
      attribDataType,
      attribIdentifier,
      attribKey,
      attribNumber,
      attribSpace,
      attribString,
      attribSymbol
    );
  private
    fRange: TRangeState;
    fProcTable: array[#0..#255] of TProcTableProc;
    Run: LongInt;
    fStringLen: Integer;
    fToIdent: PChar;
    fTokenPos: Integer;
    fTokenID: TtkTokenKind;
    fKeywords: TSynHashEntryList;
    fCommentAttri: TLazEditHighlighterAttributes;
    fDataTypeAttri: TLazEditHighlighterAttributes;
    fIdentifierAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fNumberAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    procedure SetAttribute(AnIndex: TMySEGoAttribute; AValue: TLazEditHighlighterAttributes);
    function KeyHash(ToHash: PChar): Integer;
    function KeyComp(const aKey: string): Boolean;
    function IdentKind(MayBe: PChar): TtkTokenKind;
    procedure DoAddKeyword(const AKeyword: string; AKind: Integer);
    procedure MakeMethodTables;
    procedure CRProc;
    procedure LFProc;
    procedure NullProc;
    procedure SpaceProc;
    procedure IdentProc;
    procedure NumberProc;
    procedure PeriodProc;
    procedure SlashProc;
    procedure BlockCommentProc;
    procedure StringProc;
    procedure RuneProc;
    procedure RawStringProc;
    procedure SymbolProc;
    procedure UnknownProc;
  protected
    function GetIdentChars: TSynIdentChars; override;
    function GetSampleSource: string; override;
    function GetInitialDefaultFileFilterMask: string; override;
  public
    class function GetLanguageName: string; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function GetRange: Pointer; override;
    procedure ResetRange; override;
    procedure SetRange(Value: Pointer); override;
    function GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
      ATkDetails: TLazEditTokenDetails = []): TLazEditTextAttribute; override;
    function GetTokenClass: TLazEditTokenClass; override;
    function GetEol: Boolean; override;
    function GetTokenID: TtkTokenKind;
    procedure InitForScanningLine; override;
    function GetToken: string; override;
    procedure GetTokenEx(out TokenStart: PChar; out TokenLength: integer); override;
    function GetTokenAttribute: TLazEditTextAttribute; override;
    function GetTokenKind: integer; override;
    function GetTokenPos: Integer; override;
    procedure Next; override;
  published
    property CommentAttri: TLazEditHighlighterAttributes index attribComment read fCommentAttri write SetAttribute;
    property DataTypeAttri: TLazEditHighlighterAttributes index attribDataType read fDataTypeAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read fIdentifierAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read fNumberAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
  end;

const
  SYNS_FilterGO = 'Go source files (*.go)|*.go';

implementation

uses
  SynEditStrConst;

const
  SYNS_LangGO = 'Go';

  GOKeywords: array[0..46] of string = (
    // Language keywords (25)
    'break', 'case', 'chan', 'const', 'continue', 'default', 'defer', 'else',
    'fallthrough', 'for', 'func', 'go', 'goto', 'if', 'import', 'interface',
    'map', 'package', 'range', 'return', 'select', 'struct', 'switch', 'type',
    'var',
    // Predeclared constants and zero value
    'true', 'false', 'iota', 'nil',
    // Predeclared built-in functions (incl. Go 1.21 clear, max, min)
    'append', 'cap', 'clear', 'close', 'complex', 'copy', 'delete', 'imag',
    'len', 'make', 'max', 'min', 'new', 'panic', 'print', 'println', 'real',
    'recover'
  );

  GOTypes: array[0..21] of string = (
    // Predeclared types (incl. Go 1.18 any, comparable)
    'any', 'bool', 'byte', 'comparable', 'complex64', 'complex128', 'error',
    'float32', 'float64', 'int', 'int8', 'int16', 'int32', 'int64', 'rune',
    'string', 'uint', 'uint8', 'uint16', 'uint32', 'uint64', 'uintptr'
  );

var
  Identifiers: array[#0..#255] of ByteBool;
  mHashTable: array[#0..#255] of Integer;

procedure MakeIdentTable;
var
  I: Char;
begin
  for I := #0 to #255 do
  begin
    Identifiers[I] := I in ['_', '0'..'9', 'A'..'Z', 'a'..'z'];
    if I in ['_', '0'..'9', 'A'..'Z', 'a'..'z'] then
      mHashTable[I] := Ord(I)
    else
      mHashTable[I] := 0;
  end;
end;

procedure TMySEHighlighterGO.SetAttribute(AnIndex: TMySEGoAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment: fCommentAttri.Assign(AValue);
    attribDataType: fDataTypeAttri.Assign(AValue);
    attribIdentifier: fIdentifierAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribNumber: fNumberAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
  end;
end;

function TMySEHighlighterGO.KeyHash(ToHash: PChar): Integer;
begin
  Result := 0;
  while Identifiers[ToHash^] do
  begin
{$IFOPT Q-}
    Result := 7 * Result + mHashTable[ToHash^];
{$ELSE}
    Result := (7 * Result + mHashTable[ToHash^]) and $FFFFFF;
{$ENDIF}
    Inc(ToHash);
  end;
  Result := Result and $1FF;
  fStringLen := ToHash - fToIdent;
end;

function TMySEHighlighterGO.KeyComp(const aKey: string): Boolean;
var
  I: Integer;
  pKey1, pKey2: PChar;
begin
  pKey1 := fToIdent;
  pKey2 := Pointer(aKey);
  for I := 1 to fStringLen do
  begin
    if pKey1^ <> pKey2^ then
    begin
      Result := False;
      Exit;
    end;
    Inc(pKey1);
    Inc(pKey2);
  end;
  Result := True;
end;

function TMySEHighlighterGO.IdentKind(MayBe: PChar): TtkTokenKind;
var
  Entry: TSynHashEntry;
begin
  fToIdent := MayBe;
  Entry := fKeywords[KeyHash(MayBe)];
  while Assigned(Entry) do
  begin
    if Entry.KeywordLen > fStringLen then
      Break
    else if Entry.KeywordLen = fStringLen then
      if KeyComp(Entry.Keyword) then
      begin
        Result := TtkTokenKind(Entry.Kind);
        Exit;
      end;
    Entry := Entry.Next;
  end;
  Result := tkIdentifier;
end;

procedure TMySEHighlighterGO.DoAddKeyword(const AKeyword: string; AKind: Integer);
var
  HashValue: Integer;
begin
  fToIdent := PChar(AKeyword);
  HashValue := KeyHash(fToIdent);
  fKeywords[HashValue] := TSynHashEntry.Create(AKeyword, AKind);
end;

procedure TMySEHighlighterGO.MakeMethodTables;
var
  I: Char;
begin
  for I := #0 to #255 do
    case I of
      #0: fProcTable[I] := @NullProc;
      #10: fProcTable[I] := @LFProc;
      #13: fProcTable[I] := @CRProc;
      #1..#9, #11, #12, #14..#32: fProcTable[I] := @SpaceProc;
      'A'..'Z', 'a'..'z', '_': fProcTable[I] := @IdentProc;
      '0'..'9': fProcTable[I] := @NumberProc;
      '.': fProcTable[I] := @PeriodProc;
      '/': fProcTable[I] := @SlashProc;
      '"': fProcTable[I] := @StringProc;
      '''': fProcTable[I] := @RuneProc;
      '`': fProcTable[I] := @RawStringProc;
      '!', '%', '&', '(', ')', '*', '+', ',', '-', ':', ';',
      '<', '=', '>', '[', ']', '^', '{', '|', '}', '~':
        fProcTable[I] := @SymbolProc;
    else
      fProcTable[I] := @UnknownProc;
    end;
end;

constructor TMySEHighlighterGO.Create(AOwner: TComponent);
var
  I: Integer;
begin
  inherited Create(AOwner);
  fKeywords := TSynHashEntryList.Create;

  fCommentAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrComment);
  fCommentAttri.Style := [fsItalic];
  AddAttribute(fCommentAttri);

  fDataTypeAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrDataType);
  fDataTypeAttri.Foreground := clTeal;
  AddAttribute(fDataTypeAttri);

  fIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(fIdentifierAttri);

  fKeyAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  fKeyAttri.Style := [fsBold];
  AddAttribute(fKeyAttri);

  fNumberAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrNumber);
  AddAttribute(fNumberAttri);

  fSpaceAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSpace);
  AddAttribute(fSpaceAttri);

  fStringAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrString);
  AddAttribute(fStringAttri);

  fSymbolAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrSymbol);
  AddAttribute(fSymbolAttri);

  SetAttributesOnChange(@DefHighlightChange);
  MakeMethodTables;

  for I := Low(GOKeywords) to High(GOKeywords) do
    DoAddKeyword(GOKeywords[I], Ord(tkKey));
  for I := Low(GOTypes) to High(GOTypes) do
    DoAddKeyword(GOTypes[I], Ord(tkDataType));

  fRange := rsUnknown;
end;

destructor TMySEHighlighterGO.Destroy;
begin
  fKeywords.Free;
  inherited Destroy;
end;

procedure TMySEHighlighterGO.InitForScanningLine;
begin
  inherited;
  Run := 0;
  Next;
end;

procedure TMySEHighlighterGO.CRProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
  if LinePtr[Run] = #10 then
    Inc(Run);
end;

procedure TMySEHighlighterGO.LFProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
end;

procedure TMySEHighlighterGO.NullProc;
begin
  fTokenID := tkNull;
end;

procedure TMySEHighlighterGO.SpaceProc;
begin
  fTokenID := tkSpace;
  repeat
    Inc(Run);
  until (LinePtr[Run] > #32) or (LinePtr[Run] in [#0, #10, #13]);
end;

procedure TMySEHighlighterGO.IdentProc;
begin
  fTokenID := IdentKind(LinePtr + Run);
  Inc(Run, fStringLen);
  while Identifiers[LinePtr[Run]] do
    Inc(Run);
end;

procedure TMySEHighlighterGO.NumberProc;
begin
  fTokenID := tkNumber;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['x', 'X']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0'..'9', 'A'..'F', 'a'..'f', '_'] do
      Inc(Run);
    if LinePtr[Run] = '.' then
    begin
      Inc(Run);
      while LinePtr[Run] in ['0'..'9', 'A'..'F', 'a'..'f', '_'] do
        Inc(Run);
    end;
    if LinePtr[Run] in ['p', 'P'] then
    begin
      Inc(Run);
      if LinePtr[Run] in ['+', '-'] then
        Inc(Run);
      while LinePtr[Run] in ['0'..'9', '_'] do
        Inc(Run);
    end;
    if LinePtr[Run] = 'i' then
      Inc(Run);
    Exit;
  end;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['b', 'B']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0', '1', '_'] do
      Inc(Run);
    if LinePtr[Run] = 'i' then
      Inc(Run);
    Exit;
  end;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['o', 'O']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0'..'7', '_'] do
      Inc(Run);
    if LinePtr[Run] = 'i' then
      Inc(Run);
    Exit;
  end;

  Inc(Run);
  while LinePtr[Run] in ['0'..'9', '_'] do
    Inc(Run);
  if (LinePtr[Run] = '.') and (LinePtr[Run + 1] <> '.') then
  begin
    Inc(Run);
    while LinePtr[Run] in ['0'..'9', '_'] do
      Inc(Run);
  end;
  if LinePtr[Run] in ['e', 'E'] then
  begin
    Inc(Run);
    if LinePtr[Run] in ['+', '-'] then
      Inc(Run);
    while LinePtr[Run] in ['0'..'9', '_'] do
      Inc(Run);
  end;
  if LinePtr[Run] = 'i' then
    Inc(Run);
end;

procedure TMySEHighlighterGO.PeriodProc;
begin
  if LinePtr[Run + 1] in ['0'..'9'] then
  begin
    fTokenID := tkNumber;
    Inc(Run);
    while LinePtr[Run] in ['0'..'9', '_'] do
      Inc(Run);
    if LinePtr[Run] in ['e', 'E'] then
    begin
      Inc(Run);
      if LinePtr[Run] in ['+', '-'] then
        Inc(Run);
      while LinePtr[Run] in ['0'..'9', '_'] do
        Inc(Run);
    end;
    if LinePtr[Run] = 'i' then
      Inc(Run);
  end
  else
  begin
    fTokenID := tkSymbol;
    Inc(Run);
  end;
end;

procedure TMySEHighlighterGO.SlashProc;
begin
  case LinePtr[Run + 1] of
    '/':
      begin
        fTokenID := tkComment;
        Inc(Run, 2);
        while not (LinePtr[Run] in [#0, #10, #13]) do
          Inc(Run);
      end;
    '*':
      begin
        fRange := rsBlockComment;
        fTokenID := tkComment;
        Inc(Run, 2);
        BlockCommentProc;
      end;
  else
    fTokenID := tkSymbol;
    Inc(Run);
  end;
end;

procedure TMySEHighlighterGO.BlockCommentProc;
begin
  fTokenID := tkComment;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    while not (LinePtr[Run] in [#0, #10, #13]) do
    begin
      if (LinePtr[Run] = '*') and (LinePtr[Run + 1] = '/') then
      begin
        Inc(Run, 2);
        fRange := rsUnknown;
        Break;
      end;
      Inc(Run);
    end;
  end;
end;

procedure TMySEHighlighterGO.StringProc;
begin
  fTokenID := tkString;
  Inc(Run);
  while not (LinePtr[Run] in [#0, #10, #13]) do
  begin
    if LinePtr[Run] = '\' then
    begin
      Inc(Run);
      if not (LinePtr[Run] in [#0, #10, #13]) then
        Inc(Run);
    end
    else if LinePtr[Run] = '"' then
    begin
      Inc(Run);
      Break;
    end
    else
      Inc(Run);
  end;
end;

procedure TMySEHighlighterGO.RuneProc;
begin
  fTokenID := tkString;
  Inc(Run);
  while not (LinePtr[Run] in [#0, #10, #13]) do
  begin
    if LinePtr[Run] = '\' then
    begin
      Inc(Run);
      if not (LinePtr[Run] in [#0, #10, #13]) then
        Inc(Run);
    end
    else if LinePtr[Run] = '''' then
    begin
      Inc(Run);
      Break;
    end
    else
      Inc(Run);
  end;
end;

procedure TMySEHighlighterGO.RawStringProc;
begin
  fTokenID := tkString;
  if fRange <> rsRawString then
  begin
    fRange := rsRawString;
    Inc(Run);
  end;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    while not (LinePtr[Run] in [#0, #10, #13]) do
    begin
      if LinePtr[Run] = '`' then
      begin
        Inc(Run);
        fRange := rsUnknown;
        Break;
      end;
      Inc(Run);
    end;
  end;
end;

procedure TMySEHighlighterGO.SymbolProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
end;

procedure TMySEHighlighterGO.UnknownProc;
begin
  Inc(Run);
  while LinePtr[Run] in [#128..#191] do
    Inc(Run);
  fTokenID := tkUnknown;
end;

procedure TMySEHighlighterGO.Next;
begin
  fTokenPos := Run;
  case fRange of
    rsBlockComment: BlockCommentProc;
    rsRawString: RawStringProc;
  else
    fProcTable[LinePtr[Run]];
  end;
end;

function TMySEHighlighterGO.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkComment: Result := tcComment;
    tkDataType,
    tkKey: Result := tcKeyword;
    tkIdentifier: Result := tcIdentifier;
    tkNumber: Result := tcNumber;
    tkSpace: Result := tcWhiteSpace;
    tkString: Result := tcString;
    tkSymbol: Result := tcSymbol;
  else
    Result := tcUnknown;
  end;
end;

function TMySEHighlighterGO.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment: Result := fCommentAttri;
    tcKeyword: Result := fKeyAttri;
    tcIdentifier: Result := fIdentifierAttri;
    tcNumber: Result := fNumberAttri;
    tcWhiteSpace: Result := fSpaceAttri;
    tcString: Result := fStringAttri;
    tcSymbol: Result := fSymbolAttri;
  else
    Result := nil;
  end;
end;

function TMySEHighlighterGO.GetEol: Boolean;
begin
  Result := fTokenID = tkNull;
end;

function TMySEHighlighterGO.GetToken: string;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, LinePtr + fTokenPos, Len);
end;

procedure TMySEHighlighterGO.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart := LinePtr + fTokenPos;
end;

function TMySEHighlighterGO.GetTokenID: TtkTokenKind;
begin
  Result := fTokenID;
end;

function TMySEHighlighterGO.GetTokenAttribute: TLazEditTextAttribute;
begin
  case fTokenID of
    tkComment: Result := fCommentAttri;
    tkDataType: Result := fDataTypeAttri;
    tkIdentifier: Result := fIdentifierAttri;
    tkKey: Result := fKeyAttri;
    tkNumber: Result := fNumberAttri;
    tkSpace: Result := fSpaceAttri;
    tkString: Result := fStringAttri;
    tkSymbol: Result := fSymbolAttri;
    tkUnknown: Result := fIdentifierAttri;
  else
    Result := nil;
  end;
end;

function TMySEHighlighterGO.GetTokenKind: integer;
begin
  Result := Ord(fTokenID);
end;

function TMySEHighlighterGO.GetTokenPos: Integer;
begin
  Result := fTokenPos;
end;

function TMySEHighlighterGO.GetIdentChars: TSynIdentChars;
begin
  Result := ['_', '0'..'9', 'A'..'Z', 'a'..'z'];
end;

function TMySEHighlighterGO.GetSampleSource: string;
begin
  Result := '// Simple Go source code' + #13#10 +
            '/* Multi-line' + #13#10 +
            '   block comment */' + #13#10 +
            'package main' + #13#10 +
            '' + #13#10 +
            'import (' + #13#10 +
            '	"fmt"' + #13#10 +
            '	"math/cmplx"' + #13#10 +
            ')' + #13#10 +
            '' + #13#10 +
            'func pick[T comparable](a, b T) T {' + #13#10 +
            '	if a == b {' + #13#10 +
            '		return a' + #13#10 +
            '	}' + #13#10 +
            '	return b' + #13#10 +
            '}' + #13#10 +
            '' + #13#10 +
            'func main() {' + #13#10 +
            '	const (' + #13#10 +
            '		dec = 1_000_000' + #13#10 +
            '		hex = 0X1p-2' + #13#10 +
            '		bin = 0B1010_0101' + #13#10 +
            '		oct = 0O755' + #13#10 +
            '	)' + #13#10 +
            '	var v any = cmplx.Sqrt(-5 + 12i)' + #13#10 +
            '	raw := `raw string with "quotes"' + #13#10 +
            'and newlines`' + #13#10 +
            '	escaped := "hello \"world\" \\"' + #13#10 +
            '	m := map[string]int{"a": min(1, 2), "b": max(3, 4)}' + #13#10 +
            '	clear(m)' + #13#10 +
            '	fmt.Printf("val=%v esc=%s raw=%s sum=%d\n", pick(v, v), escaped, raw, dec+bin+oct)' + #13#10 +
            '	_ = hex' + #13#10 +
            '}';
end;

function TMySEHighlighterGO.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterGO;
end;

class function TMySEHighlighterGO.GetLanguageName: string;
begin
  Result := SYNS_LangGO;
end;

function TMySEHighlighterGO.GetRange: Pointer;
begin
  Result := Pointer(PtrInt(fRange));
end;

procedure TMySEHighlighterGO.ResetRange;
begin
  fRange := rsUnknown;
end;

procedure TMySEHighlighterGO.SetRange(Value: Pointer);
begin
  fRange := TRangeState(PtrUInt(Value));
end;

initialization
  MakeIdentTable;
  RegisterPlaceableHighlighter(TMySEHighlighterGO);

end.

