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
unit MySEHighlighterRust;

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
    tkDirective,
    tkIdentifier,
    tkKey,
    tkLifetime,
    tkNull,
    tkNumber,
    tkSpace,
    tkString,
    tkSymbol,
    tkUnknown
  );

  TProcTableProc = procedure of object;

  { TMySEHighlighterRust }

  TMySEHighlighterRust = class(TSynCustomHighlighter)
  private type
    TMySERustAttribute = (
      attribComment,
      attribDataType,
      attribDirective,
      attribIdentifier,
      attribKey,
      attribLifetime,
      attribNumber,
      attribSpace,
      attribString,
      attribSymbol
    );
  private
    // Low 4 bits store range kind (rsUnknown..rsAttribute); upper bits store
    // nesting depth (block comments / attributes) or '#' delimiter count (raw strings).
    fRange: LongWord;
    fProcTable: array[#0..#255] of TProcTableProc;
    Run: LongInt;
    fStringLen: Integer;
    fToIdent: PChar;
    fTokenPos: Integer;
    fTokenID: TtkTokenKind;
    fKeywords: TSynHashEntryList;
    fCommentAttri: TLazEditHighlighterAttributes;
    fDataTypeAttri: TLazEditHighlighterAttributes;
    fDirectiveAttri: TLazEditHighlighterAttributes;
    fIdentifierAttri: TLazEditHighlighterAttributes;
    fKeyAttri: TLazEditHighlighterAttributes;
    fLifetimeAttri: TLazEditHighlighterAttributes;
    fNumberAttri: TLazEditHighlighterAttributes;
    fSpaceAttri: TLazEditHighlighterAttributes;
    fStringAttri: TLazEditHighlighterAttributes;
    fSymbolAttri: TLazEditHighlighterAttributes;
    procedure SetAttribute(AnIndex: TMySERustAttribute; AValue: TLazEditHighlighterAttributes);
    function KeyHash(ToHash: PChar): Integer;
    function KeyComp(const aKey: string): Boolean;
    function IdentKind(MayBe: PChar): TtkTokenKind;
    procedure DoAddKeyword(const AKeyword: string; AKind: Integer);
    procedure MakeMethodTables;
    function TryRawString(StartPos: Integer): Boolean;
    procedure CRProc;
    procedure LFProc;
    procedure NullProc;
    procedure SpaceProc;
    procedure IdentProc;
    procedure NumberProc;
    procedure SlashProc;
    procedure BlockCommentProc;
    procedure HashProc;
    procedure AttributeProc;
    procedure QuoteProc;
    procedure StringProc;
    procedure RawStringProc;
    procedure ApostropheProc;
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
    property DirectiveAttri: TLazEditHighlighterAttributes index attribDirective read fDirectiveAttri write SetAttribute;
    property IdentifierAttri: TLazEditHighlighterAttributes index attribIdentifier read fIdentifierAttri write SetAttribute;
    property KeyAttri: TLazEditHighlighterAttributes index attribKey read fKeyAttri write SetAttribute;
    property LifetimeAttri: TLazEditHighlighterAttributes index attribLifetime read fLifetimeAttri write SetAttribute;
    property NumberAttri: TLazEditHighlighterAttributes index attribNumber read fNumberAttri write SetAttribute;
    property SpaceAttri: TLazEditHighlighterAttributes index attribSpace read fSpaceAttri write SetAttribute;
    property StringAttri: TLazEditHighlighterAttributes index attribString read fStringAttri write SetAttribute;
    property SymbolAttri: TLazEditHighlighterAttributes index attribSymbol read fSymbolAttri write SetAttribute;
  end;

const
  SYNS_FilterRust = 'Rust source files (*.rs;*.rslib)|*.rs;*.rslib';

implementation

uses
  SynEditStrConst;

resourcestring
  SYNS_AttrLifetime = 'Lifetime';

const
  SYNS_LangRust = 'Rust';

  rsKindMask     = $0F;
  rsUnknown      = 0;
  rsBlockComment = 1;
  rsString       = 2;
  rsRawString    = 3;
  rsAttribute    = 4;

  RustKeywords: array[0..55] of string = (
    // Strict keywords
    'as', 'async', 'await', 'break', 'const', 'continue', 'crate', 'dyn',
    'else', 'enum', 'extern', 'false', 'fn', 'for', 'if', 'impl', 'in', 'let',
    'loop', 'match', 'mod', 'move', 'mut', 'pub', 'ref', 'return', 'self',
    'Self', 'static', 'struct', 'super', 'trait', 'true', 'type', 'unsafe',
    'use', 'where', 'while',
    // Reserved keywords (incl. Edition 2024 gen)
    'abstract', 'become', 'box', 'do', 'final', 'gen', 'macro', 'override',
    'priv', 'try', 'typeof', 'unsized', 'virtual', 'yield',
    // Weak keywords (incl. Edition 2024 raw)
    'macro_rules', 'raw', 'safe', 'union'
  );

  RustTypes: array[0..18] of string = (
    'bool', 'char', 'f16', 'f32', 'f64', 'f128', 'i8', 'i16', 'i32', 'i64',
    'i128', 'isize', 'str', 'u8', 'u16', 'u32', 'u64', 'u128', 'usize'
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

procedure TMySEHighlighterRust.SetAttribute(AnIndex: TMySERustAttribute;
  AValue: TLazEditHighlighterAttributes);
begin
  case AnIndex of
    attribComment: fCommentAttri.Assign(AValue);
    attribDataType: fDataTypeAttri.Assign(AValue);
    attribDirective: fDirectiveAttri.Assign(AValue);
    attribIdentifier: fIdentifierAttri.Assign(AValue);
    attribKey: fKeyAttri.Assign(AValue);
    attribLifetime: fLifetimeAttri.Assign(AValue);
    attribNumber: fNumberAttri.Assign(AValue);
    attribSpace: fSpaceAttri.Assign(AValue);
    attribString: fStringAttri.Assign(AValue);
    attribSymbol: fSymbolAttri.Assign(AValue);
  end;
end;

function TMySEHighlighterRust.KeyHash(ToHash: PChar): Integer;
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

function TMySEHighlighterRust.KeyComp(const aKey: string): Boolean;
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

function TMySEHighlighterRust.IdentKind(MayBe: PChar): TtkTokenKind;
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

procedure TMySEHighlighterRust.DoAddKeyword(const AKeyword: string; AKind: Integer);
var
  HashValue: Integer;
begin
  fToIdent := PChar(AKeyword);
  HashValue := KeyHash(fToIdent);
  fKeywords[HashValue] := TSynHashEntry.Create(AKeyword, AKind);
end;

procedure TMySEHighlighterRust.MakeMethodTables;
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
      '/': fProcTable[I] := @SlashProc;
      '#': fProcTable[I] := @HashProc;
      '"': fProcTable[I] := @QuoteProc;
      '''': fProcTable[I] := @ApostropheProc;
      '!', '$', '%', '&', '(', ')', '*', '+', ',', '-', '.', ':', ';',
      '<', '=', '>', '?', '@', '[', ']', '^', '{', '|', '}', '~':
        fProcTable[I] := @SymbolProc;
    else
      fProcTable[I] := @UnknownProc;
    end;
end;

constructor TMySEHighlighterRust.Create(AOwner: TComponent);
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

  fDirectiveAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrPreprocessor);
  fDirectiveAttri.Foreground := clGreen;
  AddAttribute(fDirectiveAttri);

  fIdentifierAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrIdentifier);
  AddAttribute(fIdentifierAttri);

  fKeyAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrReservedWord);
  fKeyAttri.Style := [fsBold];
  AddAttribute(fKeyAttri);

  fLifetimeAttri := TLazEditHighlighterAttributes.Create(@SYNS_AttrLifetime);
  fLifetimeAttri.Foreground := clMaroon;
  fLifetimeAttri.Style := [fsItalic];
  AddAttribute(fLifetimeAttri);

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

  for I := Low(RustKeywords) to High(RustKeywords) do
    DoAddKeyword(RustKeywords[I], Ord(tkKey));
  for I := Low(RustTypes) to High(RustTypes) do
    DoAddKeyword(RustTypes[I], Ord(tkDataType));

  fRange := rsUnknown;
end;

destructor TMySEHighlighterRust.Destroy;
begin
  fKeywords.Free;
  inherited Destroy;
end;

procedure TMySEHighlighterRust.InitForScanningLine;
begin
  inherited;
  Run := 0;
  Next;
end;

procedure TMySEHighlighterRust.CRProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
  if LinePtr[Run] = #10 then
    Inc(Run);
end;

procedure TMySEHighlighterRust.LFProc;
begin
  fTokenID := tkSpace;
  Inc(Run);
end;

procedure TMySEHighlighterRust.NullProc;
begin
  fTokenID := tkNull;
end;

procedure TMySEHighlighterRust.SpaceProc;
begin
  fTokenID := tkSpace;
  repeat
    Inc(Run);
  until (LinePtr[Run] > #32) or (LinePtr[Run] in [#0, #10, #13]);
end;

function TMySEHighlighterRust.TryRawString(StartPos: Integer): Boolean;
var
  P: Integer;
  HashCount: LongWord;
begin
  Result := False;
  P := StartPos;
  HashCount := 0;
  while LinePtr[P] = '#' do
  begin
    Inc(HashCount);
    Inc(P);
  end;
  if LinePtr[P] = '"' then
  begin
    fRange := rsRawString or (HashCount shl 4);
    Run := P + 1;
    RawStringProc;
    Result := True;
  end;
end;

procedure TMySEHighlighterRust.IdentProc;
var
  Ch: Char;
begin
  Ch := LinePtr[Run];
  // Raw identifiers: r#ident (e.g., r#type, r#gen)
  if (Ch = 'r') and (LinePtr[Run + 1] = '#') and
     (LinePtr[Run + 2] in ['A'..'Z', 'a'..'z', '_']) then
  begin
    fTokenID := tkIdentifier;
    Inc(Run, 2);
    while Identifiers[LinePtr[Run]] do
      Inc(Run);
    Exit;
  end;

  // Raw strings: r"...", r#"..."#
  if (Ch = 'r') and TryRawString(Run + 1) then
    Exit;

  // Byte / C strings, raw byte / C strings, and byte char literals
  if Ch in ['b', 'c'] then
  begin
    if LinePtr[Run + 1] = '"' then
    begin
      Inc(Run, 2);
      fRange := rsString;
      StringProc;
      Exit;
    end;
    if (Ch = 'b') and (LinePtr[Run + 1] = '''') then
    begin
      Inc(Run);
      ApostropheProc;
      Exit;
    end;
    if (LinePtr[Run + 1] = 'r') and TryRawString(Run + 2) then
      Exit;
  end;

  fTokenID := IdentKind(LinePtr + Run);
  Inc(Run, fStringLen);
  while Identifiers[LinePtr[Run]] do
    Inc(Run);
end;

procedure TMySEHighlighterRust.NumberProc;
begin
  fTokenID := tkNumber;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['x', 'X']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0'..'9', 'A'..'F', 'a'..'f', '_'] do
      Inc(Run);
    if LinePtr[Run] in ['u', 'i'] then
    begin
      Inc(Run);
      while LinePtr[Run] in ['0'..'9', 's', 'i', 'z', 'e'] do
        Inc(Run);
    end;
    Exit;
  end;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['b', 'B']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0', '1', '_'] do
      Inc(Run);
    if LinePtr[Run] in ['u', 'i'] then
    begin
      Inc(Run);
      while LinePtr[Run] in ['0'..'9', 's', 'i', 'z', 'e'] do
        Inc(Run);
    end;
    Exit;
  end;
  if (LinePtr[Run] = '0') and (LinePtr[Run + 1] in ['o', 'O']) then
  begin
    Inc(Run, 2);
    while LinePtr[Run] in ['0'..'7', '_'] do
      Inc(Run);
    if LinePtr[Run] in ['u', 'i'] then
    begin
      Inc(Run);
      while LinePtr[Run] in ['0'..'9', 's', 'i', 'z', 'e'] do
        Inc(Run);
    end;
    Exit;
  end;

  Inc(Run);
  while LinePtr[Run] in ['0'..'9', '_'] do
    Inc(Run);
  // Keep '..' ranges and method calls like '42.abs()' separate from floats
  if (LinePtr[Run] = '.') and (LinePtr[Run + 1] in ['0'..'9']) then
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
  if LinePtr[Run] in ['u', 'i', 'f'] then
  begin
    Inc(Run);
    while LinePtr[Run] in ['0'..'9', 's', 'i', 'z', 'e'] do
      Inc(Run);
  end;
end;

procedure TMySEHighlighterRust.SlashProc;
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
        fRange := rsBlockComment or (1 shl 4);
        fTokenID := tkComment;
        Inc(Run, 2);
        BlockCommentProc;
      end;
  else
    fTokenID := tkSymbol;
    Inc(Run);
  end;
end;

procedure TMySEHighlighterRust.BlockCommentProc;
var
  Depth: LongWord;
begin
  fTokenID := tkComment;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    Depth := fRange shr 4;
    if Depth = 0 then
      Depth := 1;
    while not (LinePtr[Run] in [#0, #10, #13]) do
    begin
      if (LinePtr[Run] = '/') and (LinePtr[Run + 1] = '*') then
      begin
        Inc(Depth);
        Inc(Run, 2);
      end
      else if (LinePtr[Run] = '*') and (LinePtr[Run + 1] = '/') then
      begin
        Dec(Depth);
        Inc(Run, 2);
        if Depth = 0 then
        begin
          fRange := rsUnknown;
          Exit;
        end;
      end
      else
        Inc(Run);
    end;
    fRange := rsBlockComment or (Depth shl 4);
  end;
end;

procedure TMySEHighlighterRust.HashProc;
begin
  if LinePtr[Run + 1] = '[' then
  begin
    fRange := rsAttribute or (1 shl 4);
    Inc(Run, 2);
    AttributeProc;
  end
  else if (LinePtr[Run + 1] = '!') and (LinePtr[Run + 2] = '[') then
  begin
    fRange := rsAttribute or (1 shl 4);
    Inc(Run, 3);
    AttributeProc;
  end
  else
  begin
    fTokenID := tkSymbol;
    Inc(Run);
  end;
end;

procedure TMySEHighlighterRust.AttributeProc;
var
  Depth: LongWord;
begin
  fTokenID := tkDirective;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    Depth := fRange shr 4;
    if Depth = 0 then
      Depth := 1;
    while not (LinePtr[Run] in [#0, #10, #13]) do
    begin
      if LinePtr[Run] = '"' then
      begin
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
      end
      else if LinePtr[Run] = '[' then
      begin
        Inc(Depth);
        Inc(Run);
      end
      else if LinePtr[Run] = ']' then
      begin
        Dec(Depth);
        Inc(Run);
        if Depth = 0 then
        begin
          fRange := rsUnknown;
          Exit;
        end;
      end
      else
        Inc(Run);
    end;
    fRange := rsAttribute or (Depth shl 4);
  end;
end;

procedure TMySEHighlighterRust.QuoteProc;
begin
  Inc(Run);
  fRange := rsString;
  StringProc;
end;

procedure TMySEHighlighterRust.StringProc;
begin
  fTokenID := tkString;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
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
        fRange := rsUnknown;
        Break;
      end
      else
        Inc(Run);
    end;
  end;
end;

procedure TMySEHighlighterRust.RawStringProc;
var
  HashCount, I: LongWord;
  Matched: Boolean;
begin
  fTokenID := tkString;
  case LinePtr[Run] of
    #0: NullProc;
    #10: LFProc;
    #13: CRProc;
  else
    HashCount := fRange shr 4;
    while not (LinePtr[Run] in [#0, #10, #13]) do
    begin
      if LinePtr[Run] = '"' then
      begin
        Matched := True;
        for I := 1 to HashCount do
          if LinePtr[Run + Integer(I)] <> '#' then
          begin
            Matched := False;
            Break;
          end;
        if Matched then
        begin
          Inc(Run, Integer(HashCount) + 1);
          fRange := rsUnknown;
          Exit;
        end;
      end;
      Inc(Run);
    end;
  end;
end;

procedure TMySEHighlighterRust.ApostropheProc;
var
  P: Integer;
begin
  P := Run + 1;
  // Escaped character literal: '\n', '\'', '\\', '\x41', '\u{1F600}'
  if LinePtr[P] = '\' then
  begin
    fTokenID := tkString;
    Inc(P);
    if not (LinePtr[P] in [#0, #10, #13]) then
      Inc(P);
    while not (LinePtr[P] in [#0, #10, #13, '''']) do
      Inc(P);
    if LinePtr[P] = '''' then
      Inc(P);
    Run := P;
    Exit;
  end;

  // Single-character literal: 'a' (or multi-byte UTF-8 scalar literal)
  if not (LinePtr[P] in [#0, #10, #13, '''']) then
  begin
    if LinePtr[P + 1] = '''' then
    begin
      fTokenID := tkString;
      Run := P + 2;
      Exit;
    end;
    if Ord(LinePtr[P]) >= $80 then
    begin
      Inc(P);
      while LinePtr[P] in [#128..#191] do
        Inc(P);
      if LinePtr[P] = '''' then
      begin
        fTokenID := tkString;
        Run := P + 1;
        Exit;
      end;
    end;
  end;

  // Lifetime annotation or loop label: 'a, 'static, '_
  if LinePtr[Run + 1] in ['A'..'Z', 'a'..'z', '_'] then
  begin
    fTokenID := tkLifetime;
    Inc(Run, 2);
    while Identifiers[LinePtr[Run]] do
      Inc(Run);
    Exit;
  end;

  fTokenID := tkSymbol;
  Inc(Run);
end;

procedure TMySEHighlighterRust.SymbolProc;
begin
  fTokenID := tkSymbol;
  Inc(Run);
end;

procedure TMySEHighlighterRust.UnknownProc;
begin
  Inc(Run);
  while LinePtr[Run] in [#128..#191] do
    Inc(Run);
  fTokenID := tkUnknown;
end;

procedure TMySEHighlighterRust.Next;
begin
  fTokenPos := Run;
  case (fRange and rsKindMask) of
    rsBlockComment: BlockCommentProc;
    rsString: StringProc;
    rsRawString: RawStringProc;
    rsAttribute: AttributeProc;
  else
    fProcTable[LinePtr[Run]];
  end;
end;

function TMySEHighlighterRust.GetTokenClass: TLazEditTokenClass;
begin
  case fTokenID of
    tkComment: Result := tcComment;
    tkDataType,
    tkKey: Result := tcKeyword;
    tkDirective: Result := tcDirective;
    tkIdentifier,
    tkLifetime: Result := tcIdentifier;
    tkNumber: Result := tcNumber;
    tkSpace: Result := tcWhiteSpace;
    tkString: Result := tcString;
    tkSymbol: Result := tcSymbol;
  else
    Result := tcUnknown;
  end;
end;

function TMySEHighlighterRust.GetTokenClassAttribute(ATkClass: TLazEditTokenClass;
  ATkDetails: TLazEditTokenDetails): TLazEditTextAttribute;
begin
  case ATkClass of
    tcComment: Result := fCommentAttri;
    tcKeyword: Result := fKeyAttri;
    tcDirective: Result := fDirectiveAttri;
    tcIdentifier: Result := fIdentifierAttri;
    tcNumber: Result := fNumberAttri;
    tcWhiteSpace: Result := fSpaceAttri;
    tcString: Result := fStringAttri;
    tcSymbol: Result := fSymbolAttri;
  else
    Result := nil;
  end;
end;

function TMySEHighlighterRust.GetEol: Boolean;
begin
  Result := fTokenID = tkNull;
end;

function TMySEHighlighterRust.GetToken: string;
var
  Len: LongInt;
begin
  Len := Run - fTokenPos;
  SetString(Result, LinePtr + fTokenPos, Len);
end;

procedure TMySEHighlighterRust.GetTokenEx(out TokenStart: PChar; out TokenLength: integer);
begin
  TokenLength := Run - fTokenPos;
  TokenStart := LinePtr + fTokenPos;
end;

function TMySEHighlighterRust.GetTokenID: TtkTokenKind;
begin
  Result := fTokenID;
end;

function TMySEHighlighterRust.GetTokenAttribute: TLazEditTextAttribute;
begin
  case fTokenID of
    tkComment: Result := fCommentAttri;
    tkDataType: Result := fDataTypeAttri;
    tkDirective: Result := fDirectiveAttri;
    tkIdentifier: Result := fIdentifierAttri;
    tkKey: Result := fKeyAttri;
    tkLifetime: Result := fLifetimeAttri;
    tkNumber: Result := fNumberAttri;
    tkSpace: Result := fSpaceAttri;
    tkString: Result := fStringAttri;
    tkSymbol: Result := fSymbolAttri;
    tkUnknown: Result := fIdentifierAttri;
  else
    Result := nil;
  end;
end;

function TMySEHighlighterRust.GetTokenKind: integer;
begin
  Result := Ord(fTokenID);
end;

function TMySEHighlighterRust.GetTokenPos: Integer;
begin
  Result := fTokenPos;
end;

function TMySEHighlighterRust.GetIdentChars: TSynIdentChars;
begin
  Result := ['_', '0'..'9', 'A'..'Z', 'a'..'z'];
end;

function TMySEHighlighterRust.GetSampleSource: string;
begin
  Result := '//! Sample Rust source code (Edition 2024)' + #13#10 +
            '/* Nested /* block */ comment */' + #13#10 +
            '' + #13#10 +
            '#[derive(Debug, Clone)]' + #13#10 +
            'pub struct Config<''a> {' + #13#10 +
            '    pub name: &''a str,' + #13#10 +
            '    pub count: usize,' + #13#10 +
            '    pub ratio: f64,' + #13#10 +
            '}' + #13#10 +
            '' + #13#10 +
            'impl<''a> Config<''a> {' + #13#10 +
            '    /// Creates a default configuration.' + #13#10 +
            '    pub fn new(name: &''a str) -> Self {' + #13#10 +
            '        Self {' + #13#10 +
            '            name,' + #13#10 +
            '            count: 1_000usize,' + #13#10 +
            '            ratio: 3.14e-2f64,' + #13#10 +
            '        }' + #13#10 +
            '    }' + #13#10 +
            '}' + #13#10 +
            '' + #13#10 +
            'fn main() {' + #13#10 +
            '    let r#gen = r#"raw "string" literal"#;' + #13#10 +
            '    let c_str = c"hello C\n";' + #13#10 +
            '    let byte = b''A'';' + #13#10 +
            '    let ch = ''\u{1F600}'';' + #13#10 +
            '    let mask = 0b1010_0101u8;' + #13#10 +
            '    let mode = 0o755u32;' + #13#10 +
            '    let addr = 0xDEAD_BEEFu32;' + #13#10 +
            '    let mut total = 0isize;' + #13#10 +
            '    for i in 0..10 {' + #13#10 +
            '        total += i;' + #13#10 +
            '    }' + #13#10 +
            '    let _p = &raw const total;' + #13#10 +
            '    println!("{r#gen} {c_str:?} {byte} {ch} {mask} {mode} {addr:#x} {total}");' + #13#10 +
            '}';
end;

function TMySEHighlighterRust.GetInitialDefaultFileFilterMask: string;
begin
  Result := SYNS_FilterRust;
end;

class function TMySEHighlighterRust.GetLanguageName: string;
begin
  Result := SYNS_LangRust;
end;

function TMySEHighlighterRust.GetRange: Pointer;
begin
  Result := Pointer(PtrUInt(fRange));
end;

procedure TMySEHighlighterRust.ResetRange;
begin
  fRange := rsUnknown;
end;

procedure TMySEHighlighterRust.SetRange(Value: Pointer);
begin
  fRange := LongWord(PtrUInt(Value));
end;

initialization
  MakeIdentTable;
  RegisterPlaceableHighlighter(TMySEHighlighterRust);

end.

