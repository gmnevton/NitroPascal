//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2027-01
// All rights reserved.
//

unit ned_editor_highlighter_profiles;

interface

uses
  SysUtils,
  Classes,
  Generics.Collections,
  JSON.VerySimple,
  ned_common_simple_types,
  ned_editor_types;

type
  TNEDEditorHighlightSettings = class
  private
    FName: TNEDString;
    FDescription: TNEDString;
    FFileExtensions: TStringList;
    //
    FLineBreak: TNEDString; // CRLF or LF or CR
    FWhitespaceCharSet: TNEDString; // ' ', #9, #10, #13
    FIdentifierRuleSet: TNEDCharSetRule;
    FNumberRuleSet: TNEDCharSetRule;
    FStringDelimiter: TNEDChar; // " or '
    FAllowStringDelimiterNesting: Boolean;
    FNestedStringDelimiterEscapeing: Boolean;
    //
    FCommentsDelimiters: Array of TNEDEditorDelimiterPair; // see the compiler\concepts\comment\comment.npc file for detail explanation
    FDirectiveDelimiter: TNEDEditorDelimiterPair; // '{$' - directive begin; '}' directive end
    FDirectiveCanContainDash: Boolean; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
    FCompilerVariableDelimiter: TNEDEditorDelimiterPair; // %project-name%
    FCompilerVariableCanContainDash: Boolean; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
    //
    FAllowNestedComments: Boolean;
    FAllowMultilineStrings: Boolean;
    FAllowMultilineComments: Boolean;
    //
    //
    FKeywords: TStringList;
    FOperators: TStringList;
    FLiterals: TStringList;
    FPunctuations: TStringList;
    //
    FBooleanLiterals: TStringList;
    FNilLiterals: TStringList;
    //
    FDirectiveKeywords: TStringList;
    FCompilerVariableKeywords: TStringList;
    //
    //
    FHexPrefix: TNEDString; // 0xABCD, $ABCD
    FHexSuffix: TNEDString; // 0ABCDH or 0ABCDh - assembler
    FBinaryPrefix: TNEDString; // 0b01010101
    FBinarySuffix: TNEDString; // 01010101b
    FOctalPrefix: TNEDString; // 0o01234567
    FOctalSuffix: TNEDString; // 01234567o
    FExtendedSuffix: TNEDString; // 1.123e4 or 1.123E4
    //
    FDecimalSeparator: TNEDChar; // 12345.6789
    FAllowUnderscoreNumbers: Boolean; // eg.: 123_456_789
    //
    FCaseSensitive: Boolean;
  private
    function GetCommentsDelimitersCount: Integer;
    function GetCommentsDelimiters(const Index: Integer): TNEDEditorDelimiterPair;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    procedure Reset;
    function Read(const ARoot: TJSONNode): Boolean;
    //
    property Name: TNEDString read FName;
    property Description: TNEDString read FDescription;
    property FileExtensions: TStringList read FFileExtensions;
    //
    property LineBreak: TNEDString read FLineBreak; // CRLF or LF or CR
    property WhitespaceCharSet: TNEDString read FWhitespaceCharSet; // ' ', #9, #10, #13
    property IdentifierRuleSet: TNEDCharSetRule read FIdentifierRuleSet;
    property NumberRuleSet: TNEDCharSetRule read FNumberRuleSet;
    property StringDelimiter: UTF8Char read FStringDelimiter; // " or '
    property AllowStringDelimiterNesting: Boolean read FAllowStringDelimiterNesting;
    property NestedStringDelimiterEscapeing: Boolean read FNestedStringDelimiterEscapeing;
    //
//    property FCommentsDelimiter: Array of TNEDEditorDelimiterPair; // see the compiler\concepts\comment\comment.npc file for detail explanation
    property CommentsDelimitersCount: Integer read GetCommentsDelimitersCount;
    property CommentsDelimiters[const Index: Integer]: TNEDEditorDelimiterPair read GetCommentsDelimiters;
    property DirectiveDelimiter: TNEDEditorDelimiterPair read FDirectiveDelimiter; // '{$' - directive begin; '}' directive end
    property DirectiveCanContainDash: Boolean read FDirectiveCanContainDash; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
    property CompilerVariableDelimiter: TNEDEditorDelimiterPair read FCompilerVariableDelimiter; // %project-name%
    property CompilerVariableCanContainDash: Boolean read FCompilerVariableCanContainDash; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
    //
    property AllowNestedComments: Boolean read FAllowNestedComments;
    property AllowMultilineStrings: Boolean read FAllowMultilineStrings;
    property AllowMultilineComments: Boolean read FAllowMultilineComments;
    //
    //
    property Keywords: TStringList read FKeywords;
    property Operators: TStringList read FOperators;
    property Literals: TStringList read FLiterals;
    property Punctuations: TStringList read FPunctuations;
    //
    property BooleanLiterals: TStringList read FBooleanLiterals;
    property NilLiterals: TStringList read FNilLiterals;
    //
    property DirectiveKeywords: TStringList read FDirectiveKeywords;
    property CompilerVariableKeywords: TStringList read FCompilerVariableKeywords;
    //
    //
    property HexPrefix: TNEDString read FHexPrefix; // 0xABCD, $ABCD
    property HexSuffix: TNEDString read FHexSuffix; // 0ABCDH or 0ABCDh - assembler
    property BinaryPrefix: TNEDString read FBinaryPrefix; // 0b01010101
    property BinarySuffix: TNEDString read FBinarySuffix; // 01010101b
    property OctalPrefix: TNEDString read FOctalPrefix; // 0o01234567
    property OctalSuffix: TNEDString read FOctalSuffix; // 01234567o
    property ExtendedSuffix: TNEDString read FExtendedSuffix; // 1.123e4 or 1.123E4
    //
    property DecimalSeparator: UTF8Char read FDecimalSeparator; // 12345.6789
    property AllowUnderscoreNumbers: Boolean read FAllowUnderscoreNumbers; // eg.: 123_456_789
    //
    property CaseSensitive: Boolean read FCaseSensitive;
  end;

  TNEDHighlighterProfiles = class
  private
    FLanguageSettings: TObjectDictionary<TNEDString, TNEDEditorHighlightSettings>;
    //
    function GetLanguagesCount: Integer;
    function GetLanguages(const AIndex: Integer): TNEDEditorHighlightSettings; overload;
    function GetLanguages(const AName: TNEDString): TNEDEditorHighlightSettings; overload;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    procedure Reset;
    function Read(const ARoot: TJSONNode; out AErrorMsg: TNEDString): Boolean;
    function Save: TJSONNode;
    //
    function HasFileType(const AName: TNEDString): Boolean;
    //
    property LanguagsCount: Integer read GetLanguagesCount;
    property LanguagesByIndex[const Index: Integer]: TNEDEditorHighlightSettings read GetLanguages;
    property LanguagesByName[const Name: TNEDString]: TNEDEditorHighlightSettings read GetLanguages;
  end;

implementation

uses
  ned_json_config_utils,
  ned_editor_parser;

{ TNEDEditorHighlightSettings }

constructor TNEDEditorHighlightSettings.Create;
begin
  inherited Create;
  //
  FFileExtensions := TStringList.Create;
  //
  SetLength(FCommentsDelimiters, 0);
  //
  FKeywords := TStringList.Create(True);
  FOperators := TStringList.Create;
  FLiterals := TStringList.Create;
  FPunctuations := TStringList.Create;
  //
  FBooleanLiterals := TStringList.Create;
  FNilLiterals := TStringList.Create;
  //
  FDirectiveKeywords := TStringList.Create;
  FCompilerVariableKeywords := TStringList.Create;
  //
  Reset;
end;

destructor TNEDEditorHighlightSettings.Destroy;
var
  i: Integer;
begin
  Clear;
  //
  FFileExtensions.Free;
  //
//  for i := 0 to FKeywords.Count - 1 do
//    if FKeywords.Objects[i] <> Nil then begin
//      FKeywords.Objects[i].Free;
//      FKeywords.Objects[i] := Nil;
//    end;
  FKeywords.Free;
  FOperators.Free;
  FLiterals.Free;
  FPunctuations.Free;
  //
  FBooleanLiterals.Free;
  FNilLiterals.Free;
  //
  FDirectiveKeywords.Free;
  FCompilerVariableKeywords.Free;
  inherited;
end;

function TNEDEditorHighlightSettings.GetCommentsDelimitersCount: Integer;
begin
  Result := Length(FCommentsDelimiters);
end;

function TNEDEditorHighlightSettings.GetCommentsDelimiters(const Index: Integer): TNEDEditorDelimiterPair;
begin
//  FillChar(Result, SizeOf(TNEDEditorDelimiterPair), 0);
  if (Index < 0) or (Index > High(FCommentsDelimiters)) then
    Exit;
  //
  Result := FCommentsDelimiters[Index];
end;

procedure TNEDEditorHighlightSettings.Clear;
var
  i: Integer;
begin
  FName := '';
  FDescription := '';
  FFileExtensions.Clear;
  //
  FLineBreak := '';
  FWhitespaceCharSet := '';
  FStringDelimiter := #0;
  //
  for i := 0 to High(FCommentsDelimiters) do begin
    FCommentsDelimiters[i].StartDelimiter := '';
    FCommentsDelimiters[i].EndDelimiter := '';
  end;
  SetLength(FCommentsDelimiters, 0);
  FDirectiveDelimiter.StartDelimiter := '';
  FDirectiveDelimiter.EndDelimiter := '';
  FCompilerVariableDelimiter.StartDelimiter := '';
  FCompilerVariableDelimiter.EndDelimiter := '';
  //
//  for i := 0 to FKeywords.Count - 1 do
//    if FKeywords.Objects[i] <> Nil then begin
//      FKeywords.Objects[i].Free;
//      FKeywords.Objects[i] := Nil;
//    end;
  FKeywords.Clear;
  FOperators.Clear;
  FLiterals.Clear;
  FPunctuations.Clear;
  //
  FBooleanLiterals.Clear;
  FNilLiterals.Clear;
  //
  FDirectiveKeywords.Clear;
  FCompilerVariableKeywords.Clear;
  //
  FHexPrefix := '';
  FHexSuffix := '';
  FBinaryPrefix := '';
  FBinarySuffix := '';
  FOctalPrefix := '';
  FOctalSuffix := '';
  FExtendedSuffix := '';
  //
  FDecimalSeparator := #0;
end;

procedure TNEDEditorHighlightSettings.Reset;
var
  i: Integer;
begin
  FName := '';
  FDescription := '';
  FFileExtensions.Clear;
  //
  FLineBreak := #13#10; // CRLF or LF or CR
  FWhitespaceCharSet := ' '#9#10#13;
  FIdentifierRuleSet.CharSet := 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_';
  FIdentifierRuleSet.UnderscoreStart := True;
  FIdentifierRuleSet.NumberStart := False;
  FIdentifierRuleSet.CanContainDash := False;
  FStringDelimiter := ''''; // " or '
  FAllowStringDelimiterNesting := False;
  FNestedStringDelimiterEscapeing := False;
  //
  for i := 0 to High(FCommentsDelimiters) do begin
    FCommentsDelimiters[i].StartDelimiter := '';
    FCommentsDelimiters[i].EndDelimiter := '';
  end;
  SetLength(FCommentsDelimiters, 0);
  //
  FDirectiveDelimiter.&Type := ectNotInComment; // '{$' - directive begin; '}' directive end
  FDirectiveDelimiter.StartDelimiter := '{$';
  FDirectiveDelimiter.EndDelimiter := '}';
  FDirectiveDelimiter.CanNest := True;
  FDirectiveDelimiter.CanBeNested := True;
  FDirectiveCanContainDash := True; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
  //
  FCompilerVariableDelimiter.&Type := ectNotInComment; // %project-name%
  FCompilerVariableDelimiter.StartDelimiter := '%';
  FCompilerVariableDelimiter.EndDelimiter := '%';
  FCompilerVariableDelimiter.CanNest := False;
  FCompilerVariableDelimiter.CanBeNested := True;
  FCompilerVariableCanContainDash := True; // {$program-type Windows32 GUI} {$search-path '..\\..\\concepts\\'}
  //
  FAllowNestedComments := False;
  FAllowMultilineStrings := False;
  FAllowMultilineComments := False;
  //
  //
//  for i := 0 to FKeywords.Count - 1 do
//    if FKeywords.Objects[i] <> Nil then begin
//      FKeywords.Objects[i].Free;
//      FKeywords.Objects[i] := Nil;
//    end;
  FKeywords.Clear;
  FOperators.Clear;
  FLiterals.Clear;
  FPunctuations.Clear;
  //
  FBooleanLiterals.Clear;
  FNilLiterals.Clear;
  //
  FDirectiveKeywords.Clear;
  FCompilerVariableKeywords.Clear;
  //
  FHexPrefix := '0x'; // 0xABCD, $ABCD
  FHexSuffix := 'h'; // 0ABCDH or 0ABCDh - assembler
  FBinaryPrefix := '0b'; // 0b01010101
  FBinarySuffix := 'b'; // 01010101b
  FOctalPrefix := '0o'; // 0o01234567
  FOctalSuffix := 'o'; // 01234567o
  FExtendedSuffix := 'e'; // 1.123e4 or 1.123E4
  //
  FDecimalSeparator := '.'; // 12345.6789
  FAllowUnderscoreNumbers := False; // eg.: 123_456_789
  //
  FCaseSensitive := False;
end;

function TNEDEditorHighlightSettings.Read(const ARoot: TJSONNode): Boolean;
var
  Root, Node: TJSONNode;
  idx: Integer;
  //TypeStr: TNEDString;
  Keyword: TNEDString;
  KeywordKind: TNEDStructuralFrameKindEnum;
  KeywordRole: TNEDParserKeywordRoleEnum;
  KeywordDeclarationKind: TNEDDeclarationKindEnum;
  KeywordAction: TNEDParserKeywordActionEnum;
  KeywordExpectation: TNEDParserExpectationEnum;
  KeywordContextFlags: TNEDLineContextFlags;
begin
  Result := False;
  Clear;
  if ARoot = Nil then
    Exit;
  //
  FName := ARoot.Document.NodeAsString(ARoot, 'Name', '');
  FDescription := ARoot.Document.NodeAsString(ARoot, 'Description', '');
  Node := ARoot.FindNode('FileExtensions', [jtArray]);
  if Node <> Nil then begin
    Node := Node.FirstChild;
    while Node <> Nil do begin
      FFileExtensions.Add(Node.NodeValue);
      Node := Node.NextSibling;
    end;
  end;
  //
  FLineBreak := ARoot.Document.NodeAsString(ARoot, 'LineBreak', 'CRLF'); // CRLF or LF or CR
  FWhitespaceCharSet := ARoot.Document.NodeAsString(ARoot, 'WhitespaceCharSet', ' '#9#10#13);
  Root := ARoot.FindNode('IdentifierRuleSet', [jtObject]);
  if Root <> Nil then begin
    FIdentifierRuleSet.CharSet := ARoot.Document.NodeAsString(Root, 'CharSet', 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_');
    FIdentifierRuleSet.UnderscoreStart := ARoot.Document.NodeAsBoolean(Root, 'UnderscoreStart', True);
    FIdentifierRuleSet.NumberStart := ARoot.Document.NodeAsBoolean(Root, 'NumberStart', False);
    FIdentifierRuleSet.CanContainDash := ARoot.Document.NodeAsBoolean(Root, 'CanContainDash', False);
  end;
  Root := ARoot.FindNode('NumberRuleSet', [jtObject]);
  if Root <> Nil then begin
    FNumberRuleSet.CharSet := ARoot.Document.NodeAsString(Root, 'CharSet', '0123456789._xboe+-');
    FNumberRuleSet.UnderscoreStart := ARoot.Document.NodeAsBoolean(Root, 'UnderscoreStart', False);
    FNumberRuleSet.NumberStart := ARoot.Document.NodeAsBoolean(Root, 'NumberStart', True);
    FNumberRuleSet.CanContainDash := ARoot.Document.NodeAsBoolean(Root, 'CanContainDash', False);
  end;
  FStringDelimiter := UTF8Char(ARoot.Document.NodeAsChar(ARoot, 'StringDelimiter', #39)); // #34 - " or #39 - '
  FAllowStringDelimiterNesting := ARoot.Document.NodeAsBoolean(ARoot, 'AllowStringDelimiterNesting', False);
  FNestedStringDelimiterEscapeing := ARoot.Document.NodeAsBoolean(ARoot, 'NestedStringDelimiterEscapeing', False);
  //
  Root := ARoot.FindNode('CommentsDelimiter', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      idx := Length(FCommentsDelimiters);
      SetLength(FCommentsDelimiters, idx + 1);
      //
      //TypeStr := ARoot.Document.NodeAsString(Root, 'Type', '');
      FCommentsDelimiters[idx].&Type := TNEDEditorDelimiterPair.StringToEditorCommentType(ARoot.Document.NodeAsString(Root, 'Type', ''));
      //TypeStr := '';
      FCommentsDelimiters[idx].StartDelimiter := ARoot.Document.NodeAsString(Root, 'StartDelimiter', '');
      FCommentsDelimiters[idx].EndDelimiter := ARoot.Document.NodeAsString(Root, 'EndDelimiter', '');
      FCommentsDelimiters[idx].CanNest := ARoot.Document.NodeAsBoolean(Root, 'CanNest', False);
      FCommentsDelimiters[idx].CanBeNested := ARoot.Document.NodeAsBoolean(Root, 'CanBeNested', False);
      //
      Root := Root.NextSibling;
    end;
  end;
  //
  Root := ARoot.FindNode('DirectiveDelimiter', [jtObject]);
  if Root <> Nil then begin
    //TypeStr := ARoot.Document.NodeAsString(Root, 'Type', '');
    FDirectiveDelimiter.&Type := TNEDEditorDelimiterPair.StringToEditorCommentType(ARoot.Document.NodeAsString(Root, 'Type', ''));
    //TypeStr := '';
    FDirectiveDelimiter.StartDelimiter := ARoot.Document.NodeAsString(Root, 'StartDelimiter', '');
    FDirectiveDelimiter.EndDelimiter := ARoot.Document.NodeAsString(Root, 'EndDelimiter', '');
    FDirectiveDelimiter.CanNest := ARoot.Document.NodeAsBoolean(Root, 'CanNest', False);
    FDirectiveDelimiter.CanBeNested := ARoot.Document.NodeAsBoolean(Root, 'CanBeNested', False);
  end;
  FDirectiveCanContainDash := ARoot.Document.NodeAsBoolean(ARoot, 'DirectiveCanContainDash', False);
  //
  Root := ARoot.FindNode('CompilerVariableDelimiter', [jtObject]);
  if Root <> Nil then begin
    //TypeStr := ARoot.Document.NodeAsString(Root, 'Type', '');
    FCompilerVariableDelimiter.&Type := TNEDEditorDelimiterPair.StringToEditorCommentType(ARoot.Document.NodeAsString(Root, 'Type', ''));
    //TypeStr := '';
    FCompilerVariableDelimiter.StartDelimiter := ARoot.Document.NodeAsString(Root, 'StartDelimiter', '');
    FCompilerVariableDelimiter.EndDelimiter := ARoot.Document.NodeAsString(Root, 'EndDelimiter', '');
    FCompilerVariableDelimiter.CanNest := ARoot.Document.NodeAsBoolean(Root, 'CanNest', False);
    FCompilerVariableDelimiter.CanBeNested := ARoot.Document.NodeAsBoolean(Root, 'CanBeNested', False);
  end;
  FDirectiveCanContainDash := ARoot.Document.NodeAsBoolean(ARoot, 'CompilerVariableCanContainDash', False);
  //
  FAllowNestedComments := ARoot.Document.NodeAsBoolean(ARoot, 'AllowNestedComments', False);
  FAllowMultilineStrings := ARoot.Document.NodeAsBoolean(ARoot, 'AllowMultilineStrings', False);
  FAllowMultilineComments := ARoot.Document.NodeAsBoolean(ARoot, 'AllowMultilineComments', False);
  //
  //
  Root := ARoot.FindNode('Keywords', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      Keyword := ARoot.Document.NodeAsString(Root, 'Keyword', '');
      KeywordKind := TNEDParserKeyword.StringToStructuralFrameKind(ARoot.Document.NodeAsString(Root, 'Kind', ''));
      KeywordRole := TNEDParserKeyword.StringToParserKeywordRole(ARoot.Document.NodeAsString(Root, 'Role', ''));
      KeywordDeclarationKind := TNEDParserKeyword.StringToParserKeywordDeclarationKind(ARoot.Document.NodeAsString(Root, 'DeclarationKind', ''));
      KeywordAction := TNEDParserKeyword.StringToParserKeywordAction(ARoot.Document.NodeAsString(Root, 'Action', ''));
      KeywordExpectation := TNEDParserKeyword.StringToParserExpectation(ARoot.Document.NodeAsString(Root, 'Expectation', ''));
      KeywordContextFlags := TNEDParserKeyword.StringToLineContextFlags(ARoot.Document.NodeAsString(Root, 'ContextFlags', ''));
      //
      FKeywords.AddObject(Keyword, TNEDEditorParserKeyword.Create(KeywordKind, KeywordRole, KeywordDeclarationKind, KeywordAction, KeywordExpectation, KeywordContextFlags));
      Keyword := '';
      //
      Root := Root.NextSibling;
    end;
  end;
  Root := ARoot.FindNode('Operators', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FOperators.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  Root := ARoot.FindNode('Literals', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FLiterals.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  Root := ARoot.FindNode('Punctuations', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FPunctuations.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  //
  Root := ARoot.FindNode('BooleanLiterals', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FBooleanLiterals.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  Root := ARoot.FindNode('NilLiterals', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FNilLiterals.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  //
  Root := ARoot.FindNode('DirectiveKeywords', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FDirectiveKeywords.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  Root := ARoot.FindNode('CompilerVariableKeywords', [jtArray]);
  if Root <> Nil then begin
    Root := Root.FirstChild;
    while Root <> Nil do begin
      FCompilerVariableKeywords.Add(Root.NodeValue);
      //
      Root := Root.NextSibling;
    end;
  end;
  //
  FHexPrefix := ARoot.Document.NodeAsString(ARoot, 'HexPrefix', '0x'); // 0xABCD, $ABCD
  FHexSuffix := ARoot.Document.NodeAsString(ARoot, 'HexSuffix', 'h'); // 0ABCDH or 0ABCDh - assembler
  FBinaryPrefix := ARoot.Document.NodeAsString(ARoot, 'BinaryPrefix', '0b'); // 0b01010101
  FBinarySuffix := ARoot.Document.NodeAsString(ARoot, 'BinarySuffix', 'b'); // 01010101b
  FOctalPrefix := ARoot.Document.NodeAsString(ARoot, 'OctalPrefix', '0o'); // 0o01234567
  FOctalSuffix := ARoot.Document.NodeAsString(ARoot, 'OctalSuffix', 'o'); // 01234567o
  FExtendedSuffix := ARoot.Document.NodeAsString(ARoot, 'ExtendedSuffix', 'e'); // 1.123e4 or 1.123E4
  //
  FDecimalSeparator := UTF8Char(ARoot.Document.NodeAsChar(ARoot, 'DecimalSeparator', #46)); // 12345.6789
  FAllowUnderscoreNumbers := ARoot.Document.NodeAsBoolean(ARoot, 'AllowUnderscoreNumbers', False); // eg.: 123_456_789
  //
  FCaseSensitive := ARoot.Document.NodeAsBoolean(ARoot, 'CaseSensitive', False);
end;

{ TNEDHighlighterProfiles }

constructor TNEDHighlighterProfiles.Create;
begin
  inherited Create;
  FLanguageSettings := TObjectDictionary<TNEDString, TNEDEditorHighlightSettings>.Create([doOwnsValues]);
end;

destructor TNEDHighlighterProfiles.Destroy;
begin
  Clear;
  FLanguageSettings.Free;
  inherited;
end;

function TNEDHighlighterProfiles.GetLanguagesCount: Integer;
begin
  Result := FLanguageSettings.Count;
end;

function TNEDHighlighterProfiles.GetLanguages(const AIndex: Integer): TNEDEditorHighlightSettings;
var
  Values: TArray<TNEDEditorHighlightSettings>;
begin
  Result := Nil;
  Values := FLanguageSettings.Values.ToArray;
  if (AIndex > -1) and (AIndex < Length(Values)) then
    Result := Values[AIndex];
end;

function TNEDHighlighterProfiles.GetLanguages(const AName: TNEDString): TNEDEditorHighlightSettings;
begin
  if not FLanguageSettings.TryGetValue(AName, Result) then
    Result := Nil;
end;

procedure TNEDHighlighterProfiles.Clear;
begin
  FLanguageSettings.Clear; // freing the memory
end;

procedure TNEDHighlighterProfiles.Reset;
begin
  FLanguageSettings.Clear;
end;

function TNEDHighlighterProfiles.Read(const ARoot: TJSONNode; out AErrorMsg: TNEDString): Boolean;
var
  HighlighterProfiles, List, Node: TJSONNode;
  LCount: Integer;
  HighlightSettings: TNEDEditorHighlightSettings;
begin
  Result := False;
  AErrorMsg := '';
  if ARoot = Nil then begin
    AErrorMsg := 'EditorSettings can not be loaded, config "Settings" entry not found !';
    Exit;
  end;
  //
  Clear;
  //
  HighlighterProfiles := ARoot.FindNode('HighlighterProfiles', [jtObject]);
  if HighlighterProfiles <> Nil then begin
    //
    LCount := ARoot.Document.NodeAsInteger(HighlighterProfiles, 'Count', 0);
    List := HighlighterProfiles.FindNode('List', [jtObject]);
    if List <> Nil then begin
      if List.HasChildNodes and (List.ChildNodes.Count <> LCount) then begin // list not complete
        AErrorMsg := Trim(AErrorMsg + #13#10 + Format('HighlighterProfiles list elements count mismatch, expected: %d, but got: %d.', [LCount, List.ChildNodes.Count]));
        //
        Exit;
      end;
      //
      Node := List.FirstChild;
      while Node <> Nil do begin
        HighlightSettings := TNEDEditorHighlightSettings.Create;
        HighlightSettings.Read(Node);
        FLanguageSettings.Add(Node.NodeName, HighlightSettings);
        //
        Node := Node.NextSibling;
      end;
      //
      Result := True;
    end;
  end
  else
    AErrorMsg := 'HighlighterProfiles object entry can not be found !';
end;

function TNEDHighlighterProfiles.Save: TJSONNode;
begin

end;

function TNEDHighlighterProfiles.HasFileType(const AName: TNEDString): Boolean;
begin
  Result := FLanguageSettings.ContainsKey(AName);
end;

end.

