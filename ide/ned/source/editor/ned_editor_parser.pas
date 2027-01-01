//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2027-01
// All rights reserved.
//

unit ned_editor_parser;

interface

uses
  SysUtils,
  Classes,
  Generics.Collections,
  ned_common_simple_types,
  ned_editor_lexer,
  ned_editor_texer,
  ned_editor_highlighter_profiles;

type
{ Structural state }

  TNEDStructuralFrameKindEnum = (
    sfkUnknown,

    sfkProject, // sfkProgram,
    sfkCode,
    sfkNamespace,

    sfkObject,
    sfkLibrary,
    sfkAssembly,
    sfkClass,
    sfkStructure,
    sfkRecord,
    sfkUnion,
    sfkInterface,
    sfkEnum,

    sfkProcedure,
    sfkFunction,

    sfkBeginBlock,

    sfkIf,
    sfkElse,

    sfkCase,
    sfkCaseBranch,

    sfkFor,
    sfkWhile,
    sfkRepeat,

    sfkWith,

    sfkTry,
    sfkExcept,
    sfkFinally
  );

  TNEDParserExpectationEnum = (
    peNone,
    peDeclaration,
    peType,
    peIdentifier,
    peExpression,
    peStatement,
    peParameter,
    peMember,
    peOperator,
    peThen,
    peElse,
    peEnd
  );

  TNEDStructuralFrame = packed record
    Kind: TNEDStructuralFrameKindEnum;
    Name: TNEDString;
    Location: TNEDSourceLocation;
    ScopeID: Cardinal;
  end;

  TNEDStructuralStack = packed record
  private
    FFrames: Array of TNEDStructuralFrame;
    //
    function GetCount: Integer;
    function GetFrame(AIndex: Integer): TNEDStructuralFrame;
  public
    procedure Clear;

    procedure Push(const AFrame: TNEDStructuralFrame);
    function Pop(out AFrame: TNEDStructuralFrame): Boolean;
    function Peek(out AFrame: TNEDStructuralFrame): Boolean;
    function Find(const AKind: TNEDStructuralFrameKindEnum; out AFrame: TNEDStructuralFrame): Boolean;
    function Contains(const AKind: TNEDStructuralFrameKindEnum): Boolean;

    property Count: Integer read GetCount;
    property Frames[AIndex: Integer]: TNEDStructuralFrame read GetFrame;
  end;

  TNEDDeclarationKindEnum = (
    ndkNone,
    ndkVariable,
    ndkConstant,
    ndkType,
    ndkProperty,
    ndkField,
    ndkParameter,
    ndkProcedure,
    ndkFunction,
    ndkNamespace
  );

  TNEDStructuralState = packed record
    Stack: TNEDStructuralStack;
    CurrentConstruct: TNEDStructuralFrameKindEnum;
    Expectation: TNEDParserExpectationEnum;
    PendingConstruct: TNEDStructuralFrameKindEnum;
    PendingName: TNEDString;
    PendingStartLine: Integer;
    PendingStartColumn: Integer;
    PendingDeclarationKind: TNEDDeclarationKindEnum;
  end;

{ Semantic state }

  TNEDScopeKindEnum = (
    skUnknown,
    skGlobal,
    skLocal,
    skNamespace,
    skClass,
    skStructure,
    skProcedure,
    skFunction,
    skBlock
  );

  TNEDSymbolKindEnum = (
    symUnknown,
    symCode,
    symNamespace,
    symVariable,
    symConstant,
    symType,
    symField,
    symProperty,
    symParameter,
    symProcedure,
    symFunction,
    symClass,
    symStructure,
    symEnum,
    symEnumValue
  );

  TNEDSymbol = class;
  TNEDScope = class;

  TNEDSymbol = class
  public
    ID: Cardinal;
    Name: TNEDString;
    Kind: TNEDSymbolKindEnum;
    SymbolTypeID: Cardinal;

    Declaration: TNEDSourceLocation;
    OwnerScope: TNEDScope;
    OwnerSymbol: TNEDSymbol;
    //
    destructor Destroy; override;
  end;

  TNEDScope = class
  public
    ID: Cardinal;
    Kind: TNEDScopeKindEnum;
    Name: TNEDString;

    Parent: TNEDScope;
    OwnerSymbol: TNEDSymbol;
    //
    destructor Destroy; override;
  end;

  TNEDSemanticState = packed record
    CurrentScopeID: Cardinal;
    CurrentSymbolID: Cardinal;
    CurrentTypeID: Cardinal;
  end;

  TNEDSemanticModel = class
  private
    FSymbols: TObjectList<TNEDSymbol>;
    FScopes: TObjectList<TNEDScope>;
    FNextSymbolID: Cardinal;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Clear;

    function FindScope(const AScopeID: Cardinal): TNEDScope;
    function AddScope(const AScopeID: Cardinal; const AParentScopeID: Cardinal; const AKind: TNEDScopeKindEnum; const AName: TNEDString): TNEDScope;

    function FindSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
    function FindSymbolByID(const ASymbolID: Cardinal): TNEDSymbol;
    function AddSymbol(const AScopeID: Cardinal; const AName: TNEDString; const AKind: TNEDSymbolKindEnum; const ADeclaration: TNEDSourceLocation): TNEDSymbol;
    function ResolveSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;

    property Symbols: TObjectList<TNEDSymbol> read FSymbols;
    property Scopes: TObjectList<TNEDScope> read FScopes;
  end;

{ Complete parser state }

  TNEDParserState = packed record
    Lexical: TNEDLexicalState;
    Structural: TNEDStructuralState;
    Semantic: TNEDSemanticState;

    StateID: Cardinal;
  end;

{ Line flags }

  TNEDLineContextFlagEnum = (
    lcfContainsDeclaration,
    lcfContainsReference,

    lcfContainsTypeDeclaration,
    lcfContainsClassDeclaration,
    lcfContainsStructureDeclaration,
    lcfContainsProcedureDeclaration,
    lcfContainsFunctionDeclaration,

    lcfOpensScope,
    lcfClosesScope,

    lcfContainsExpression,
    lcfContainsStatement,

    lcfContainsError,
    lcfIncomplete,

    lcfContextDependsOnPreviousLine,
    lcfContextStable
  );

  TNEDLineContextFlags = set of TNEDLineContextFlagEnum;

{ Code elements }

  TNEDCodeElementKindEnum = (
    cekUnknown,
    cekToken,
    cekDeclaration,
    cekReference,
    cekStatement,
    cekExpression,
    cekType,
    cekBlock
  );

  TNEDCodeElement = packed record
    ID: Cardinal;
    ParentID: Cardinal;

    Kind: TNEDCodeElementKindEnum;

    SourceRange: TNEDSourceRange;
  end;

  TNEDSymbolReference = packed record
    SymbolID: Cardinal;

    SourceRange: TNEDSourceRange;
  end;

{ Line context }

  TNEDLineContext = packed record
    InState: TNEDParserState;
    OutState: TNEDParserState;

    Flags: TNEDLineContextFlags;

    Version: Cardinal;
  end;

  TNEDLineAnalysis = class
  public
    Context: TNEDLineContext;
    Tokens: TNEDLineTokens;
    //
    Elements: Array of TNEDCodeElement;
    Declarations: Array of TNEDSymbolReference;
    References: Array of TNEDSymbolReference;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    //
    function ContainsDeclaration(const ASymbolID: Cardinal): Boolean;
    //
    procedure AddElement(const AKind: TNEDCodeElementKindEnum; const ALocation: TNEDSourceLocation);
    procedure AddDeclaration(const ASymbolID: Cardinal; const ALocation: TNEDSourceLocation);
    procedure AddReference(const ASymbolID: Cardinal; const ALocation: TNEDSourceLocation);
  end;

//  TNEDCursorPosition = record
//    Line: Integer;
//    Column: Integer;
//    TokenIndex: Integer;
//  end;
//
//  TNEDAnalysisCursor = class
//  private
//    FPosition: TNEDCursorPosition;
//    FState: TNEDParserState;
//  public
//    procedure MoveNextToken;
//    procedure MovePreviousToken;
//
//    procedure MoveNextStatement;
//    procedure MovePreviousStatement;
//
//    procedure MoveIntoScope;
//    procedure MoveOutOfScope;
//
//    procedure MoveNextLine;
//    procedure MovePreviousLine;
//
//    property Position: TNEDCursorPosition read FPosition;
//    property State: TNEDParserState read FState;
//  end;

  TNEDParserKeywordRoleEnum = (
    pkrOther,
    pkrDeclaration,
    pkrType,
    pkrModifier,
    pkrSection,
    pkrStatement,
    pkrOperator,
    pkrLiteral,
    pkrStructural,
    pkrProcedure
  );

  TNEDParserKeywordActionEnum = (
    pkaNone,

    pkaOpenFrame,
    pkaPendingDeclaration,

    pkaBeginBlock,
    pkaEndBlock,
    pkaElse,

    pkaSetExpectation
  );

  TNEDEditorParserKeyword = class
  public
    Kind: TNEDStructuralFrameKindEnum;
    Role: TNEDParserKeywordRoleEnum;
    DeclarationKind: TNEDDeclarationKindEnum;
    Action: TNEDParserKeywordActionEnum;
    Expectation: TNEDParserExpectationEnum;
    ContextFlags: TNEDLineContextFlags;
  public
    constructor Create(const AKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum; const ADeclarationKind: TNEDDeclarationKindEnum;
                       const AAction: TNEDParserKeywordActionEnum; const AExpectation: TNEDParserExpectationEnum; const AContextFlags: TNEDLineContextFlags);
  end;

  TNEDParserKeyword = class
  public
    Text: TNEDString;
    Kind: TNEDStructuralFrameKindEnum;
    DeclarationKind: TNEDDeclarationKindEnum;
    Role: TNEDParserKeywordRoleEnum;
    Action: TNEDParserKeywordActionEnum;
    Expectation: TNEDParserExpectationEnum;
    ContextFlags: TNEDLineContextFlags;
    //
    destructor Destroy; override;
    //
    //
    class function StructuralFrameKindToString(const Value: TNEDStructuralFrameKindEnum): TNEDString;
    class function StringToStructuralFrameKind(Value: TNEDString): TNEDStructuralFrameKindEnum;
    //
    class function ParserKeywordRoleToString(const Value: TNEDParserKeywordRoleEnum): TNEDString;
    class function StringToParserKeywordRole(Value: TNEDString): TNEDParserKeywordRoleEnum;
    //
    class function ParserKeywordDeclarationKindToString(const Value: TNEDDeclarationKindEnum): TNEDString;
    class function StringToParserKeywordDeclarationKind(Value: TNEDString): TNEDDeclarationKindEnum;
    //
    class function ParserKeywordActionToString(const Value: TNEDParserKeywordActionEnum): TNEDString;
    class function StringToParserKeywordAction(Value: TNEDString): TNEDParserKeywordActionEnum;
    //
    class function ParserExpectationToString(const Value: TNEDParserExpectationEnum): TNEDString;
    class function StringToParserExpectation(Value: TNEDString): TNEDParserExpectationEnum;
    //
    class function LineContextFlagsToString(const Value: TNEDLineContextFlags): TNEDString;
    class function StringToLineContextFlags(Value: String): TNEDLineContextFlags;
  end;

  TNEDParserConfig = class
  private
    FKeywords: TObjectList<TNEDParserKeyword>;
    FCaseSensitive: Boolean;
    //
    function GetKeyword(const AText: TNEDString): TNEDParserKeyword;
  public
    constructor Create;
    destructor Destroy; override;
    procedure Assign(const ASource: TNEDParserConfig); overload;
    procedure Assign(const ASource: TNEDEditorHighlightSettings); overload;
    //
    procedure Clear;
    procedure Reset;
    //
    function AddKeyword(const AKeyword: TNEDParserKeyword): TNEDParserKeyword; overload;
    //function AddKeyword(const AText: TNEDString; const AKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum): TNEDParserKeyword; overload;
    function AddKeyword(const AText: TNEDString; const AFrameKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum; const ADeclarationKind: TNEDDeclarationKindEnum;
                        const AAction: TNEDParserKeywordActionEnum; const AExpectation: TNEDParserExpectationEnum; const AContextFlags: TNEDLineContextFlags): TNEDParserKeyword; overload;

    function FindKeyword(const AText: TNEDString): TNEDParserKeyword;
    //
    property Keywords: TObjectList<TNEDParserKeyword> read FKeywords;
    property CaseSensitive: Boolean read FCaseSensitive write FCaseSensitive;
  end;

{ Parser }

  TNEDParser = class
  private
    FConfig: TNEDParserConfig;
    FSemanticModel: TNEDSemanticModel;
    FVersion: Cardinal;

    function GetTokenText(const AText: TNEDString; const AToken: TNEDTextToken): TNEDString;
    function IsToken(const AText: TNEDString; const AToken: TNEDTextToken; const AValue: TNEDString): Boolean;
    function IsTokenKind(const AToken: TNEDTextToken; const AKind: TNEDTextTokenKindEnum): Boolean;
    function TokenLocation(const ALine: Integer; const AToken: TNEDTextToken): TNEDSourceLocation;
    function TokenRange(const ALine: Integer; const AToken: TNEDTextToken): TNEDSourceRange;
    function IsInsideRange(const AToken: TNEDTextToken; const AStartOffset, AEndOffset: Integer): Boolean;
    function IsTokenOfComplexType(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis; out ComplexTypeKind: TNEDParserKeywordRoleEnum): Boolean;
    function GetFrameScopeKind(const AKind: TNEDStructuralFrameKindEnum): TNEDScopeKindEnum;
    function GetDeclarationSymbolKind(const AKind: TNEDStructuralFrameKindEnum): TNEDSymbolKindEnum;
    function CreateScopeID(const AParentScopeID: Cardinal; const AFrame: TNEDStructuralFrame): Cardinal;
    function CalculateStateID(const AState: TNEDParserState): Cardinal;
    function DeclarationKindToSymbolKind(const AKind: TNEDDeclarationKindEnum): TNEDSymbolKindEnum;
    function TokenKindToSymbolKind(const AKind: TNEDTextTokenKindEnum): TNEDSymbolKindEnum;
    //
    procedure PushFrame(var AState: TNEDParserState; const AKind: TNEDStructuralFrameKindEnum; const AName: TNEDString; const ALocation: TNEDSourceLocation);
    procedure PopFrame(var AState: TNEDParserState);
    procedure ProcessKeyword(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
    procedure ProcessIdentifier(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
    procedure ProcessOperator(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
    procedure ProcessToken(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
    procedure UpdateExpectation(const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState);
    //
    function CreateScope(const AParentScopeID: Cardinal; const AKind: TNEDScopeKindEnum; const AName: TNEDString; const AFrame: TNEDStructuralFrame): TNEDScope; //; const ALocation: TNEDSourceLocation): TNEDScope;
    function FindScope(const AScopeID: Cardinal): TNEDScope;
    function FindSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
    function AddSymbol(const AScopeID: Cardinal; const AName: TNEDString; const AKind: TNEDSymbolKindEnum; const ADeclaration: TNEDSourceLocation): TNEDSymbol;
    function ResolveSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
    //
    function ContainsDeclaration(const AScopeID: Cardinal; const AName: TNEDString; const AAnalysis: TNEDLineAnalysis): Boolean;
    //function FindDeclaration(const AName: String): ;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Reset;
    //
    class function InitialState: TNEDParserState; static;
    //
    procedure ParseRange(const ALine: Integer; const AText: TNEDString; const ATokens: TNEDTextTokenList; const AStartOffset, AEndOffset: Integer; const AInState: TNEDParserState; out AAnalysis: TNEDLineAnalysis);
    function StatesEqual(const ALeft, ARight: TNEDParserState): Boolean;
    //
    property Config: TNEDParserConfig read FConfig;
    property SemanticModel: TNEDSemanticModel read FSemanticModel;
    property Version: Cardinal read FVersion;
  end;

implementation

{ TNEDStructuralStack }

procedure TNEDStructuralStack.Clear;
var
  i: Integer;
begin
  for i := 0 to High(FFrames) do begin
    FFrames[i].Name := '';
  end;
  SetLength(FFrames, 0);

//  FFrames := Nil;
end;

procedure TNEDStructuralStack.Push(const AFrame: TNEDStructuralFrame);
var
  N: Integer;
begin
  N := Length(FFrames);
  SetLength(FFrames, N + 1);
  FFrames[N] := AFrame; // copy of record
end;

function TNEDStructuralStack.Pop(out AFrame: TNEDStructuralFrame): Boolean;
var
  N: Integer;
begin
  N := Length(FFrames);
  if N = 0 then begin
    AFrame := Default(TNEDStructuralFrame); // not FillChar
    Result := False;
    Exit;
  end;

  AFrame := FFrames[N - 1]; // copy of record
  SetLength(FFrames, N - 1);
  Result := True;
end;

function TNEDStructuralStack.Peek(out AFrame: TNEDStructuralFrame): Boolean;
var
  N: Integer;
begin
  N := Length(FFrames);
  if N = 0 then begin
    AFrame := Default(TNEDStructuralFrame); // not FillChar
    Result := False;
    Exit;
  end;

  AFrame := FFrames[N - 1]; // copy of record
  Result := True;
end;

function TNEDStructuralStack.Find(const AKind: TNEDStructuralFrameKindEnum; out AFrame: TNEDStructuralFrame): Boolean;
var
  I: Integer;
begin
  for I := Length(FFrames) - 1 downto 0 do begin
    if FFrames[I].Kind = AKind then begin
      AFrame := FFrames[I]; // copy of record
      Result := True;
      Exit;
    end;
  end;

  AFrame := Default(TNEDStructuralFrame); // not FillChar
  Result := False;
end;

function TNEDStructuralStack.Contains(const AKind: TNEDStructuralFrameKindEnum): Boolean;
var
  Dummy: TNEDStructuralFrame;
begin
  Result := Find(AKind, Dummy);
end;

function TNEDStructuralStack.GetCount: Integer;
begin
  Result := Length(FFrames);
end;

function TNEDStructuralStack.GetFrame(AIndex: Integer): TNEDStructuralFrame;
begin
  Result := FFrames[AIndex];
end;

{ TNEDSymbol }

destructor TNEDSymbol.Destroy;
begin
  Name := '';
  OwnerScope := Nil;
  OwnerSymbol := Nil;
  inherited;
end;

{ TNEDScope }

destructor TNEDScope.Destroy;
begin
  Name := '';
  Parent := Nil;
  OwnerSymbol := Nil;
  inherited;
end;

{ TNEDSemanticModel }

constructor TNEDSemanticModel.Create;
begin
  inherited Create;

  FSymbols := TObjectList<TNEDSymbol>.Create(True);
  FScopes := TObjectList<TNEDScope>.Create(True);
end;

destructor TNEDSemanticModel.Destroy;
begin
  Clear;
  FSymbols.Free;
  FScopes.Free;
  inherited;
end;

procedure TNEDSemanticModel.Clear;
var
  Scope: TNEDScope;
begin
  FSymbols.Clear;
  FScopes.Clear;

  FNextSymbolID := 0;

  // Global scope. Its ID is always zero.
  Scope := TNEDScope.Create;
  Scope.ID := 0;
  Scope.Kind := skGlobal;
  Scope.Name := '';
  Scope.Parent := Nil;
  Scope.OwnerSymbol := Nil;

  FScopes.Add(Scope);
end;


function TNEDSemanticModel.FindScope(const AScopeID: Cardinal): TNEDScope;
var
  I: Integer;
begin
  Result := Nil;

  for I := 0 to FScopes.Count - 1 do
    if FScopes[I].ID = AScopeID then
      Exit(FScopes[I]);
end;

function TNEDSemanticModel.AddScope(const AScopeID, AParentScopeID: Cardinal; const AKind: TNEDScopeKindEnum; const AName: TNEDString): TNEDScope;
var
  ParentScope: TNEDScope;
begin
  // Reuse an existing scope when incremental parsing encounters the same structural scope again
  Result := FindScope(AScopeID);

  if Result <> Nil then begin
    Result.Kind := AKind;
    Result.Name := AName;

    if AScopeID <> 0 then
      Result.Parent := FindScope(AParentScopeID);

    Exit;
  end;

  ParentScope := FindScope(AParentScopeID);

  Result := TNEDScope.Create;
  Result.ID := AScopeID;
  Result.Kind := AKind;
  Result.Name := AName;
  Result.Parent := ParentScope;
  Result.OwnerSymbol := Nil;

  FScopes.Add(Result);
end;

function TNEDSemanticModel.FindSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
var
  I: Integer;
  Symbol: TNEDSymbol;
begin
  Result := Nil;

  for I := 0 to FSymbols.Count - 1 do begin
    Symbol := FSymbols[I];

    if (Symbol.OwnerScope <> Nil) and (Symbol.OwnerScope.ID = AScopeID) and SameText(String(Symbol.Name), String(AName)) then
      Exit(Symbol);
  end;
end;

function TNEDSemanticModel.FindSymbolByID(const ASymbolID: Cardinal): TNEDSymbol;
var
  I: Integer;
begin
  Result := Nil;

  if ASymbolID = 0 then
    Exit;

  for I := 0 to FSymbols.Count - 1 do
    if FSymbols[I].ID = ASymbolID then
      Exit(FSymbols[I]);
end;

function TNEDSemanticModel.AddSymbol(const AScopeID: Cardinal; const AName: TNEDString; const AKind: TNEDSymbolKindEnum; const ADeclaration: TNEDSourceLocation): TNEDSymbol;
var
  I: Integer;
  Scope: TNEDScope;
  Symbol: TNEDSymbol;
begin
  Scope := FindScope(AScopeID);

  if Scope = Nil then
    Exit(Nil);

  // Reuse an existing symbol at the same declaration location.
  for I := 0 to FSymbols.Count - 1 do begin
    Symbol := FSymbols[I];

    if (Symbol.OwnerScope = Scope) and
       (Symbol.Declaration.Line = ADeclaration.Line) and
       (Symbol.Declaration.Column = ADeclaration.Column) and
       SameText(String(Symbol.Name), String(AName)) then
    begin
      Symbol.Kind := AKind;
      Symbol.Declaration := ADeclaration;
      Exit(Symbol);
    end;
  end;

  Result := TNEDSymbol.Create;

  Inc(FNextSymbolID);

  // Zero is reserved as an invalid/unassigned symbol ID.
  if FNextSymbolID = 0 then
    Inc(FNextSymbolID);

  Result.ID := FNextSymbolID;
  Result.Name := AName;
  Result.Kind := AKind;
  Result.SymbolTypeID := 0;
  Result.Declaration := ADeclaration;
  Result.OwnerScope := Scope;
  Result.OwnerSymbol := Scope.OwnerSymbol;

  FSymbols.Add(Result);
end;

function TNEDSemanticModel.ResolveSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
var
  Scope: TNEDScope;
begin
  Result := Nil;

  Scope := FindScope(AScopeID);

  while Scope <> Nil do begin
    Result := FindSymbol(Scope.ID, AName);

    if Result <> Nil then
      Exit;

    Scope := Scope.Parent;
  end;
end;

{ TNEDLineAnalysis }

constructor TNEDLineAnalysis.Create;
begin
  Tokens := TNEDLineTokens.Create;
  Clear;
end;

destructor TNEDLineAnalysis.Destroy;
begin
  Clear;
  Tokens.Free;
  inherited;
end;

procedure TNEDLineAnalysis.Clear;
begin
  Tokens.Clear;
  Context := Default(TNEDLineContext);
  Context.InState.Lexical.StringDelimiter := #0;
  Context.InState.Lexical.CommentEndDelimiter := '';
  Context.InState.Lexical.DirectiveEndDelimiter := '';
  Context.InState.Lexical.CompilerVariableEndDelimiter := '';
  Context.InState.Structural.Stack.Clear;
  Context.InState.Structural.PendingName := '';
  //FillChar(Context, SizeOf(TNEDLineContext), 0);
  SetLength(Elements, 0);
  SetLength(Declarations, 0);
  SetLength(References, 0);
end;

function TNEDLineAnalysis.ContainsDeclaration(const ASymbolID: Cardinal): Boolean;
var
  Symbol: TNEDSymbol;
  I: Integer;
begin
  Result := False;
  for I := 0 to High(Declarations) do begin
    if Declarations[I].SymbolID = Symbol.ID then
      Exit(True);
  end;
end;

procedure TNEDLineAnalysis.AddElement(const AKind: TNEDCodeElementKindEnum; const ALocation: TNEDSourceLocation);
var
  N: Integer;
begin
  if ALocation.Length <= 0 then
    Exit;

  N := Length(Elements);
  SetLength(Elements, N + 1);
  Elements[N].Kind := AKind;
  Elements[N].SourceRange.StartPos := ALocation;
  Elements[N].SourceRange.EndPos := ALocation;
  Inc(Elements[N].SourceRange.EndPos.Column, ALocation.Length);
  Elements[N].SourceRange.EndPos.Length := 0;
end;

procedure TNEDLineAnalysis.AddDeclaration(const ASymbolID: Cardinal; const ALocation: TNEDSourceLocation);
var
  N: Integer;
begin
  N := Length(Declarations);
  SetLength(Declarations, N + 1);
  Declarations[N].SymbolID := ASymbolID;
  Declarations[N].SourceRange.StartPos := ALocation;
  Declarations[N].SourceRange.EndPos := ALocation;
  Inc(Declarations[N].SourceRange.EndPos.Column, ALocation.Length);
  Declarations[N].SourceRange.EndPos.Length := 0;
end;

procedure TNEDLineAnalysis.AddReference(const ASymbolID: Cardinal; const ALocation: TNEDSourceLocation);
var
  N: Integer;
begin
  N := Length(References);
  SetLength(References, N + 1);
  References[N].SymbolID := ASymbolID;
  References[N].SourceRange.StartPos := ALocation;
  References[N].SourceRange.EndPos := ALocation;
  Inc(References[N].SourceRange.EndPos.Column, ALocation.Length);
  References[N].SourceRange.EndPos.Length := 0;
end;

{ TNEDEditorParserKeyword }

constructor TNEDEditorParserKeyword.Create(const AKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum; const ADeclarationKind: TNEDDeclarationKindEnum;
  const AAction: TNEDParserKeywordActionEnum; const AExpectation: TNEDParserExpectationEnum; const AContextFlags: TNEDLineContextFlags);
begin
  inherited Create;
  Kind := AKind;
  Role := ARole;
  DeclarationKind := ADeclarationKind;
  Action := AAction;
  Expectation := AExpectation;
  ContextFlags := AContextFlags;
end;

{ TNEDParserKeyword }

destructor TNEDParserKeyword.Destroy;
begin
  Text := '';
  inherited;
end;

class function TNEDParserKeyword.StructuralFrameKindToString(const Value: TNEDStructuralFrameKindEnum): TNEDString;
begin
  case Value of
    sfkUnknown   : Result := 'Unknown';

    sfkProject   : Result := 'Project';
    sfkCode      : Result := 'Code';
    sfkNamespace : Result := 'Namespace';

    sfkObject    : Result := 'Object';
    sfkLibrary   : Result := 'Library';
    sfkAssembly  : Result := 'Assembly';
    sfkClass     : Result := 'Class';
    sfkStructure : Result := 'Structure';
    sfkRecord    : Result := 'Record';
    sfkUnion     : Result := 'Union';
    sfkInterface : Result := 'Interface';
    sfkEnum      : Result := 'Enum';

    sfkProcedure : Result := 'Procedure';
    sfkFunction  : Result := 'Function';

    sfkBeginBlock: Result := 'BeginBlock';

    sfkIf        : Result := 'If';
    sfkElse      : Result := 'Else';

    sfkCase      : Result := 'Case';
    sfkCaseBranch: Result := 'CaseBranch';

    sfkFor       : Result := 'For';
    sfkWhile     : Result := 'While';
    sfkRepeat    : Result := 'Repeat';

    sfkWith      : Result := 'With';

    sfkTry       : Result := 'Try';
    sfkExcept    : Result := 'Except';
    sfkFinally   : Result := 'Finally';
  else
    Result := 'Unknown';
  end;
end;

class function TNEDParserKeyword.StringToStructuralFrameKind(Value: TNEDString): TNEDStructuralFrameKindEnum;
begin
  Value := LowerCase(Value);
  Result := sfkUnknown;
  //
  if Value = 'project' then
    Result := sfkProject
  else if Value = 'code' then
    Result := sfkCode
  else if Value = 'namespace' then
    Result := sfkNamespace
  else if Value = 'object' then
    Result := sfkObject
  else if Value = 'library' then
    Result := sfkLibrary
  else if Value = 'assembly' then
    Result := sfkAssembly
  else if Value = 'class' then
    Result := sfkClass
  else if Value = 'structure' then
    Result := sfkStructure
  else if Value = 'record' then
    Result := sfkRecord
  else if Value = 'union' then
    Result := sfkUnion
  else if Value = 'interface' then
    Result := sfkInterface
  else if Value = 'enum' then
    Result := sfkEnum
  else if Value = 'procedure' then
    Result := sfkProcedure
  else if Value = 'function' then
    Result := sfkFunction
  else if Value = 'beginblock' then
    Result := sfkBeginBlock
  else if Value = 'if' then
    Result := sfkIf
  else if Value = 'else' then
    Result := sfkElse
  else if Value = 'case' then
    Result := sfkCase
  else if Value = 'casebranch' then
    Result := sfkCaseBranch
  else if Value = 'for' then
    Result := sfkFor
  else if Value = 'while' then
    Result := sfkWhile
  else if Value = 'repeat' then
    Result := sfkRepeat
  else if Value = 'with' then
    Result := sfkWith
  else if Value = 'try' then
    Result := sfkTry
  else if Value = 'except' then
    Result := sfkExcept
  else if Value = 'finally' then
    Result := sfkFinally;
end;

class function TNEDParserKeyword.ParserKeywordRoleToString(const Value: TNEDParserKeywordRoleEnum): TNEDString;
begin
  case Value of
    pkrOther      : Result := 'Other';
    pkrDeclaration: Result := 'Declaration';
    pkrType       : Result := 'Type';
    pkrModifier   : Result := 'Modifier';
    pkrSection    : Result := 'Section';
    pkrStatement  : Result := 'Statement';
    pkrOperator   : Result := 'Operator';
    pkrLiteral    : Result := 'Literal';
    pkrStructural : Result := 'Structural';
  else
    Result := 'Other';
  end;
end;

class function TNEDParserKeyword.StringToParserKeywordRole(Value: TNEDString): TNEDParserKeywordRoleEnum;
begin
  Value := LowerCase(Value);
  Result := pkrOther;
  //
  if Value = 'declaration' then
    Result := pkrDeclaration
  else if Value = 'type' then
    Result := pkrType
  else if Value = 'modifier' then
    Result := pkrModifier
  else if Value = 'section' then
    Result := pkrSection
  else if Value = 'statement' then
    Result := pkrStatement
  else if Value = 'operator' then
    Result := pkrOperator
  else if Value = 'literal' then
    Result := pkrLiteral
  else if Value = 'structural' then
    Result := pkrStructural;
end;

class function TNEDParserKeyword.ParserKeywordDeclarationKindToString(const Value: TNEDDeclarationKindEnum): TNEDString;
begin
  case Value of
    ndkVariable : Result := 'Variable';
    ndkConstant : Result := 'Constant';
    ndkType     : Result := 'Type';
    ndkProperty : Result := 'Property';
    ndkField    : Result := 'Field';
    ndkParameter: Result := 'Parameter';
    ndkProcedure: Result := 'Procedure';
    ndkFunction : Result := 'Function';
    ndkNamespace: Result := 'Namespace';
  else
    Result := 'None';
  end;
end;

class function TNEDParserKeyword.StringToParserKeywordDeclarationKind(Value: TNEDString): TNEDDeclarationKindEnum;
begin
  Value := LowerCase(Value);
  Result := ndkNone;
  //
  if Value = 'variable' then
    Result := ndkVariable
  else if Value = 'constant' then
    Result := ndkConstant
  else if Value = 'type' then
    Result := ndkType
  else if Value = 'property' then
    Result := ndkProperty
  else if Value = 'field' then
    Result := ndkField
  else if Value = 'parameter' then
    Result := ndkParameter
  else if Value = 'procedure' then
    Result := ndkProcedure
  else if Value = 'function' then
    Result := ndkFunction
  else if Value = 'namespace' then
    Result := ndkNamespace;
end;

class function TNEDParserKeyword.ParserKeywordActionToString(const Value: TNEDParserKeywordActionEnum): TNEDString;
begin
  case Value of
    pkaNone      : Result := 'None';
    pkaOpenFrame : Result := 'OpenFrame';
    pkaPendingDeclaration: Result := 'PendingDeclaration';
    pkaBeginBlock: Result := 'BeginBlock';
    pkaEndBlock  : Result := 'EndBlock';
    pkaElse      : Result := 'Else';
    pkaSetExpectation    : Result := 'SetExpectation';
  end;
end;

class function TNEDParserKeyword.StringToParserKeywordAction(Value: TNEDString): TNEDParserKeywordActionEnum;
begin
  Value := LowerCase(Value);
  Result := pkaNone;
  //
  if Value = 'openframe' then
    Result := pkaOpenFrame
  else if Value = 'pendingdeclaration' then
    Result := pkaPendingDeclaration
  else if Value = 'beginblock' then
    Result := pkaBeginBlock
  else if Value = 'endblock' then
    Result := pkaEndBlock
  else if Value = 'else' then
    Result := pkaElse
  else if Value = 'setexpectation' then
    Result := pkaSetExpectation;
end;

class function TNEDParserKeyword.ParserExpectationToString(const Value: TNEDParserExpectationEnum): TNEDString;
begin
  case Value of
    peNone       : Result := 'None';
    peDeclaration: Result := 'Declaration';
    peType       : Result := 'Type';
    peIdentifier : Result := 'Identifier';
    peExpression : Result := 'Expression';
    peStatement  : Result := 'Statement';
    peParameter  : Result := 'Parameter';
    peMember     : Result := 'Member';
    peOperator   : Result := 'Operator';
    peThen       : Result := 'Then';
    peElse       : Result := 'Else';
    peEnd        : Result := 'End';
  end;
end;

class function TNEDParserKeyword.StringToParserExpectation(Value: TNEDString): TNEDParserExpectationEnum;
begin
  Value := LowerCase(Value);
  Result := peNone;
  //
  if Value = 'declaration' then
    Result := peDeclaration
  else if Value = 'type' then
    Result := peType
  else if Value = 'identifier' then
    Result := peIdentifier
  else if Value = 'expression' then
    Result := peExpression
  else if Value = 'statement' then
    Result := peStatement
  else if Value = 'parameter' then
    Result := peParameter
  else if Value = 'member' then
    Result := peMember
  else if Value = 'operator' then
    Result := peOperator
  else if Value = 'then' then
    Result := peThen
  else if Value = 'else' then
    Result := peElse
  else if Value = 'end' then
    Result := peEnd;
end;

class function TNEDParserKeyword.LineContextFlagsToString(const Value: TNEDLineContextFlags): TNEDString;
begin
  Result := '';
  //
  if lcfContainsDeclaration in Value then
    Result := Result + 'ContainsDeclaration;';

  if lcfContainsReference in Value then
    Result := Result + 'ContainsReference;';

  if lcfContainsTypeDeclaration in Value then
    Result := Result + 'ContainsTypeDeclaration;';

  if lcfContainsClassDeclaration in Value then
    Result := Result + 'ContainsClassDeclaration;';

  if lcfContainsStructureDeclaration in Value then
    Result := Result + 'ContainsStructureDeclaration;';

  if lcfContainsProcedureDeclaration in Value then
    Result := Result + 'ContainsProcedureDeclaration;';

  if lcfContainsFunctionDeclaration in Value then
    Result := Result + 'ContainsFunctionDeclaration;';

  if lcfOpensScope in Value then
    Result := Result + 'OpensScope;';

  if lcfClosesScope in Value then
    Result := Result + 'ClosesScope;';

  if lcfContainsExpression in Value then
    Result := Result + 'ContainsExpression;';

  if lcfContainsStatement in Value then
    Result := Result + 'ContainsStatement;';

  if lcfContainsError in Value then
    Result := Result + 'ContainsError;';

  if lcfIncomplete in Value then
    Result := Result + 'Incomplete;';

  if lcfContextDependsOnPreviousLine in Value then
    Result := Result + 'ContextDependsOnPreviousLine;';

  if lcfContextStable in Value then
    Result := Result + 'ContextStable;';
end;

class function TNEDParserKeyword.StringToLineContextFlags(Value: String): TNEDLineContextFlags;
begin
  Value := LowerCase(Value);
  Result := [];
  //
  if Value.Contains('containsdeclaration') then
    Include(Result, lcfContainsDeclaration);

  if Value.Contains('containsreference') then
    Include(Result, lcfContainsReference);

  if Value.Contains('containstypedeclaration') then
    Include(Result, lcfContainsTypeDeclaration);

  if Value.Contains('containsclassdeclaration') then
    Include(Result, lcfContainsClassDeclaration);

  if Value.Contains('containsstructuredeclaration') then
    Include(Result, lcfContainsStructureDeclaration);

  if Value.Contains('containsproceduredeclaration') then
    Include(Result, lcfContainsProcedureDeclaration);

  if Value.Contains('containsfunctiondeclaration') then
    Include(Result, lcfContainsFunctionDeclaration);

  if Value.Contains('opensscope') then
    Include(Result, lcfOpensScope);

  if Value.Contains('closesscope') then
    Include(Result, lcfClosesScope);

  if Value.Contains('containsexpression') then
    Include(Result, lcfContainsExpression);

  if Value.Contains('containsstatement') then
    Include(Result, lcfContainsStatement);

  if Value.Contains('containserror') then
    Include(Result, lcfContainsError);

  if Value.Contains('incomplete') then
    Include(Result, lcfIncomplete);

  if Value.Contains('contextdependsonpreviousline') then
    Include(Result, lcfContextDependsOnPreviousLine);

  if Value.Contains('contextstable') then
    Include(Result, lcfContextStable);
end;

{ TNEDParserConfig }

constructor TNEDParserConfig.Create;
begin
  inherited Create;
  FKeywords := TObjectList<TNEDParserKeyword>.Create(True);
  Reset;
end;

destructor TNEDParserConfig.Destroy;
begin
  Clear;
  FKeywords.Free;
  inherited Destroy;
end;

procedure TNEDParserConfig.Assign(const ASource: TNEDParserConfig);
var
  I: Integer;
begin
  if ASource = Nil then
    Exit;

  FKeywords.Clear;
  FCaseSensitive := ASource.CaseSensitive;

  for I := 0 to ASource.Keywords.Count - 1 do begin
    AddKeyword(ASource.Keywords[I]);
  end;
end;

procedure TNEDParserConfig.Assign(const ASource: TNEDEditorHighlightSettings);
var
  I: Integer;
  Keyword: TNEDString;
  KeywordKind: TNEDStructuralFrameKindEnum;
  KeywordRole: TNEDParserKeywordRoleEnum;
  KeywordDeclarationKind: TNEDDeclarationKindEnum;
  KeywordAction: TNEDParserKeywordActionEnum;
  KeywordExpectation: TNEDParserExpectationEnum;
  KeywordContextFlags: TNEDLineContextFlags;
begin
  if ASource = Nil then
    Exit;

  FKeywords.Clear;
  FCaseSensitive := ASource.CaseSensitive;

  for i := 0 to ASource.Keywords.Count - 1 do begin
    Keyword := ASource.Keywords.Strings[i];
    KeywordKind := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).Kind;
    KeywordRole := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).Role;
    KeywordDeclarationKind := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).DeclarationKind;
    KeywordAction := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).Action;
    KeywordExpectation := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).Expectation;
    KeywordContextFlags := TNEDEditorParserKeyword(ASource.Keywords.Objects[i]).ContextFlags;
    //
    AddKeyword(Keyword, KeywordKind, KeywordRole, KeywordDeclarationKind, KeywordAction, KeywordExpectation, KeywordContextFlags);
    Keyword := '';
  end;
end;

function TNEDParserConfig.GetKeyword(const AText: TNEDString): TNEDParserKeyword;
var
  I: Integer;
  S1: TNEDString;
  S2: TNEDString;
begin
  Result := nil;

  for I := 0 to FKeywords.Count - 1 do begin
    S1 := FKeywords[I].Text;
    S2 := AText;

    if not FCaseSensitive then begin
      S1 := TNEDString(AnsiLowerCase(TNEDString(S1)));
      S2 := TNEDString(AnsiLowerCase(TNEDString(S2)));
    end;

    if S1 = S2 then begin
      Result := FKeywords[I];
      Exit;
    end;
  end;
end;

procedure TNEDParserConfig.Clear;
begin
  FKeywords.Clear;
  FCaseSensitive := False;
end;

procedure TNEDParserConfig.Reset;
begin
  FKeywords.Clear;
  FCaseSensitive := False;

  // operators
  AddKeyword('and',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('as',        sfkUnknown, pkrOperator, ndkNone, pkaSetExpectation, peType, []);
  AddKeyword('div',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('in',        sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('is',        sfkUnknown, pkrOperator, ndkNone, pkaSetExpectation, peType, []);
  AddKeyword('mod',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('not',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('of',        sfkUnknown, pkrOperator, ndkNone, pkaSetExpectation, peType, []);
  AddKeyword('or',        sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('shl',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('shr',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('to',        sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);
  AddKeyword('xor',       sfkUnknown, pkrOperator, ndkNone, pkaNone, peNone, []);

  // literals and special predefined values
  AddKeyword('nil',       sfkUnknown, pkrLiteral, ndkNone, pkaNone, peNone, []);
  AddKeyword('result',    sfkUnknown, pkrLiteral, ndkNone, pkaNone, peNone, []);

  // type-related keywords
  AddKeyword('array',     sfkUnknown, pkrType, ndkNone, pkaNone, peNone, []);
  AddKeyword('packed',    sfkUnknown, pkrType, ndkNone, pkaNone, peNone, []);
  AddKeyword('record',    sfkRecord,  pkrStructural, ndkNone, pkaOpenFrame, peNone, [lcfContainsTypeDeclaration, lcfOpensScope]);
  AddKeyword('set',       sfkUnknown, pkrType, ndkNone, pkaNone, peNone, []);
  AddKeyword('string',    sfkUnknown, pkrType, ndkNone, pkaNone, peNone, []);

  // declaration keywords
  AddKeyword('const',          sfkUnknown, pkrDeclaration, ndkConstant, pkaSetExpectation, peDeclaration, []);
  AddKeyword('label',          sfkUnknown, pkrDeclaration, ndkNone, pkaSetExpectation, peDeclaration, []);
  AddKeyword('resourcestring', sfkUnknown, pkrDeclaration, ndkNone, pkaSetExpectation, peDeclaration, []);
  AddKeyword('threadvar',      sfkUnknown, pkrDeclaration, ndkNone, pkaSetExpectation, peDeclaration, []);
  AddKeyword('type',           sfkUnknown, pkrDeclaration, ndkType, pkaSetExpectation, peDeclaration, []);
  AddKeyword('var',            sfkUnknown, pkrDeclaration, ndkVariable, pkaSetExpectation, peDeclaration, []);


  // structural declarations
  AddKeyword('class',         sfkClass,     pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfContainsClassDeclaration, lcfContainsTypeDeclaration, lcfOpensScope]);
  AddKeyword('code',          sfkCode,      pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfOpensScope]);
  AddKeyword('constructor',   sfkProcedure, pkrDeclaration, ndkProcedure, pkaPendingDeclaration, peIdentifier, [lcfContainsProcedureDeclaration, lcfContainsDeclaration]);
  AddKeyword('destructor',    sfkProcedure, pkrDeclaration, ndkProcedure, pkaPendingDeclaration, peIdentifier, [lcfContainsProcedureDeclaration, lcfContainsDeclaration]);
  AddKeyword('dispinterface', sfkInterface, pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfContainsTypeDeclaration, lcfOpensScope]);
//  AddKeyword('function',      sfkFunction,   pkrStructural);
  AddKeyword('interface',     sfkInterface, pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfContainsTypeDeclaration, lcfOpensScope]);
  AddKeyword('object',        sfkObject,    pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfContainsTypeDeclaration, lcfOpensScope]);
//  AddKeyword('procedure',     sfkProcedure,  pkrStructural);
//  AddKeyword('program',       sfkProgram,    pkrStructural);
  AddKeyword('library',       sfkLibrary,   pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfOpensScope]);
  AddKeyword('project',       sfkProject,   pkrStructural, ndkNone,  pkaOpenFrame, peNone, [lcfOpensScope]);


  // structural blocks and control flow
  AddKeyword('begin',   sfkBeginBlock, pkrStructural, ndkNone, pkaBeginBlock, peStatement,  [lcfOpensScope, lcfContainsStatement]);
  AddKeyword('case',    sfkCase,       pkrStructural, ndkNone, pkaOpenFrame,  peExpression, [lcfContainsStatement]);
  AddKeyword('else',    sfkElse,       pkrStructural, ndkNone, pkaElse,       peStatement,  [lcfContainsStatement]);
  AddKeyword('end',     sfkUnknown,    pkrStructural, ndkNone, pkaEndBlock,   peNone,       [lcfClosesScope]);
  AddKeyword('except',  sfkExcept,     pkrStructural, ndkNone, pkaOpenFrame,  peNone,       [lcfContainsStatement]);
  AddKeyword('finally', sfkFinally,    pkrStructural, ndkNone, pkaOpenFrame,  peNone,       [lcfContainsStatement]);
  AddKeyword('for',     sfkFor,        pkrStructural, ndkNone, pkaOpenFrame,  peIdentifier, [lcfContainsStatement]);
  AddKeyword('if',      sfkIf,         pkrStructural, ndkNone, pkaOpenFrame,  peExpression, [lcfContainsStatement]);
  AddKeyword('repeat',  sfkRepeat,     pkrStructural, ndkNone, pkaOpenFrame,  peStatement,  [lcfContainsStatement]);
  AddKeyword('try',     sfkTry,        pkrStructural, ndkNone, pkaOpenFrame,  peStatement,  [lcfContainsStatement, lcfOpensScope]);
  AddKeyword('while',   sfkWhile,      pkrStructural, ndkNone, pkaOpenFrame,  peExpression, [lcfContainsStatement]);
  AddKeyword('with',    sfkWith,       pkrStructural, ndkNone, pkaOpenFrame,  peExpression, [lcfContainsStatement]);

  // contextual control-flow keywords
  AddKeyword('do',    sfkUnknown, pkrStructural, ndkNone, pkaSetExpectation, peStatement,  []);
  AddKeyword('then',  sfkUnknown, pkrStructural, ndkNone, pkaSetExpectation, peStatement,  []);
  AddKeyword('until', sfkUnknown, pkrStructural, ndkNone, pkaSetExpectation, peExpression, []);

  // Assembly
  AddKeyword('asm', sfkAssembly, pkrStructural, ndkNone, pkaOpenFrame, peNone, [lcfOpensScope]);

  // statements and control transfer
  AddKeyword('break',     sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('defer',     sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('exit',      sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('goto',      sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('inherited', sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('raise',     sfkUnknown, pkrStatement, ndkNone, pkaNone, peNone, [lcfContainsStatement]);
  AddKeyword('return',    sfkUnknown, pkrStatement, ndkNone, pkaSetExpectation, peExpression, [lcfContainsStatement]);

  // modifiers and member access
  AddKeyword('default',   sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('export',    sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('exports',   sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('inline',    sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('out',       sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('private',   sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('protected', sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('public',    sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('read',      sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);
  AddKeyword('write',     sfkUnknown, pkrModifier, ndkNone, pkaNone, peNone, []);

  // module, and initialization sections
  AddKeyword('finalization',   sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);
  AddKeyword('init',           sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);
  AddKeyword('initialization', sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);
  AddKeyword('import',         sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);
  AddKeyword('imports',        sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);
  AddKeyword('uses',           sfkUnknown, pkrSection, ndkNone, pkaNone, peNone, []);

  // remaining contextual keywords
  AddKeyword('property', sfkUnknown, pkrDeclaration, ndkProperty, pkaSetExpectation, peDeclaration, []);
end;

function TNEDParserConfig.AddKeyword(const AKeyword: TNEDParserKeyword): TNEDParserKeyword;
begin
  //Result := AddKeyword(AKeyword.Text, AKeyword.Kind, AKeyword.Role);
  Result := AddKeyword(AKeyword.Text, AKeyword.Kind, AKeyword.Role, AKeyword.DeclarationKind, AKeyword.Action, AKeyword.Expectation, AKeyword.ContextFlags);
end;

//function TNEDParserConfig.AddKeyword(const AText: TNEDString; const AKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum): TNEDParserKeyword;
//begin
//  Result := AddKeyword(AText, AKind, ARole, pkaNone, peNone, []);
//end;

function TNEDParserConfig.AddKeyword(const AText: TNEDString; const AFrameKind: TNEDStructuralFrameKindEnum; const ARole: TNEDParserKeywordRoleEnum; const ADeclarationKind: TNEDDeclarationKindEnum;
  const AAction: TNEDParserKeywordActionEnum; const AExpectation: TNEDParserExpectationEnum; const AContextFlags: TNEDLineContextFlags): TNEDParserKeyword;
begin
  Result := TNEDParserKeyword.Create;

  Result.Text := AText;
  Result.Kind := AFrameKind;
  Result.Role := ARole;
  Result.DeclarationKind := ADeclarationKind;
  Result.Action := AAction;
  Result.Expectation := AExpectation;
  Result.ContextFlags := AContextFlags;

  FKeywords.Add(Result);
end;

function TNEDParserConfig.FindKeyword(const AText: TNEDString): TNEDParserKeyword;
begin
  Result := GetKeyword(AText);
end;

{ TNEDParser }

constructor TNEDParser.Create;
begin
  inherited Create;
  FConfig := TNEDParserConfig.Create;
  FSemanticModel := TNEDSemanticModel.Create;
  Reset;
end;

destructor TNEDParser.Destroy;
begin
  FSemanticModel.Free;
  FConfig.Free;
  inherited Destroy;
end;

procedure TNEDParser.Reset;
begin
  FVersion := 0;
  FSemanticModel.Clear;
end;

class function TNEDParser.InitialState: TNEDParserState;
begin
  Result := Default(TNEDParserState); // instead of FillChar

  Result.Lexical.Mode := lmNormal;
  Result.Lexical.StringDelimiter := #0;
  Result.Lexical.CommentDepth := 0;
  Result.Lexical.CommentKind := lckNone;
  Result.Lexical.CommentEndDelimiter := '';
  Result.Lexical.CommentCanNest := False;
  Result.Lexical.CommentCanBeNested := False;
  Result.Lexical.DirectiveEndDelimiter := '';
  Result.Lexical.DirectiveDepth := 0;
  Result.Lexical.CompilerVariableEndDelimiter := '';
  Result.Lexical.CompilerVariableDepth := 0;

  Result.Structural.Stack.Clear;
  Result.Structural.CurrentConstruct := sfkUnknown;
  Result.Structural.Expectation := peNone;
  Result.Structural.PendingConstruct := sfkUnknown;
  Result.Structural.PendingName := '';
  Result.Structural.PendingStartLine := 0;
  Result.Structural.PendingStartColumn := 0;
  Result.Structural.PendingDeclarationKind := ndkNone;

  Result.Semantic.CurrentScopeID := 0;
  Result.Semantic.CurrentSymbolID := 0;
  Result.Semantic.CurrentTypeID := 0;


  Result.StateID := 0;
end;

procedure TNEDParser.ParseRange(const ALine: Integer; const AText: TNEDString; const ATokens: TNEDTextTokenList; const AStartOffset, AEndOffset: Integer; const AInState: TNEDParserState; out AAnalysis: TNEDLineAnalysis);
var
  I: Integer;
  Frame: TNEDStructuralFrame;
  Token: TNEDTextToken;
  State: TNEDParserState;
begin
  AAnalysis := TNEDLineAnalysis.Create;
  //AAnalysis.Clear;
  AAnalysis.Context.InState := AInState;
//  AAnalysis.Elements := AInState.Semantic.;
//  AAnalysis.Declarations.InState := AInState;
//  AAnalysis.References.InState := AInState;

  State := AInState;
  Include(AAnalysis.Context.Flags, lcfContextDependsOnPreviousLine);

  for I := 0 to ATokens.Count - 1 do begin
    Token := ATokens[I]^;
    if not IsInsideRange(Token, AStartOffset, AEndOffset) then
      Continue;

    ProcessToken(ALine, AText, Token, State, AAnalysis);
  end;

  State.Structural.CurrentConstruct := sfkUnknown;

  if State.Structural.Stack.Peek(Frame) then
    State.Structural.CurrentConstruct := Frame.Kind
  else
    State.Structural.CurrentConstruct := sfkUnknown;

  State.StateID := CalculateStateID(State);

  AAnalysis.Context.OutState := State;

  Inc(FVersion);

  AAnalysis.Context.Version := FVersion;
end;

function TNEDParser.StatesEqual(const ALeft, ARight: TNEDParserState): Boolean;
var
  I: Integer;
  LFrame: TNEDStructuralFrame;
  RFrame: TNEDStructuralFrame;
begin
  Result := False;

  { Lexical state }

  if ALeft.Lexical.Mode <> ARight.Lexical.Mode then
    Exit;

  if ALeft.Lexical.ModeDepth <> ARight.Lexical.ModeDepth then
    Exit;

  if ALeft.Lexical.ModeDepth > NEDMaxLexicalModeDepth then
    Exit;

  for I := 0 to ALeft.Lexical.ModeDepth - 1 do begin
    if ALeft.Lexical.ModeStack[I] <> ARight.Lexical.ModeStack[I] then
      Exit;
  end;

  if ALeft.Lexical.StringDelimiter <> ARight.Lexical.StringDelimiter then
    Exit;

  if ALeft.Lexical.CommentKind <> ARight.Lexical.CommentKind then
    Exit;

  if ALeft.Lexical.CommentEndDelimiter <> ARight.Lexical.CommentEndDelimiter then
    Exit;

  if ALeft.Lexical.CommentCanNest <> ARight.Lexical.CommentCanNest then
    Exit;

  if ALeft.Lexical.CommentCanBeNested <> ARight.Lexical.CommentCanBeNested then
    Exit;

  if ALeft.Lexical.CommentDepth <> ARight.Lexical.CommentDepth then
    Exit;

  if ALeft.Lexical.DirectiveEndDelimiter <> ARight.Lexical.DirectiveEndDelimiter then
    Exit;

  if ALeft.Lexical.DirectiveDepth <> ARight.Lexical.DirectiveDepth then
    Exit;

  if ALeft.Lexical.CompilerVariableEndDelimiter <> ARight.Lexical.CompilerVariableEndDelimiter then
    Exit;

  if ALeft.Lexical.CompilerVariableDepth <> ARight.Lexical.CompilerVariableDepth then
    Exit;

  { Structural state }

  if ALeft.Structural.CurrentConstruct <> ARight.Structural.CurrentConstruct then
    Exit;

  if ALeft.Structural.Expectation <> ARight.Structural.Expectation then
    Exit;

  if ALeft.Structural.PendingConstruct <> ARight.Structural.PendingConstruct then
    Exit;

  if ALeft.Structural.PendingName <> ARight.Structural.PendingName then
    Exit;

  if ALeft.Structural.PendingStartLine <> ARight.Structural.PendingStartLine then
    Exit;

  if ALeft.Structural.PendingStartColumn <> ARight.Structural.PendingStartColumn then
    Exit;

  if ALeft.Structural.PendingDeclarationKind <> ARight.Structural.PendingDeclarationKind then
    Exit;

  if ALeft.Structural.Stack.Count <> ARight.Structural.Stack.Count then
    Exit;

  for I := 0 to ALeft.Structural.Stack.Count - 1 do begin
    LFrame := ALeft.Structural.Stack.Frames[I];
    RFrame := ARight.Structural.Stack.Frames[I];

    if LFrame.Kind <> RFrame.Kind then
      Exit;

    if LFrame.Name <> RFrame.Name then
      Exit;

    if LFrame.ScopeID <> RFrame.ScopeID then
      Exit;

    if LFrame.Location.Line <> RFrame.Location.Line then
      Exit;

    if LFrame.Location.Column <> RFrame.Location.Column then
      Exit;

    //if LFrame.Location.Length <> RFrame.Location.Length then // not sure if this is needed, so commented for now
    //  Exit;
  end;

  { Semantic state }

  if ALeft.Semantic.CurrentScopeID <> ARight.Semantic.CurrentScopeID then
    Exit;

  if ALeft.Semantic.CurrentSymbolID <> ARight.Semantic.CurrentSymbolID then
    Exit;

  if ALeft.Semantic.CurrentTypeID <> ARight.Semantic.CurrentTypeID then
    Exit;

  Result := True;
end;

{ Helper functions }

function TNEDParser.GetTokenText(const AText: TNEDString; const AToken: TNEDTextToken): TNEDString;
begin
  Result := Copy(AText, AToken.Offset, AToken.Length);
end;

function TNEDParser.IsToken(const AText: TNEDString; const AToken: TNEDTextToken; const AValue: TNEDString): Boolean;
begin
  Result := SameText(TNEDString(GetTokenText(AText, AToken)), TNEDString(AValue));
end;

function TNEDParser.IsTokenKind(const AToken: TNEDTextToken; const AKind: TNEDTextTokenKindEnum): Boolean;
begin
  Result := AToken.Kind = AKind;
end;

//function TNEDParser.TokenLocation(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken): TNEDSourceLocation;
function TNEDParser.TokenLocation(const ALine: Integer; const AToken: TNEDTextToken): TNEDSourceLocation;
//var
//  I: Integer;
begin
  Result.Line := ALine;
  Result.Column := AToken.Offset;
  Result.Length := AToken.Length;

//  if AToken.Offset <= 1 then
//    Exit;

//  for I := 1 to AToken.Offset - 1 do begin
//    if AText[I] = #10 then begin
//      Inc(Result.Line);
//      Result.Column := 1;
//    end
//    else
//      Inc(Result.Column);
//  end;
end;

function TNEDParser.TokenRange(const ALine: Integer; const AToken: TNEDTextToken): TNEDSourceRange;
begin
  Result.StartPos := TokenLocation(ALine, AToken);
  Result.EndPos := Result.StartPos;

  Inc(Result.EndPos.Column, AToken.Length);
  Result.EndPos.Length := 0;
end;

function TNEDParser.IsInsideRange(const AToken: TNEDTextToken; const AStartOffset, AEndOffset: Integer): Boolean;
var
  TokenEnd: Integer;
begin
  TokenEnd := AToken.Offset + AToken.Length - 1;

  Result := (AToken.Offset <= AEndOffset) and (TokenEnd >= AStartOffset);
end;

function TNEDParser.IsTokenOfComplexType(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis;
  out ComplexTypeKind: TNEDParserKeywordRoleEnum): Boolean;
begin
  ComplexTypeKind := pkrOther;

end;

function TNEDParser.GetFrameScopeKind(const AKind: TNEDStructuralFrameKindEnum): TNEDScopeKindEnum;
begin
  case AKind of
    sfkProject  : Result := skGlobal;

    sfkCode     : Result := skLocal;

    sfkNamespace: Result := skNamespace;

    sfkClass    : Result := skClass;

    sfkStructure,
    sfkRecord,
    sfkUnion,
    sfkInterface: Result := skStructure;

    sfkProcedure: Result := skProcedure;

    sfkFunction : Result := skFunction;

    sfkBeginBlock,
    sfkIf,
    sfkElse,
    sfkCase,
    sfkCaseBranch,
    sfkFor,
    sfkWhile,
    sfkRepeat,
    sfkWith,
    sfkTry,
    sfkExcept,
    sfkFinally  : Result := skBlock;
  else
    Result := skUnknown;
  end;
end;

function TNEDParser.GetDeclarationSymbolKind(const AKind: TNEDStructuralFrameKindEnum): TNEDSymbolKindEnum;
begin
  case AKind of
    sfkClass    : Result := symClass;

    sfkStructure,
    sfkRecord,
    sfkUnion,
    sfkInterface: Result := symStructure;

    sfkEnum     : Result := symEnum;

    sfkProcedure: Result := symProcedure;

    sfkFunction : Result := symFunction;
  else
    Result := symUnknown;
  end;
end;

function TNEDParser.CreateScopeID(const AParentScopeID: Cardinal; const AFrame: TNEDStructuralFrame): Cardinal;
var
  I: Integer;
  H: Cardinal;
begin
  // Deterministic scope ID.
  //
  // This is intentional.
  // A scope ID should not change merely because the parser was restarted from an earlier line.
  H := 2166136261;

  H := H xor AParentScopeID;
  H := H * 16777619;

  H := H xor Ord(AFrame.Kind);
  H := H * 16777619;

  for I := 1 to Length(AFrame.Name) do begin
    H := H xor Ord(AFrame.Name[I]);
    H := H * 16777619;
  end;

  H := H xor Cardinal(AFrame.Location.Line);
  H := H * 16777619;

  H := H xor Cardinal(AFrame.Location.Column);
  H := H * 16777619;

  if H = 0 then
    H := 1;

  Result := H;
end;

function TNEDParser.CalculateStateID(const AState: TNEDParserState): Cardinal;
var
  I: Integer;
  H: Cardinal;
  Frame: TNEDStructuralFrame;

  procedure AddValue(const AValue: Cardinal);
  begin
    // 32-bit hash mixing
    // uses only bitwise operations, so it does not depend on the compiler's overflow-check setting.
    H := H xor AValue;
    H := H xor (H shl 13);
    H := H xor (H shr 17);
    H := H xor (H shl 5);
  end;

  procedure AddString(const AValue: TNEDString);
  var
    J: Integer;
  begin
    AddValue(Cardinal(Length(AValue)));

    for J := 1 to Length(AValue) do
      AddValue(Cardinal(Ord(AValue[J])));
  end;

begin
  H := 2166136261;

  { Lexical state }

  AddValue(Ord(AState.Lexical.Mode));
  AddValue(AState.Lexical.ModeDepth);

  for I := 0 to AState.Lexical.ModeDepth - 1 do
    AddValue(Ord(AState.Lexical.ModeStack[I]));

  AddValue(Cardinal(Ord(AState.Lexical.StringDelimiter)));

  AddValue(Ord(AState.Lexical.CommentKind));
  AddString(AState.Lexical.CommentEndDelimiter);
  AddValue(Ord(AState.Lexical.CommentCanNest));
  AddValue(Ord(AState.Lexical.CommentCanBeNested));
  AddValue(Cardinal(AState.Lexical.CommentDepth));

  AddString(AState.Lexical.DirectiveEndDelimiter);
  AddValue(Cardinal(AState.Lexical.DirectiveDepth));

  AddString(AState.Lexical.CompilerVariableEndDelimiter);
  AddValue(Cardinal(AState.Lexical.CompilerVariableDepth));

  { Structural state }

  AddValue(Ord(AState.Structural.CurrentConstruct));
  AddValue(Ord(AState.Structural.Expectation));
  AddValue(Ord(AState.Structural.PendingConstruct));

  AddString(AState.Structural.PendingName);
  AddValue(Cardinal(AState.Structural.PendingStartLine));
  AddValue(Cardinal(AState.Structural.PendingStartColumn));
  AddValue(Ord(AState.Structural.PendingDeclarationKind));

  AddValue(Cardinal(AState.Structural.Stack.Count));

  for I := 0 to AState.Structural.Stack.Count - 1 do begin
    Frame := AState.Structural.Stack.Frames[I];

    AddValue(Ord(Frame.Kind));
    AddString(Frame.Name);
    AddValue(Frame.ScopeID);
    AddValue(Cardinal(Frame.Location.Line));
    AddValue(Cardinal(Frame.Location.Column));
  end;

  { Semantic state }

  AddValue(AState.Semantic.CurrentScopeID);
  AddValue(AState.Semantic.CurrentSymbolID);
  AddValue(AState.Semantic.CurrentTypeID);

  if H = 0 then
    H := 1;

  Result := H;
end;

function TNEDParser.DeclarationKindToSymbolKind(const AKind: TNEDDeclarationKindEnum): TNEDSymbolKindEnum;
begin
  case AKind of
    ndkVariable:   Result := symVariable;
    ndkConstant:   Result := symConstant;
    ndkType:       Result := symType;
    ndkProperty:   Result := symProperty;
    ndkField:      Result := symField;
    ndkParameter:  Result := symParameter;
    ndkProcedure:  Result := symProcedure;
    ndkFunction:   Result := symFunction;
    ndkNamespace:  Result := symNamespace;
  else
    Result := symUnknown;
  end;
end;

function TNEDParser.TokenKindToSymbolKind(const AKind: TNEDTextTokenKindEnum): TNEDSymbolKindEnum;
begin
  case AKind of
    ttkIdentifier      : Result := symType;
    ttkString          : Result := symType;
    //ttkNumber          : Result := symVariable;
    ttkDirective       : Result := symParameter;
    ttkDirectiveKeyword: Result := symParameter;
    ttkCompilerVariable: Result := symParameter;
  else
    Result := symUnknown;
  end;
end;

procedure TNEDParser.PushFrame(var AState: TNEDParserState; const AKind: TNEDStructuralFrameKindEnum; const AName: TNEDString; const ALocation: TNEDSourceLocation);
var
  Frame: TNEDStructuralFrame;
  ParentScopeID: Cardinal;
  ScopeKind: TNEDScopeKindEnum;
//  Location: TNEDSourceLocation;
  Scope: TNEDScope;
begin
  Frame := Default(TNEDStructuralFrame); // not FillChar
  Frame.Kind := AKind;
  Frame.Name := AName;
  Frame.Location := ALocation;

  //Frame.ScopeID := CreateScopeID(ParentScopeID, Frame);

  ParentScopeID := AState.Semantic.CurrentScopeID;
  ScopeKind := GetFrameScopeKind(AKind);

  if ScopeKind <> skUnknown then begin
//    Location := Default(TNEDSourceLocation);
//    Location.Line := ALine;
//    Location.Column := AColumn;

    Scope := CreateScope(ParentScopeID, ScopeKind, AName, Frame);
    Frame.ScopeID := Scope.ID;
    AState.Semantic.CurrentScopeID := Scope.ID;
  end
  else begin
    // Structural frames that do not introduce a semantic scope inherit their parent's scope
    Frame.ScopeID := ParentScopeID;
  end;

  AState.Structural.Stack.Push(Frame);

  AState.Structural.CurrentConstruct := AKind;
  AState.Semantic.CurrentScopeID := Frame.ScopeID;
  AState.Semantic.CurrentSymbolID := 0;
  AState.Structural.Expectation := peNone;
end;

procedure TNEDParser.PopFrame(var AState: TNEDParserState);
var
  Frame: TNEDStructuralFrame;
  ParentFrame: TNEDStructuralFrame;
begin
  if not AState.Structural.Stack.Pop(Frame) then begin
    AState.Structural.CurrentConstruct := sfkUnknown;
    Exit;
  end;

  if AState.Structural.Stack.Peek(ParentFrame) then begin
    AState.Structural.CurrentConstruct := ParentFrame.Kind;

    AState.Semantic.CurrentScopeID := ParentFrame.ScopeID;
  end
  else begin
    AState.Structural.CurrentConstruct := sfkUnknown;

    AState.Semantic.CurrentScopeID := 0;
  end;

  AState.Semantic.CurrentSymbolID := 0;

  AState.Structural.Expectation := peNone;
end;

procedure TNEDParser.ProcessKeyword(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
var
  Name: TNEDString;
  Keyword: TNEDParserKeyword;
  Location: TNEDSourceLocation;
  FrameKind: TNEDStructuralFrameKindEnum;
  SymbolID: Cardinal;
  Symbol: TNEDSymbol;
  Scope: TNEDScope;
  ClosedFrame: TNEDStructuralFrame;
  ParentFrame: TNEDStructuralFrame;
begin
  Name := GetTokenText(AText, AToken);

  Keyword := FConfig.FindKeyword(Name);

  if Keyword = Nil then
    Exit;

  Location := TokenLocation(ALine, AToken);

  // apply keyword-specific context flags
  AAnalysis.Context.Flags := AAnalysis.Context.Flags + Keyword.ContextFlags;

  case Keyword.Action of
    // open a structural frame
    pkaOpenFrame: begin
      PushFrame(AState, Keyword.Kind, Name, Location);
      Include(AAnalysis.Context.Flags, lcfOpensScope);
      if Keyword.Role = pkrType then
        AAnalysis.AddElement(cekType, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
    end;

    // start a pending procedure/function declaration
    pkaPendingDeclaration: begin
      AState.Structural.PendingConstruct := Keyword.Kind;
      AState.Structural.PendingName := '';
      AState.Structural.PendingStartLine := Location.Line;
      AState.Structural.PendingStartColumn := Location.Column;
      AState.Structural.PendingDeclarationKind := Keyword.DeclarationKind;
      AState.Structural.Expectation := Keyword.Expectation;
    end;

    // begin block
    pkaBeginBlock: begin
      if AState.Structural.PendingConstruct in [sfkProcedure, sfkFunction] then begin
        SymbolID := AState.Semantic.CurrentSymbolID;
        PushFrame(AState, AState.Structural.PendingConstruct, AState.Structural.PendingName, TNEDSourceLocation.Create(AState.Structural.PendingStartLine, AState.Structural.PendingStartColumn));

        // Associate the newly created procedure/function scope with its declaration symbol
        Scope := FindScope(AState.Semantic.CurrentScopeID);
        Symbol := FSemanticModel.FindSymbolByID(SymbolID);

        if (Scope <> Nil) and (Symbol <> Nil) then
          Scope.OwnerSymbol := Symbol;

        AState.Structural.PendingConstruct := sfkUnknown;
        AState.Structural.PendingName := '';
        AState.Structural.PendingDeclarationKind := ndkNone;

        Include(AAnalysis.Context.Flags, lcfOpensScope);
      end;

      PushFrame(AState, Keyword.Kind, Name, Location);
      Include(AAnalysis.Context.Flags, lcfOpensScope);
    end;

    // close structural frame
    pkaEndBlock: begin
      if AState.Structural.Stack.Pop(ClosedFrame) then begin
        if (ClosedFrame.Kind = sfkBeginBlock) and AState.Structural.Stack.Peek(ParentFrame) and (ParentFrame.Kind in [sfkProcedure, sfkFunction]) then begin
          PopFrame(AState);
        end
        else begin
          if AState.Structural.Stack.Peek(ParentFrame) then
            AState.Semantic.CurrentScopeID := ParentFrame.ScopeID
          else
            AState.Semantic.CurrentScopeID := 0;

          AState.Semantic.CurrentSymbolID := 0;
          AState.Structural.Expectation := peNone;
        end;

        if AState.Structural.Stack.Peek(ParentFrame) then
          AState.Structural.CurrentConstruct := ParentFrame.Kind
        else
          AState.Structural.CurrentConstruct := sfkUnknown;
      end;

      Include(AAnalysis.Context.Flags, lcfClosesScope);
    end;

    // else branch
    pkaElse: begin
      if AState.Structural.Stack.Contains(sfkIf) then begin
        PushFrame(AState, Keyword.Kind, Name, Location);
      end;
    end;

    // set parser expectation
    pkaSetExpectation: begin
      AState.Structural.Expectation := Keyword.Expectation;
    end;
  end;

(*
  // program
  if SameText(string(Name), 'project') then begin
    PushFrame(AState, sfkProject, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // unit
  if SameText(string(Name), 'code') then begin
    PushFrame(AState, sfkCode, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // namespace
  if SameText(string(Name), 'namespace') then begin
    PushFrame(AState, sfkNamespace, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // class
  if SameText(string(Name), 'class') then begin
    FrameKind := sfkClass;
    PushFrame(AState, FrameKind, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsClassDeclaration);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    AAnalysis.AddElement(cekType, AToken.Offset, AToken.Length);
    Exit;
  end;

  // structure
  if SameText(string(Name), 'structure') then begin
    FrameKind := sfkStructure;
    PushFrame(AState, FrameKind, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStructureDeclaration);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    AAnalysis.AddElement(cekType, AToken.Offset, AToken.Length);
    Exit;
  end;

  // record
  if SameText(string(Name), 'record') then begin
    PushFrame(AState, sfkRecord, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // union
  if SameText(string(Name), 'union') then begin
    PushFrame(AState, sfkUnion, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // interface
  if SameText(string(Name), 'interface') then begin
    PushFrame(AState, sfkInterface, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // enum
  if SameText(string(Name), 'enum') then begin
    PushFrame(AState, sfkEnum, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsTypeDeclaration);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Exit;
  end;

  // procedure
  if SameText(string(Name), 'procedure') then begin
    AState.Structural.PendingConstruct := sfkProcedure;
    AState.Structural.PendingName := '';
    AState.Structural.PendingStartLine := Location.Line;
    AState.Structural.PendingStartColumn := Location.Column;
    AState.Structural.Expectation := peIdentifier;
    Include(AAnalysis.Context.Flags, lcfContainsProcedureDeclaration);
    Include(AAnalysis.Context.Flags, lcfContainsDeclaration);
    Exit;
  end;

  // function
  if SameText(string(Name), 'function') then begin
    AState.Structural.PendingConstruct := sfkFunction;
    AState.Structural.PendingName := '';
    AState.Structural.PendingStartLine := Location.Line;
    AState.Structural.PendingStartColumn := Location.Column;
    AState.Structural.Expectation := peIdentifier;
    Include(AAnalysis.Context.Flags, lcfContainsFunctionDeclaration);
    Include(AAnalysis.Context.Flags, lcfContainsDeclaration);
    Exit;
  end;

  // begin
  if SameText(string(Name), 'begin') then begin
    // If a procedure/function was pending, this is its body.
    if AState.Structural.PendingConstruct in [sfkProcedure, sfkFunction] then begin
      PushFrame(AState, AState.Structural.PendingConstruct, AState.Structural.PendingName, AState.Structural.PendingStartLine, AState.Structural.PendingStartColumn);
      AState.Structural.PendingConstruct := sfkUnknown;
      AState.Structural.PendingName := '';
      Include(AAnalysis.Context.Flags, lcfOpensScope);
    end;
    PushFrame(AState, sfkBeginBlock, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // end
  if SameText(string(Name), 'end') then begin
    PopFrame(AState);
    Include(AAnalysis.Context.Flags, lcfClosesScope);
    AState.Structural.Expectation := peNone;
    Exit;
  end;

  // if
  if SameText(string(Name), 'if') then begin
    PushFrame(AState, sfkIf, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  // else
  if SameText(string(Name), 'else') then begin
    if AState.Structural.Stack.Contains(sfkIf) then begin
      PushFrame(AState, sfkElse, '', Location.Line, Location.Column);
      Include(AAnalysis.Context.Flags, lcfContainsStatement);
    end;
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // case
  if SameText(string(Name), 'case') then begin
    PushFrame(AState, sfkCase, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  // for
  if SameText(string(Name), 'for') then begin
    PushFrame(AState, sfkFor, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peIdentifier;
    Exit;
  end;

  // while
  if SameText(string(Name), 'while') then begin
    PushFrame(AState, sfkWhile, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  // repeat
  if SameText(string(Name), 'repeat') then begin
    PushFrame(AState, sfkRepeat, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // with
  if SameText(string(Name), 'with') then begin
    PushFrame(AState, sfkWith, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  // try
  if SameText(string(Name), 'try') then begin
    PushFrame(AState, sfkTry, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    Include(AAnalysis.Context.Flags, lcfOpensScope);
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // except
  if SameText(string(Name), 'except') then begin
    PushFrame(AState, sfkExcept, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    Exit;
  end;

  // finally
  if SameText(string(Name), 'finally') then begin
    PushFrame(AState, sfkFinally, '', Location.Line, Location.Column);
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    Exit;
  end;

  // then
  if SameText(string(Name), 'then') then begin
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // var
  if SameText(string(Name), 'var') then begin
    AState.Structural.Expectation := peDeclaration;
    Exit;
  end;

  // const
  if SameText(string(Name), 'const') then begin
    AState.Structural.Expectation := peDeclaration;
    Exit;
  end;

  // type
  if SameText(string(Name), 'type') then begin
    AState.Structural.Expectation := peDeclaration;
    Exit;
  end;

  // return
  if SameText(string(Name), 'return') then begin
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  // operators / declarations that terminate an expectation
  if SameText(string(Name), 'do') then begin
    AState.Structural.Expectation := peStatement;
    Exit;
  end;

  // of
  if SameText(string(Name), 'of') then begin
    AState.Structural.Expectation := peType;
    Exit;
  end;

  // is
  if SameText(string(Name), 'is') then begin
    AState.Structural.Expectation := peType;
    Exit;
  end;

  // as
  if SameText(string(Name), 'as') then begin
    AState.Structural.Expectation := peType;
    Exit;
  end;
*)
end;

procedure TNEDParser.ProcessIdentifier(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
var
  Name: TNEDString;
  Symbol: TNEDSymbol;
begin
  Name := GetTokenText(AText, AToken);

  if AState.Structural.PendingConstruct in [sfkProcedure, sfkFunction] then begin
    if AState.Structural.PendingName = '' then begin
      AState.Structural.PendingName := Name;

      Symbol := AddSymbol(AState.Semantic.CurrentScopeID, Name, DeclarationKindToSymbolKind(AState.Structural.PendingDeclarationKind), TokenLocation(ALine, AToken));
      Assert(Symbol <> Nil);
      AState.Semantic.CurrentSymbolID := Symbol.ID;
      AAnalysis.AddDeclaration(Symbol.ID, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
      AAnalysis.AddElement(cekDeclaration, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
      Include(AAnalysis.Context.Flags, lcfContainsDeclaration);
      Exit;
    end;
  end;

  case AState.Structural.PendingDeclarationKind of
    ndkVariable,
    ndkConstant,
    ndkType,
    ndkProperty,
    ndkField,
    ndkParameter: begin
      AAnalysis.AddElement(cekDeclaration, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
      Include(AAnalysis.Context.Flags, lcfContainsDeclaration);
      AState.Structural.Expectation := peNone;
      Exit;
    end;
  end;

  if AState.Structural.Expectation = peType then begin
    AAnalysis.AddElement(cekType, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
    AState.Structural.Expectation := peNone;
    Exit;
  end;

  // we must decide of what type of identifier is this, probably it's a declaration,
  // if there is no identifier of this name already declared,
  // but this must be checked and not just assumed
  if not ContainsDeclaration(AState.Semantic.CurrentScopeID, Name, AAnalysis) then begin
//    AAnalysis.AddDeclaration(cekReference, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
//    Include(AAnalysis.Context.Flags, lcfContainsReference);
    Symbol := AddSymbol(AState.Semantic.CurrentScopeID, Name, TokenKindToSymbolKind(AToken.Kind), TokenLocation(ALine, AToken));
    Assert(Symbol <> Nil);
    AState.Semantic.CurrentSymbolID := Symbol.ID;
    AAnalysis.AddDeclaration(Symbol.ID, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
    AAnalysis.AddElement(cekDeclaration, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
    Include(AAnalysis.Context.Flags, lcfContainsDeclaration);
  end
  else begin
    // @TODO: implement this
    //Declaration := FindDeclaration(Name);
    //AAnalysis.AddReference(Declaration.ID, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
    Include(AAnalysis.Context.Flags, lcfContainsReference);
  end;
end;

procedure TNEDParser.ProcessOperator(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
var
  S: TNEDString;
begin
  S := GetTokenText(AText, AToken);

  AAnalysis.AddElement(cekToken, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));

  if S = ':' then begin
    AState.Structural.Expectation := peType;
    Exit;
  end;

  if S = '=' then begin
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  if S = ':=' then begin
    AState.Structural.Expectation := peExpression;
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    Exit;
  end;

  if S = ';' then begin
    Include(AAnalysis.Context.Flags, lcfContainsStatement);
    // A pending procedure/function declaration which has no body on this line is left pending.
    // The declaration can continue on a later line.
    if not (AState.Structural.PendingConstruct in [sfkProcedure, sfkFunction]) then
      AState.Structural.Expectation := peNone;
    Exit;
  end;

  if S = ',' then begin
    if AState.Structural.Expectation = peType then
      AState.Structural.Expectation := peIdentifier;
    Exit;
  end;

  if S = '.' then begin
    AState.Structural.Expectation := peMember;
    Exit;
  end;

  if S = '(' then begin
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  if S = ')' then begin
    AState.Structural.Expectation := peNone;
    Exit;
  end;

  if S = '[' then begin
    AState.Structural.Expectation := peExpression;
    Exit;
  end;

  if S = ']' then begin
    AState.Structural.Expectation := peNone;
    Exit;
  end;

  AState.Structural.Expectation := peExpression;
end;

procedure TNEDParser.ProcessToken(const ALine: Integer; const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState; var AAnalysis: TNEDLineAnalysis);
var
  ComplexTypeKind: TNEDParserKeywordRoleEnum;
begin
  case AToken.Kind of
    ttkKeyword: begin
      ProcessKeyword(ALine, AText, AToken, AState, AAnalysis);
    end;

    ttkIdentifier: begin
        ProcessIdentifier(ALine, AText, AToken, AState, AAnalysis);
    end;

    ttkOperator: begin
      ProcessOperator(ALine, AText, AToken, AState, AAnalysis);
    end;

    ttkNumber,
    ttkString: begin
      AAnalysis.AddElement(cekExpression, TNEDSourceLocation.Create(ALine, AToken.Offset, AToken.Length));
      Include(AAnalysis.Context.Flags, lcfContainsExpression);
      UpdateExpectation(AText, AToken, AState);
    end;

    ttkComment: begin
      // Comments have no structural or semantic effect.
    end;
  end;
end;

procedure TNEDParser.UpdateExpectation(const AText: TNEDString; const AToken: TNEDTextToken; var AState: TNEDParserState);
begin
  if AToken.Kind = ttkNumber then begin
    AState.Structural.Expectation := peNone;
    Exit;
  end;

  if AToken.Kind = ttkString then begin
    AState.Structural.Expectation := peNone;
    Exit;
  end;
end;

function TNEDParser.CreateScope(const AParentScopeID: Cardinal; const AKind: TNEDScopeKindEnum; const AName: TNEDString; const AFrame: TNEDStructuralFrame): TNEDScope;
var
  ScopeID: Cardinal;
begin
  ScopeID := CreateScopeID(AParentScopeID, AFrame);
  Result := FSemanticModel.AddScope(ScopeID, AParentScopeID, AKind, AName);
end;

function TNEDParser.FindScope(const AScopeID: Cardinal): TNEDScope;
begin
  Result := FSemanticModel.FindScope(AScopeID);
end;

function TNEDParser.FindSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
begin
  Result := FSemanticModel.FindSymbol(AScopeID, AName);
end;

function TNEDParser.AddSymbol(const AScopeID: Cardinal; const AName: TNEDString; const AKind: TNEDSymbolKindEnum; const ADeclaration: TNEDSourceLocation): TNEDSymbol;
begin
  Result := FSemanticModel.AddSymbol(AScopeID, AName, AKind, ADeclaration);
end;

function TNEDParser.ResolveSymbol(const AScopeID: Cardinal; const AName: TNEDString): TNEDSymbol;
begin
  Result := FSemanticModel.ResolveSymbol(AScopeID, AName);
end;

function TNEDParser.ContainsDeclaration(const AScopeID: Cardinal; const AName: TNEDString; const AAnalysis: TNEDLineAnalysis): Boolean;
var
  Symbol: TNEDSymbol;
begin
  Result := False;
  Symbol := FSemanticModel.FindSymbol(AScopeID, AName);
  if Symbol = Nil then
    Exit;

  Result := AAnalysis.ContainsDeclaration(Symbol.ID);
end;

end.

