//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2026-10
// All rights reserved.
//

unit ned_session_context;

interface

uses
  SysUtils,
  Classes,
  Graphics,
  Generics.Collections,
  JSON.VerySimple,
  ned_common_simple_types,
  ned_projects,
  ned_editor_types,
  ned_editor_parser,
  ned_editor_highlighter_profiles;

type
  TNEDLayout = class
  private
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    procedure Reset;
  end;

//  TNEDEditorFileType = class
//
//  end;

//  TFontCharset = 0..255;
//  TFontPitch = (fpDefault, fpVariable, fpFixed);
//  TFontQuality = (fqDefault, fqDraft, fqProof, fqNonAntialiased, fqAntialiased, fqClearType, fqClearTypeNatural);
//  TFontStyle = (fsBold, fsItalic, fsUnderline, fsStrikeOut);

  TNEDEditorSettings = class
  private
    //FFileTypes: TDictionary<TNEDString, TNEDEditorFileType>;
    FBackgroundColor: TColor;
    FFontName: TNEDString;
    FFontSize: Integer;
    FFontStyle: TFontStyles;
    FFontColor: TColor;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    procedure Reset;
    function Read(const ARoot: TJSONNode): Boolean;
    //
    property BackgroundColor: TColor read FBackgroundColor;
    property FontName: TNEDString read FFontName;
    property FontSize: Integer read FFontSize;
    property FontStyle: TFontStyles read FFontStyle;
    property FontColor: TColor read FFontColor;
  end;

  TNEDSettingsModeEnum = (
    smDark,
    smLight
  );

  TNEDSettingsStructure = record
    EditorSettings: TNEDEditorSettings;
    HighlighterProfiles: TNEDHighlighterProfiles;
  end;

  TNEDSettings = class
  private
    FDarkSettings: TNEDSettingsStructure;
    FLightSettings: TNEDSettingsStructure;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure Clear;
    procedure Reset;
    function Read(const ARoot: TJSONNode; out AErrorMsg: TNEDString): Boolean;
    function Save: TJSONNode;
    //
    property DarkSettings: TNEDSettingsStructure read FDarkSettings;
    property LightSettings: TNEDSettingsStructure read FLightSettings;
  end;

  TNEDSessionContext = class
  private
    FContextID: TNEDString; // same as TNEDProfile.ID
    FName: TNEDString; // same as TNEDProfile.Name
    FCopiedFrom: TNEDString; // same as TNEDProfile.OriginateFrom
    FCreateDate: TDateTime;
    FModifyDate: TDateTime;
    FLastOpenedDate: TDateTime;
    FTimesOpened: Integer;
    FTimeUsedMinutes: Integer;
    //
    FStorage: TJSONVerySimple;
    FStorageFileName: TNEDString;
    FLoaded: Boolean;
    FError: Boolean;
    FErrorMsg: TNEDString;
  private
    FProjects: TObjectList<TNEDProject>;
    FFavorites: TObjectList<TNEDProject>;
    FRecents: TObjectList<TNEDProject>;
    FLayout: TNEDLayout;
    FSettings: TNEDSettings;
    //
    function GetFavorite(const AIndex: Integer): TNEDProject;
    function GetRecent(const AIndex: Integer): TNEDProject;
    function GetProject(const AIndex: Integer): TNEDProject;
  private
    procedure ReadProfileHeader;
    procedure ReadContext;
    procedure ReadProjects(const ARootNode: TJSONNode);
    procedure ReadFavorites(const ARootNode: TJSONNode);
    procedure ReadRecents(const ARootNode: TJSONNode);
    procedure ReadWorkspace;
    procedure ReadSettings(const ARootNode: TJSONNode);
    procedure ReadProject(const ANode: TJSONNode; const AList: TObjectList<TNEDProject>);
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure ContextClear;
    function ContextFavoritesCount: Integer;
    function ContextRecentsCount: Integer;
    function ContextAdd(const AProjectID, AName: TNEDString): TNEDProject;
    function ContextAddNew(const AName: TNEDString): TNEDProject;
    function ContextRemove(const AIndex: Integer): Boolean;
    function ContextMove(const AFromIndex, AToIndex: Integer): Boolean;
    function FindProject(const AType: TNEDProjectTypeEnum; const AID: TNEDString): TNEDProject;
    function FindFavorite(const AType: TNEDProjectTypeEnum; const AFilePath: TNEDString): TNEDProject;
    function FindRecent(const AType: TNEDProjectTypeEnum; const AFilePath: TNEDString): TNEDProject;
    function FindRecentFile(const AFilePath: TNEDString): TNEDProject;
    //
    procedure LoadContext(const AProfilePath: TNEDString); // read profile favorites and recents, IDE layout and settings
    procedure LoadSession(const ASessionPath: TNEDString); // read what was opened
    procedure LoadProject(const AProjectPath: TNEDString); // read opened projects
    procedure LoadFile(const AFilePath: TNEDString); // read opened file that was not part of a project
    //
    property ContextID: TNEDString read FContextID;
    property Name: TNEDString read FName;
    property OriginateFrom: TNEDString read FCopiedFrom;
    property CreateDate: TDateTime read FCreateDate;
    property ModifyDate: TDateTime read FModifyDate;
    property LastOpenedDate: TDateTime read FLastOpenedDate;
    property TimesOpened: Integer read FTimesOpened;
    property TimeUsedMinutes: Integer read FTimeUsedMinutes;
    //
    property Loaded: Boolean read FLoaded;
    property Error: Boolean read FError;
    property ErrorMsg: TNEDString read FErrorMsg;
    //
    property Favorite[const AIndex: Integer]: TNEDProject read GetFavorite;
    property Recent[const AIndex: Integer]: TNEDProject read GetRecent;
    property Project[const AIndex: Integer]: TNEDProject read GetProject;
    property Settings: TNEDSettings read FSettings;
  end;

implementation

uses
  ned_json_config_utils;

{ TNEDLayout }

constructor TNEDLayout.Create;
begin

end;

destructor TNEDLayout.Destroy;
begin

  inherited;
end;

procedure TNEDLayout.Clear;
begin

end;

procedure TNEDLayout.Reset;
begin

end;

{ TNEDEditorSettings }

constructor TNEDEditorSettings.Create;
begin
  inherited Create;
  //
  Reset;
end;

destructor TNEDEditorSettings.Destroy;
begin
  Clear;
  inherited;
end;

procedure TNEDEditorSettings.Clear;
begin
  FBackgroundColor := $00000000;
  FFontName := '';
  FFontSize := 0;
  FFontStyle := [];
  FFontColor := clNone;
end;

procedure TNEDEditorSettings.Reset;
begin
  FBackgroundColor := $00330000;
  FFontName := 'Source Code Pro Semibold';
  FFontSize := 12;
  FFontStyle := [];
  FFontColor := clWhite;
end;

function TNEDEditorSettings.Read(const ARoot: TJSONNode): Boolean;
var
  Root, Node: TJSONNode;
  idx: Integer;
begin
  Result := False;
  Reset;
  if ARoot = Nil then
    Exit;
  //
  Clear;
  //
  Root := ARoot.FindNode('EditorSettings', [jtObject]);
  if Root <> Nil then begin
    FBackgroundColor := StringToColor(ARoot.Document.NodeAsString(Root, 'BackgroundColor', '$00000000'));
    Node := Root.FindNode('Font', [jtObject]);
    if Node <> Nil then begin
      FFontName := ARoot.Document.NodeAsString(Node, 'Name', 'Source Code Pro Semibold');
      FFontSize := ARoot.Document.NodeAsInteger(Node, 'Size', 12);
      FFontStyle := StringToFontStyles(ARoot.Document.NodeAsString(Node, 'Style', ''));
      FFontColor := StringToColor(ARoot.Document.NodeAsString(Node, 'Color', 'clWhite'));
    end;
  end;
end;

{ TNEDSettings }

constructor TNEDSettings.Create;
begin
  inherited Create;
  //
  FDarkSettings.EditorSettings := TNEDEditorSettings.Create;
  FDarkSettings.HighlighterProfiles := TNEDHighlighterProfiles.Create;
  //
  FLightSettings.EditorSettings := TNEDEditorSettings.Create;
  FLightSettings.HighlighterProfiles := TNEDHighlighterProfiles.Create;
end;

destructor TNEDSettings.Destroy;
begin
  Clear;
  //
  FDarkSettings.EditorSettings.Free;
  FDarkSettings.HighlighterProfiles.Free;
  //
  FLightSettings.EditorSettings.Free;
  FLightSettings.HighlighterProfiles.Free;
  inherited;
end;

procedure TNEDSettings.Clear;
begin
  FDarkSettings.EditorSettings.Clear;
  FDarkSettings.HighlighterProfiles.Clear;
  //
  FLightSettings.EditorSettings.Clear;
  FLightSettings.HighlighterProfiles.Clear;
end;

procedure TNEDSettings.Reset;
begin
  FDarkSettings.EditorSettings.Reset;
  FDarkSettings.HighlighterProfiles.Reset;
  //
  FLightSettings.EditorSettings.Reset;
  FLightSettings.HighlighterProfiles.Reset;
end;

function TNEDSettings.Read(const ARoot: TJSONNode; out AErrorMsg: TNEDString): Boolean;
var
  Dark, Light: TJSONNode;
  LError: TNEDString;
begin
  Result := False;
  AErrorMsg := '';
  if ARoot = Nil then begin
    AErrorMsg := 'EditorSettings can not be loaded, config "Settings" entry not found !';
    Exit;
  end;

  Dark := ARoot.FindNode('DarkMode', [jtObject]);
  if not FDarkSettings.EditorSettings.Read(Dark) then begin
    AErrorMsg := AErrorMsg + #13#10 + 'EditorSettings for DarkMode can not be loaded, config "Settings.DarkMode" entry not found or incomplete !';
  end;
  if not FDarkSettings.HighlighterProfiles.Read(Dark, LError) then begin
    AErrorMsg := AErrorMsg + #13#10 + 'HighlighterProfiles for DarkMode can not be loaded, config "Settings.DarkMode" entry not found or incomplete !' +
                             #13#10 + LError;
    LError := '';
  end;

  Light := ARoot.FindNode('LightMode', [jtObject]);
  if not FLightSettings.EditorSettings.Read(Light) then begin
    AErrorMsg := AErrorMsg + #13#10 + 'EditorSettings for LightMode can not be loaded, config "Settings.LightMode" entry not found or incomplete !';
  end;
  if not FLightSettings.HighlighterProfiles.Read(Light, LError) then begin
    AErrorMsg := AErrorMsg + #13#10 + 'HighlighterProfiles for LightMode can not be loaded, config "Settings.LightMode" entry not found or incomplete !' +
                             #13#10 + LError;
    LError := '';
  end;
end;

function TNEDSettings.Save: TJSONNode;
begin

end;

{ TNEDSessionContext }

constructor TNEDSessionContext.Create;
begin
  FStorage := TJSONVerySimple.Create;
  FStorageFileName := '';
  FLoaded := False;
  FError := False;
  FErrorMsg := '';
  //
  FProjects := TObjectList<TNEDProject>.Create(True);
  FFavorites := TObjectList<TNEDProject>.Create(False);
  FRecents := TObjectList<TNEDProject>.Create(False);
  FLayout := TNEDLayout.Create;
  FSettings := TNEDSettings.Create;
end;

destructor TNEDSessionContext.Destroy;
begin
  FStorageFileName := '';
  FErrorMsg := '';
  ContextClear;
  //
  FSettings.Clear;
  FSettings.Free;
  FLayout.Free;
  FRecents.Free;
  FFavorites.Free;
  FProjects.Free;
  FStorageFileName := '';
  FStorage.Free;
  inherited;
end;

function TNEDSessionContext.GetFavorite(const AIndex: Integer): TNEDProject;
begin
  Result := Nil;
  if (FFavorites.Count > 0) and (AIndex >= 0) and (AIndex < FFavorites.Count) then
    Result := FFavorites.Items[AIndex];
end;

function TNEDSessionContext.GetRecent(const AIndex: Integer): TNEDProject;
begin
  Result := Nil;
  if (FRecents.Count > 0) and (AIndex >= 0) and (AIndex < FRecents.Count) then
    Result := FRecents.Items[AIndex];
end;

function TNEDSessionContext.GetProject(const AIndex: Integer): TNEDProject;
begin
  Result := Nil;
  if (FProjects.Count > 0) and (AIndex >= 0) and (AIndex < FProjects.Count) then
    Result := FProjects.Items[AIndex];
end;

procedure TNEDSessionContext.ReadProfileHeader;
var
  DocRoot: TJSONNode;
begin
  DocRoot := FStorage.DocumentElement;
  if DocRoot <> Nil then begin
    FContextID := FStorage.NodeAsString(DocRoot, 'ID', '');
    FName := FStorage.NodeAsString(DocRoot, 'Name', '');
    FCopiedFrom := FStorage.NodeAsString(DocRoot, 'OriginateFrom', '');
    FCreateDate := FStorage.NodeAsInteger(DocRoot, 'CreateDate', 0);
    FModifyDate := FStorage.NodeAsInteger(DocRoot, 'ModifyDate', 0);
    FLastOpenedDate := FStorage.NodeAsInteger(DocRoot, 'LastOpenedDate', 0);
    FTimesOpened := FStorage.NodeAsInteger(DocRoot, 'TimesOpened', 0);
    FTimeUsedMinutes := FStorage.NodeAsInteger(DocRoot, 'TimeUsedMinutes', 0);
  end;
end;

procedure TNEDSessionContext.ReadContext;
var
  DocRoot, Root, SubRoot: TJSONNode;
begin
  DocRoot := FStorage.DocumentElement;
  if DocRoot <> Nil then begin
    Root := DocRoot.FindNode('Context', [jtObject]);
    if Root <> Nil then begin
      SubRoot := Root.FindNode('Projects', [jtObject]);
      ReadProjects(SubRoot);
      //
      SubRoot := Root.FindNode('Favorites', [jtObject]);
      ReadFavorites(SubRoot);
      //
      SubRoot := Root.FindNode('Recents', [jtObject]);
      ReadRecents(SubRoot);
      //
      SubRoot := Root.FindNode('Layout', [jtObject]);
      //
      SubRoot := Root.FindNode('Settings', [jtObject]);
      ReadSettings(SubRoot);
    end;
  end;
end;

procedure TNEDSessionContext.ReadProjects(const ARootNode: TJSONNode);
var
  List, Node: TJSONNode;
  LCount: Integer;
begin
  if ARootNode <> Nil then begin
    LCount := FStorage.NodeAsInteger(ARootNode, 'Count', 0);
    List := ARootNode.FindNode('List', [jtArray]);
    if List <> Nil then begin
      if List.HasChildNodes and (List.ChildNodes.Count <> LCount) then begin // list not complete
        FError := True;
        FErrorMsg := Trim(FErrorMsg + #13#10 + Format('Projects list elements count mismatch, expected: %d, but got: %d.', [LCount, List.ChildNodes.Count]));
        //
        Exit;
      end;
      //
      Node := List.FirstChild;
      while Node <> Nil do begin
        ReadProject(Node, FProjects);
        Node := Node.NextSibling;
      end;
    end;
  end;
end;

procedure TNEDSessionContext.ReadFavorites(const ARootNode: TJSONNode);
var
  List, Node: TJSONNode;
  LCount: Integer;
  Project: TNEDProject;
begin
  if ARootNode <> Nil then begin
    LCount := FStorage.NodeAsInteger(ARootNode, 'Count', 0);
    List := ARootNode.FindNode('List', [jtObject]);
    if List <> Nil then begin
      if List.HasChildNodes and (List.ChildNodes.Count <> LCount) then begin // list not complete
        FError := True;
        FErrorMsg := Trim(FErrorMsg + #13#10 + Format('Favorites list elements count mismatch, expected: %d, but got: %d.', [LCount, List.ChildNodes.Count]));
        //
        Exit;
      end;
      //
      Node := List.FirstChild;
      while Node <> Nil do begin
        if SameText(Node.NodeName, 'ID') then begin
          Project := FindProject(ptUnknown, Node.NodeValue);
          if Project <> Nil then
            FFavorites.Add(Project);
        end;
        //
        Node := Node.NextSibling;
      end;
    end;
  end;
end;

procedure TNEDSessionContext.ReadRecents(const ARootNode: TJSONNode);
var
  List, Node: TJSONNode;
  LCount: Integer;
  Project: TNEDProject;
begin
  if ARootNode <> Nil then begin
    LCount := FStorage.NodeAsInteger(ARootNode, 'Count', 0);
    List := ARootNode.FindNode('List', [jtObject]);
    if List <> Nil then begin
      if List.HasChildNodes and (List.ChildNodes.Count <> LCount) then begin // list not complete
        FError := True;
        FErrorMsg := Trim(FErrorMsg + #13#10 + Format('Recents list elements count mismatch, expected: %d, but got: %d.', [LCount, List.ChildNodes.Count]));
        //
        Exit;
      end;
      //
      Node := List.FirstChild;
      while Node <> Nil do begin
        if SameText(Node.NodeName, 'ID') then begin
          Project := FindProject(ptUnknown, Node.NodeValue);
          if Project <> Nil then
            FRecents.Add(Project);
        end;
        //
        Node := Node.NextSibling;
      end;
    end;
  end;
end;

procedure TNEDSessionContext.ReadWorkspace;
begin

end;

procedure TNEDSessionContext.ReadSettings(const ARootNode: TJSONNode);
var
  LErrorMsg: TNEDString;
begin
  FSettings.Clear;
  if ARootNode <> Nil then begin
    if not FSettings.Read(ARootNode, LErrorMsg) then begin
      FError := True;
      FErrorMsg := Trim(FErrorMsg + #13#10 + LErrorMsg);
    end;
  end;
end;

procedure TNEDSessionContext.ReadProject(const ANode: TJSONNode; const AList: TObjectList<TNEDProject>);
var
  //
  Project: TNEDProject;
begin
  if ANode = Nil then
    Exit;
  //
  Project := Nil; // satisfy compiler
  try
    Project := TNEDProject.Create(FStorage, ANode);
    AList.Add(Project);
  except
    if Project <> Nil then
      Project.Free;
    raise;
  end;
end;

procedure TNEDSessionContext.ContextClear;
begin
  FFavorites.Clear;
  FRecents.Clear;
  FLayout.Clear;
  FSettings.Clear;
  //FProjects.Clear;
  if FLoaded then
    FStorage.Clear;
end;

//Result := FProjects.Count;

function TNEDSessionContext.ContextFavoritesCount: Integer;
begin
  Result := FFavorites.Count;
end;

function TNEDSessionContext.ContextRecentsCount: Integer;
begin
  Result := FRecents.Count;
end;

function TNEDSessionContext.ContextAdd(const AProjectID, AName: TNEDString): TNEDProject;
begin
  try
    Result := Nil;
//    Result := TNEDProject.Create(FStorage, ANode);
//    Result.FID := AID;
//    Result.FIndex :=
//    FProjects.Add(Result);
  except
    if Result <> Nil then
      Result.Free;
    Result := Nil;
  end;
end;

function TNEDSessionContext.ContextAddNew(const AName: TNEDString): TNEDProject;
begin
  try
    Result := Nil;
//    Result := TNEDProject.Create(FStorage, ANode); // (AName, True);
//    Result.FIndex :=
//    FProjects.Add(Result);
//    if ASetAsDefault then
//      FDefaultIndex := Result.FIndex;
  except
    if Result <> Nil then
      Result.Free;
    Result := Nil;
  end;
end;

function TNEDSessionContext.ContextRemove(const AIndex: Integer): Boolean;
begin
  Result := False;
  if (FProjects.Count > 0) and (AIndex >= 0) and (AIndex < FProjects.Count) then begin
    FProjects.Delete(AIndex);
    Result := True;
  end;
end;

function TNEDSessionContext.ContextMove(const AFromIndex, AToIndex: Integer): Boolean;
begin
  Result := False;
  if (FProjects.Count > 0) and
     (AFromIndex <> AToIndex) and
     (AFromIndex >= 0) and (AFromIndex < FProjects.Count) and
     (AToIndex >= 0) and (AToIndex < FProjects.Count)
  then begin
    FProjects.Move(AFromIndex, AToIndex);
    Result := True;
  end;
end;

function TNEDSessionContext.FindProject(const AType: TNEDProjectTypeEnum; const AID: TNEDString): TNEDProject;
var
  i: Integer;
begin
  Result := Nil;
  for i := 0 to FProjects.Count - 1 do begin
    if (((AType > ptUnknown) and (FProjects.Items[i].&Type = AType)) or (AType = ptUnknown)) and SameText(FProjects.Items[i].ID, AID) then begin
      Result := FProjects.Items[i];
      Exit;
    end;
  end;
end;

function TNEDSessionContext.FindFavorite(const AType: TNEDProjectTypeEnum; const AFilePath: TNEDString): TNEDProject;
var
  i: Integer;
begin
  Result := Nil;
  for i := 0 to FFavorites.Count - 1 do begin
    if (FFavorites.Items[i].&Type = AType) and SameText(FFavorites.Items[i].FullFilePath, AFilePath) then begin
      Result := FFavorites.Items[i];
      Exit;
    end;
  end;
end;

function TNEDSessionContext.FindRecent(const AType: TNEDProjectTypeEnum; const AFilePath: TNEDString): TNEDProject;
var
  i: Integer;
begin
  Result := Nil;
  for i := 0 to FRecents.Count - 1 do begin
    if (FRecents.Items[i].&Type = AType) and SameText(FRecents.Items[i].FullFilePath, AFilePath) then begin
      Result := FRecents.Items[i];
      Exit;
    end;
  end;
end;

function TNEDSessionContext.FindRecentFile(const AFilePath: TNEDString): TNEDProject;
var
  i: Integer;
  Project: TNEDProject;
begin
  Result := Nil;
  for i := 0 to FRecents.Count - 1 do begin
    Project := FRecents.Items[i];
    if (Project.&Type = ptProject) and Project.ContainsFile(AFilePath) then begin
      Result := Project;
      Exit;
    end;
  end;
  //
  for i := 0 to FRecents.Count - 1 do begin
    Project := FRecents.Items[i];
    if (Project.&Type = ptFile) and SameText(Project.FullFilePath, AFilePath) then begin
      Result := Project;
      Exit;
    end;
  end;
end;

//    FProjects: TObjectList<TNEDProject>;
//    //
//    FFavorites: TObjectList<TNEDProject>;
//    FRecent: TObjectList<TNEDProject>;
//    FLayout: TNEDLayout;
//    FSettings: TNEDSettings;

procedure TNEDSessionContext.LoadContext(const AProfilePath: TNEDString);
begin
  try
    FError := False;
    FErrorMsg := '';
    ContextClear;
    FStorage.Clear;
    FStorageFileName := IncludeTrailingPathDelimiter(AProfilePath) + 'profile.jcfg';
    FStorage.LoadFromFile(FStorageFileName);
    FLoaded := FStorage.Empty;
    if FLoaded then begin
      ReadProfileHeader;
      ReadContext;
      ReadWorkspace;
    end;
  except
    // no error here
    on E: Exception do begin
      FError := True;
      FErrorMsg := E.ClassName + ': ' + E.Message;
    end;
  end;
end;

procedure TNEDSessionContext.LoadSession(const ASessionPath: TNEDString);
begin

end;

procedure TNEDSessionContext.LoadProject(const AProjectPath: TNEDString);
begin

end;

procedure TNEDSessionContext.LoadFile(const AFilePath: TNEDString);
begin

end;

end.

