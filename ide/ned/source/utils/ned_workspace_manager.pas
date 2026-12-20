//
// Nitro EDitor
// version 1.0
//
// Author: Grzegorz Molenda
// Created: 2024-12-27
// Modified: 2026-10
// All rights reserved.
//

unit ned_workspace_manager;

interface

uses
  SysUtils,
  Classes,
  Controls,
  Messages,
  UITypes,
  uFolders,
  ned_common_simple_types,
  ned_session_context,
  ned_projects,
  ned_editor_buffer,
  ned_editor_view,
  ned_source_view,
  ned_splitview_manager,
  ned_dialog_message;

const
  WM_NED_CLEAR_WORKSPACE = WM_USER + 1;

type
  TNEDMessageClearWorkspace = record
    Buttons: TNEDDialogButtons;
    Title: TNEDString;
    Question: TNEDString;
  end;

  TNEDWorkspaceManager = class;

  TNEDWorkspace = class
  private
    FWorkspaceManager: TNEDWorkspaceManager;
    FEmpty: Boolean;
    FWorkspaceEntries: TEntryView; // owned by TNEDMainForm.boxWorkSpace object
    FViewForm: TNEDViewForm; // owned by TNEDMainForm.pnlWorkSpace object
    FActiveEditor: TNEDEditorView; // reference to active editor view
  private
//    FEditorSettings: TNEDEditorSettings;
//    FTerminalSettings: TNEDTerminalSettings;
//    FCodeFormatting: TNEDCodeFormatting;
//    FCodeCompletion: TNEDCodeCompletion;
//    FVersioningSettings: TNEDVersioningSettings;
//    FSnippets: TNEDSnippets;
//    FTemplates: TNEDTemplates;
//    FMacros: TNEDMacros;
//    FAISettings: TNEDAISettings;
//    FSearchHistory: TNEDSearchHistory;
//    FReplaceHistory: TNEDReplaceHistroy;
//    //
//    FCompilerSettings: TNEDCompilerSettings;
//    FDebugerSettings: TNEDDebuggerSettings;
//    //
//    FWindowLayout: TNEDWindowLayout;
//    FOpenEditors: TNEDOpenEditors;
//    //
//    FPlugins: TNEDPlugins;
//    FExternalTools: TNEDExternalTools;
  protected
  public
    constructor Create(const Owner: TNEDWorkspaceManager);
    destructor Destroy; override;
    //
    procedure CreateEntries(const AParentControl: TWinControl);
    procedure CreateViewForm(const AParentControl: TWinControl);
    procedure DestroyControls;
    procedure Clear;
    //
    function CreateProjectGroup(const AGroupName: TNEDString): TEntryItem;
    function CreateProject(const ProjectGroup: TEntryItem; const AProjectName: TNEDString): TEntryItem;
    function AddProject(const AProjectGroup: TEntryItem; const AProjectPath: TNEDString): TEntryItem;
    function AddFile(const AProject: TEntryItem; const AFilePath: TNEDString): TEntryItem;
    function GetFirstProjectGroup: TEntryItem;
    function GetFirstProject: TEntryItem;
    //function FindProject(): TEntryItem;
    function FindParentProjectFromFileName(const AFileName: TNEDString): TEntryItem;
    function FindFileInProject(const AProject: TEntryItem; const AFilePath: TNEDString): TEntryItem;
    //
    property Empty: Boolean read FEmpty;
    property Entries: TEntryView read FWorkspaceEntries;
    property ViewForm: TNEDViewForm read FViewForm;
    property ActiveEditor: TNEDEditorView read FActiveEditor write FActiveEditor;
  end;

  TNEDWorkspaceManager = class
  private
    FWorkspace: TNEDWorkspace;
    //
    function GetEntries: TEntryView;
    function GetViewForm: TNEDViewForm;
  public
    constructor Create;
    destructor Destroy; override;
    //
    procedure CreateWorkspace(const AParentWorkspaceEntriesControl: TWinControl; const AParentWorkspaceViewControl: TWinControl);
    procedure DestroyWorkspace;
    procedure ClearWorkspace;
    //
    function NewProject(const AName: TNEDString): TNEDProject;
    function NewProjectGroup(const AName: TNEDString): TNEDProject;
    //
    function AddProject(const AProject: TNEDProject): TNEDProject;
    function AddProjectGroup(const AProject: TNEDProject): TNEDProject;
    //
    function Open(const AFilePath: TNEDString; const SplitType: TNEDSplitViewTypeEnum = stSplitNone): Boolean;
    function OpenProjectGroup(const AProjectPath: TNEDString): TNEDProject;
    function OpenProject(const AProjectPath: TNEDString): TNEDProject;
    function OpenFile(const AFilePath: TNEDString): TNEDProject;
    //
    procedure SelectWorkspaceProjectEntry(const Project: TNEDProject; const Buffer: TNEDEditorBuffer);
    procedure SetActiveEditor(const Editor: TNEDEditorView);
    function GetActiveEditor: TNEDEditorView;
    //
    property NEDEntries: TEntryView read GetEntries;
    property NEDViewForm: TNEDViewForm read GetViewForm;
  end;

//var
//  NEDWorkspace: TNEDWorkspaceManager;

implementation

uses
  Windows,
  Forms,
  Dialogs,
  ned_main,
  ned_home_page,
  ned_editor_context;

{ TNEDWorkspace }

constructor TNEDWorkspace.Create(const Owner: TNEDWorkspaceManager);
begin
  FWorkspaceManager := Owner;
  FEmpty := True;
  FWorkspaceEntries := Nil;
  FViewForm := Nil;
  FActiveEditor := Nil;
end;

destructor TNEDWorkspace.Destroy;
begin

  inherited;
end;

procedure TNEDWorkspace.CreateEntries(const AParentControl: TWinControl);
begin
  if FWorkspaceEntries = Nil then begin
    FWorkspaceEntries := TEntryView.Create(AParentControl);
    FWorkspaceEntries.Parent := AParentControl;
    FWorkspaceEntries.Align := alClient;
    FWorkspaceEntries.ParentColor := True;
    FWorkspaceEntries.BorderStyle := bsNone;
    //FWorkspaceEntries.ActiveColor := ;
    //FWorkspaceEntries.SelectedColor := ;
    //FWorkspaceEntries.EntryImages := ImageList1;
    FWorkspaceEntries.TabStop := True;
    //FWorkspaceEntries.OnChange := FilesViewChanged;
    //FWorkspaceEntries.OnItemGetType := FilesViewItemGetType;
    //FWorkspaceEntries.OnItemSelection := FilesViewItemSelection;
    FWorkspaceEntries.Show;
  end;
end;

procedure TNEDWorkspace.CreateViewForm(const AParentControl: TWinControl);
begin
  if FViewForm = Nil then begin
    FViewForm := TNEDViewForm.Create(AParentControl);
    FViewForm.Parent := AParentControl;
    FViewForm.Align := alClient;
    FViewForm.Show;
  end;
end;

procedure TNEDWorkspace.DestroyControls;
begin
  if FWorkspaceEntries <> Nil then
    FWorkspaceEntries.Free;
  FWorkspaceEntries := Nil;
  //
  if FViewForm <> Nil then
    FViewForm.Free;
  FViewForm := Nil;
  //
  FEmpty := True;
end;

procedure TNEDWorkspace.Clear;
begin
  if FWorkspaceEntries <> Nil then begin
    FWorkspaceEntries.Clear;
  end;
  if FViewForm <> Nil then begin
    FViewForm.CloseEditorViews;
  end;
end;

function TNEDWorkspace.CreateProjectGroup(const AGroupName: TNEDString): TEntryItem;
begin
  FWorkspaceEntries.BeginUpdate;
  try
    Result := FWorkspaceEntries.Entries.Add;
    if Length(AGroupName) > 0 then
      Result.Caption := AGroupName
    else
      Result.Caption := 'Unnamed project group';
    FEmpty := False;
  finally
    FWorkspaceEntries.EndUpdate;
  end;
end;

function TNEDWorkspace.CreateProject(const ProjectGroup: TEntryItem; const AProjectName: TNEDString): TEntryItem;
begin
  FWorkspaceEntries.BeginUpdate;
  try
    Result := ProjectGroup.Items.Add;
    if Length(AProjectName) > 0 then
      Result.Caption := AProjectName
    else
      Result.Caption := 'Unnamed project';
    FEmpty := False;
  finally
    FWorkspaceEntries.EndUpdate;
  end;
end;

function TNEDWorkspace.AddProject(const AProjectGroup: TEntryItem; const AProjectPath: TNEDString): TEntryItem;
var
  Project: TNEDProject;
  Entry: TEntryItem;
begin
  FWorkspaceEntries.BeginUpdate;
  try
    Project := FWorkspaceManager.OpenProject(AProjectPath);
    if Project = Nil then begin
      Entry := GetFirstProject;
      if Entry = Nil then begin
        Project := FWorkspaceManager.NewProject('Unnamed project');
      end
      else
        Project := TNEDProject(Entry.Data);
    end;
    //
    Assert(Project <> Nil);
    Result := Project.CreateWorkspaceEntries(AProjectGroup);
    FWorkspaceEntries.Selected := Result;
    //
    Project.Touch;
  finally
    FWorkspaceEntries.EndUpdate;
  end;
end;

function TNEDWorkspace.AddFile(const AProject: TEntryItem; const AFilePath: TNEDString): TEntryItem;
var
  Project: TNEDProject;
  Entry: TEntryItem;
  ProjectEntry, FilesEntry: TEntryItem;
begin
  FWorkspaceEntries.BeginUpdate;
  try
    Project := FWorkspaceManager.OpenFile(AFilePath);
    if Project = Nil then begin
      Entry := GetFirstProject;
      if Entry = Nil then begin
        Project := FWorkspaceManager.NewProject('Unnamed project');
      end
      else
        Project := TNEDProject(Entry.Data);
    end;
    //
    Assert(Project <> Nil);
    Result := Project.CreateWorkspaceEntries(AProject);
    //FWorkspaceEntries.Selected := Result;
    //
    Project.Touch;
  finally
    FWorkspaceEntries.EndUpdate;
  end;
end;

function TNEDWorkspace.GetFirstProjectGroup: TEntryItem;
begin
  Result := FWorkspaceEntries.GetFirstEntry;
end;

function TNEDWorkspace.GetFirstProject: TEntryItem;
begin
  Result := FWorkspaceEntries.GetFirstEntry;
  while Result <> Nil do begin
    if (Result.Data <> Nil) and (TNEDProject(Result.Data).&Type = ptProject) then
      Exit;
    //
    Result := FWorkspaceEntries.GetNextEntry(Result);
  end;
end;

function TNEDWorkspace.FindParentProjectFromFileName(const AFileName: TNEDString): TEntryItem;
var
  Project: TNEDProject;
begin
  Result := FWorkspaceEntries.GetFirstEntry;
  while Result <> Nil do begin
    if (Result.Data <> Nil) and (TNEDProject(Result.Data).&Type = ptProject) then begin
      Project := TNEDProject(Result.Data);
      if Project.ContainsFile(AFileName) then
        Exit(Result);
    end;
    //
    Result := FWorkspaceEntries.GetNextEntry(Result);
  end;
  Result := Nil;
end;

function TNEDWorkspace.FindFileInProject(const AProject: TEntryItem; const AFilePath: TNEDString): TEntryItem;
var
  Project: TNEDProject;
  ProjectFile: TNEDProjectFile;
  Entry: TEntryItem;
begin
  Result := Nil;
  if (AProject <> Nil) and (AProject.Data <> Nil) and (TNEDProject(AProject.Data).&Type = ptProject) then begin
    Project := TNEDProject(AProject.Data);
    ProjectFile := Project.FindFile(AFilePath);
    if ProjectFile <> Nil then begin
      Entry := FWorkspaceEntries.GetFirstEntry;
      while Entry <> Nil do begin
        if (Entry.Data <> Nil) and (TObject(Entry.Data) is TNEDProjectFile) and (TNEDProjectFile(Entry.Data).AbsoluteFilePath = AFilePath) then begin
          Exit(Entry);
        end;
        //
        Entry := FWorkspaceEntries.GetNextEntry(Entry);
      end;
    end;
  end;
end;

{ TNEDWorkspaceManager }

constructor TNEDWorkspaceManager.Create;
begin
  FWorkspace := TNEDWorkspace.Create(Self);
end;

destructor TNEDWorkspaceManager.Destroy;
begin
  FWorkspace.Free;
  inherited;
end;

function TNEDWorkspaceManager.GetEntries: TEntryView;
begin
  Result := FWorkspace.Entries;
end;

function TNEDWorkspaceManager.GetViewForm: TNEDViewForm;
begin
  Result := FWorkspace.ViewForm;
end;

procedure TNEDWorkspaceManager.CreateWorkspace(const AParentWorkspaceEntriesControl: TWinControl; const AParentWorkspaceViewControl: TWinControl);
begin
  FWorkspace.CreateEntries(AParentWorkspaceEntriesControl);
  FWorkspace.CreateViewForm(AParentWorkspaceViewControl);
  //
  NEDViewForm.BringToFront;
end;

procedure TNEDWorkspaceManager.DestroyWorkspace;
begin
  FWorkspace.DestroyControls;
end;

procedure TNEDWorkspaceManager.ClearWorkspace;
begin

end;

function TNEDWorkspaceManager.NewProject(const AName: TNEDString): TNEDProject;
begin
  Result := TNEDProject.Create(ptProject, '', AName);
end;

function TNEDWorkspaceManager.NewProjectGroup(const AName: TNEDString): TNEDProject;
begin

end;

function TNEDWorkspaceManager.AddProject(const AProject: TNEDProject): TNEDProject;
begin

end;

function TNEDWorkspaceManager.AddProjectGroup(const AProject: TNEDProject): TNEDProject;
begin

end;

function TNEDWorkspaceManager.Open(const AFilePath: TNEDString; const SplitType: TNEDSplitViewTypeEnum = stSplitNone): Boolean;

  function AskForWorkspaceClearing: Boolean;
  var
    Msg: TNEDMessageClearWorkspace;
  begin
    SetLength(Msg.Buttons, 3);
    FillChar(Msg.Buttons[0], SizeOf(TNEDDialogButtons) * 3, 0);
    Msg.Buttons[0].&Type := mbYes;
    Msg.Buttons[0].Caption := 'Clear';
    Msg.Buttons[1].&Type := mbNo;
    Msg.Buttons[1].Caption := 'Add';
    Msg.Buttons[2].&Type := mbCancel;
    Msg.Buttons[2].Caption := 'Cancel';
    Msg.Title := 'Clear workspace';
    Msg.Question := 'Current workspace is not empty.'#13#10 +
                    'While opening project group "' + ExtractFileName(AFilePath) + '",'#13#10 +
                    'would You like to:'#13#10 +
                    '  [C]lear workspace and open selected project group'#13#10 +
                    'or'#13#10 +
                    '  [A]dd to this workspace ?';
    //
    Result := SendMessage(Application.MainForm.Handle, WM_NED_CLEAR_WORKSPACE, 0, Integer(@Msg)) = 1;
    //
    FillChar(Msg.Buttons[0], SizeOf(TNEDDialogButtons) * 3, 0);
    SetLength(Msg.Buttons, 0);
    Msg.Title := '';
    Msg.Question := '';
  end;

var
  ext: TNEDString;
  Project: TNEDProject;
  ProjectGroup, ParentProject, Entry: TEntryItem;
  EditorContextReference: TNEDEditorContext;
begin
  ext := ExtractFileExt(AFilePath);
  if SameText(ext, '.npg') then begin // NitroPascal project group
    if not FWorkspace.Empty and AskForWorkspaceClearing then begin
    end;
    Project := OpenProjectGroup(AFilePath);
    Project := AddProjectGroup(Project);
    Exit;
  end;
  //
  if SameText(ext, '.npe') then begin // NitroPascal project
    if not FWorkspace.Empty then begin
      ProjectGroup := FWorkspace.GetFirstProjectGroup;
    end
    else begin
      ProjectGroup := FWorkspace.CreateProjectGroup('');
    end;
    Assert(ProjectGroup <> Nil);
    // find project from file or create one
    ParentProject := FWorkspace.FindParentProjectFromFileName(AFilePath);
    if ParentProject = Nil then
      Entry := FWorkspace.AddProject(ProjectGroup, AFilePath)
    else
      Entry := ParentProject;
    ProjectGroup.Expand;
    Entry.Expand;
    if NEDViewForm.OpenFile(AFilePath, EditorContextReference, SplitType) then begin
      EditorContextReference.WorkspaceEntry := Entry;
      EditorContextReference.Info.Project := TObject(Entry.Data);
      TNEDProject(Entry.Data).AddEditor(EditorContextReference); // adds to owner list
      FWorkspace.FActiveEditor := EditorContextReference.Info.Editor;
      NEDMainForm.sliFileZoom.Value := FWorkspace.FActiveEditor.Zoom;
    end;
    Exit;
  end;
  //
  // probably .npc file
  if not FWorkspace.Empty then begin
    ProjectGroup := FWorkspace.GetFirstProjectGroup;
  end
  else begin
    ProjectGroup := FWorkspace.CreateProjectGroup('');
  end;
  Assert(ProjectGroup <> Nil);
  //Entry := FWorkspace.AddFile(ProjectGroup, AFilePath);
  // find project from file or create one
  ParentProject := FWorkspace.FindParentProjectFromFileName(AFilePath);
  if ParentProject = Nil then
    Entry := FWorkspace.AddFile(ProjectGroup, AFilePath)
  else
    Entry := ParentProject;
//    Entry := FWorkspace.FindFileInProject(ParentProject, AFilePath);
  ProjectGroup.Expand;
  Entry.Expand;
  if NEDViewForm.OpenFile(AFilePath, EditorContextReference, SplitType) then begin
    EditorContextReference.WorkspaceEntry := Entry;
    EditorContextReference.Info.Project := TObject(Entry.Data);
    TNEDProject(Entry.Data).AddEditor(EditorContextReference); // adds to owner list
    FWorkspace.FActiveEditor := EditorContextReference.Info.Editor;
    NEDMainForm.sliFileZoom.Value := FWorkspace.FActiveEditor.Zoom;
  end;
end;

function TNEDWorkspaceManager.OpenProjectGroup(const AProjectPath: TNEDString): TNEDProject;
begin
  Result := NEDHomeForm.FindProjectGroup(AProjectPath);
  if Result = Nil then
    raise Exception.Create('Not implemented !!!');
//    Result := TNEDProject.Create(ptProjectGroup, AProjectPath);
end;

procedure TNEDWorkspaceManager.SelectWorkspaceProjectEntry(const Project: TNEDProject; const Buffer: TNEDEditorBuffer);
var
  FilesEntry: TEntryItem;
  FileEntry: TEntryItem;
begin
  FilesEntry := Project.FilesEntry;
  FileEntry := FilesEntry.Items.GetFirstEntry(FilesEntry);
  while FileEntry <> Nil do begin
    if (TObject(FileEntry.Data) is TNEDProjectFile) and SameText(TNEDProjectFile(FileEntry.Data).FullFilePath, Buffer.FilePath) then begin
      NEDEntries.Selected := FileEntry;
      Exit;
    end;
    FileEntry := FilesEntry.Items.GetNextEntrySibling(FileEntry);
  end;
end;

procedure TNEDWorkspaceManager.SetActiveEditor(const Editor: TNEDEditorView);
begin
  FWorkspace.ActiveEditor := Editor;
  NEDMainForm.sliFileZoom.Value := Editor.Zoom;
end;

function TNEDWorkspaceManager.GetActiveEditor: TNEDEditorView;
begin
  Result := FWorkspace.ActiveEditor;
end;

function TNEDWorkspaceManager.OpenProject(const AProjectPath: TNEDString): TNEDProject;
begin
  Result := NEDHomeForm.FindProject(AProjectPath);
//  if Result = Nil then
//    raise Exception.Create('Not implemented !!!');
    //Result := NEDHomeForm.Profile.  // TNEDProject.Create(ptProject, AProjectPath);
end;

function TNEDWorkspaceManager.OpenFile(const AFilePath: TNEDString): TNEDProject;
begin
//  Result := TNEDProject.Create(ptFile, AFilePath);
  Result := NEDHomeForm.FindProjectFile(AFilePath);
end;

end.

