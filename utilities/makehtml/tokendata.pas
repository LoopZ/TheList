// Copyright 2026, Jerome Shidel
// The Clear BSD License
// All rights reserved.

unit TokenData;

{$mode objfpc}{$H+}

{$I patches.pp}  // Various compiler directives to "fix" things.
{$I version.def} // Version information defines

interface

uses
  {$IFDEF USES_CWString} cwstring, {$ENDIF}
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils,
  { you can add units after this }
  Version, PasExt, BinTree, GloData;

type
  // Record for text parse scanning
  TTokenMaps = record
    General : TBinaryTree;  // General Global Tokens
  end;

var
  // Token parser data
  TokenMaps : TTokenMaps;

procedure CreateTokens(Node : TBinaryTreeNode);

implementation

procedure SplitUniqueID(const UniqueID, Prefix : String; var ID, Sub : String);
var
   P : Integer;
begin
  Sub:='';
  ID:=ExcludeLeading(Uppercase(UniqueID), Prefix);
  P := Pos('+', ID);
  if P > 0 then begin
    Sub:=Copy(ID, P+1);
    SetLength(ID, P-1);
  end;
end;

procedure AddToken(const ID, Link : String);
begin
  // WriteLn(ID, TAB, Link);
end;

procedure AddMemoryTokens(Node : TBinaryTreeNode);
var
  ID, Sub, T : String;
begin
  SplitUniqueID(Node.UniqueID, 'M', ID, Sub);
  T:=ID+'H';
  AddToken(T, '');
  Insert('H:', T, 5);
  AddToken(T, '');
end;

procedure CreateTokens(Node: TBinaryTreeNode);
begin
  if not Assigned(Node) then Exit;
  case ListFiles[High(ListFiles)].Kind of
    lfList : case ListFiles[High(ListFiles)].Name of
      'MEMORY' : AddMemoryTokens(Node);
    end;
  end;
end;

initialization

  TokenMaps.General:=TBinaryTree.Create;

finalization

end.

