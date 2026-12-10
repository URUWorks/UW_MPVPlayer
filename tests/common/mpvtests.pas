{*
 * URUWorks MPVPlayer - tests
 *
 * What every test program shares: checks, the counters of the events and the
 * loops that let the queued events arrive. No LCL unit: the GUI tests set
 * ProcessMessages to Application.ProcessMessages.
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

unit MPVTests;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type
  TProcessMessages = procedure of object;

  { THandlers }

  // counters of the core's events
  THandlers = class
  public
    Loaded, Restarts, TimeEvents, Pauses, EndFiles: Integer;
    LastTime: Integer;
    procedure Reset;
    procedure FileLoaded(Sender: TObject);
    procedure Restart(Sender: TObject);
    procedure Time(ASender: TObject; AParam: Integer);
    procedure Pause(Sender: TObject);
    procedure EndFile(ASender: TObject; AReason, AError: Integer);
  end;

var
  H: THandlers;
  Fails: Integer = 0;
  ProcessMessages: TProcessMessages = NIL;

procedure Section(const AName: String);
procedure Check(const ACond: Boolean; const AMsg: String);
// runs the queued events (CheckSynchronize) and the GUI's messages
procedure Pump(const AMs: Integer);
// pumps until ACond^ >= AValue, or AMs
function WaitFor(const ACond: PInteger; const AValue, AMs: Integer): Boolean;
// a file of the media folder (first parameter, default tests/media)
function Media(const AName: String): String;
// the selected sections (second parameter, comma separated; empty = all)
function Selected(const ASection: String): Boolean;
// prints the result and sets the exit code
procedure Finish;

implementation

procedure THandlers.Reset;
begin
  Loaded := 0; Restarts := 0; TimeEvents := 0; Pauses := 0; EndFiles := 0;
  LastTime := -1;
end;

procedure THandlers.FileLoaded(Sender: TObject); begin Inc(Loaded); end;
procedure THandlers.Restart(Sender: TObject); begin Inc(Restarts); end;
procedure THandlers.Time(ASender: TObject; AParam: Integer); begin Inc(TimeEvents); LastTime := AParam; end;
procedure THandlers.Pause(Sender: TObject); begin Inc(Pauses); end;
procedure THandlers.EndFile(ASender: TObject; AReason, AError: Integer); begin Inc(EndFiles); end;

procedure Section(const AName: String);
begin
  WriteLn('--- ', AName);
  Flush(Output);
end;

procedure Check(const ACond: Boolean; const AMsg: String);
begin
  if ACond then
    WriteLn('OK   ', AMsg)
  else
  begin
    WriteLn('FAIL ', AMsg);
    Inc(Fails);
  end;
  Flush(Output);
end;

procedure PumpOnce;
begin
  if Assigned(ProcessMessages) then ProcessMessages;
  CheckSynchronize(5);
end;

procedure Pump(const AMs: Integer);
var
  t: QWord;
begin
  t := GetTickCount64 + AMs;
  while GetTickCount64 < t do PumpOnce;
end;

function WaitFor(const ACond: PInteger; const AValue, AMs: Integer): Boolean;
var
  t: QWord;
begin
  t := GetTickCount64 + AMs;
  while (ACond^ < AValue) and (GetTickCount64 < t) do PumpOnce;
  Result := ACond^ >= AValue;
end;

function Media(const AName: String): String;
var
  dir: String;
begin
  dir := ParamStr(1);
  if dir = '' then dir := ExtractFilePath(ParamStr(0)) + '../media';
  Result := IncludeTrailingPathDelimiter(ExpandFileName(dir)) + AName;
end;

function Selected(const ASection: String): Boolean;
var
  s: String;
begin
  s := ',' + LowerCase(ParamStr(2)) + ',';
  Result := (ParamStr(2) = '') or (Pos(',' + LowerCase(ASection) + ',', s) > 0);
end;

procedure Finish;
begin
  WriteLn('FAILS: ', Fails);
  ExitCode := Ord(Fails > 0);
end;

initialization
  H := THandlers.Create;
  H.Reset;

finalization
  H.Free;

end.
