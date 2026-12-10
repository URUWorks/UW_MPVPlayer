{*
 * URUWorks MPVPlayer - migrate27
 *
 * Adapts a project to MPVPlayer 2.7, where the core options, events and
 * methods of TMPVPlayer are only in its Core subcomponent:
 *
 *   .lfm  OnFileLoaded = mpvFileLoaded   ->  Core.OnFileLoaded = mpvFileLoaded
 *   .pas  mpv.Play(f); mpv.OnPlay := ... ->  mpv.Core.Play(f); mpv.Core.OnPlay := ...
 *         uses ..., MPVPlayer;            ->  uses ..., MPVPlayer, MPVPlayer.Core;
 *
 * Usage: migrate27 <folder of the project> (or a file in it, e.g. the .lpr)
 * (from the IDE: open migrate27.lpi, Run > Run Parameters, the folder)
 * Every file it changes is copied first to <file>.bak. Run it with the form
 * files closed in the IDE. "with Player do" blocks are not changed: the tool
 * lists them so they can be fixed by hand.
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

program migrate27;

{$mode objfpc}{$H+}
// a console program also when it's built from the IDE as an "Application"
// (Windows: without a console WriteLn fails with "File not open")
{$IFDEF WINDOWS}{$APPTYPE CONSOLE}{$ENDIF}

uses
  Classes, SysUtils, StrUtils, RegExpr;

const
  // what moved from TMPVPlayer to TMPVPlayer.Core
  CORE_MEMBERS: array[0..121] of String = (
    'AddOption', 'ApplyEqualizer', 'AutoLoadSubtitle', 'AutoStartPlayback',
    'ClearAudioFilters', 'ClearVideoFilters', 'Close', 'DetectVideoCrop',
    'EnableEqualizer', 'Error', 'FileName', 'GetAudioMute', 'GetAudioVolume',
    'GetCurrentFrame', 'GetEqualizerBand', 'GetEqualizerPreset', 'GetErrorString',
    'GetMediaLenInFrames', 'GetMediaLenInMs', 'GetMediaLenInSecs',
    'GetMediaPosInMs', 'GetMediaPosInSecs', 'GetPlayerHandle',
    'GetScreenshotToBitmap', 'GetTracks', 'GetVersionString', 'GetVideoFPS',
    'GetVideoHeight', 'GetVideoTotalFrames', 'GetVideoWidth', 'HasVideoTrack',
    'Initialized', 'InvalidateOverlayText', 'IsLibMPVAvailable', 'IsMediaLoaded',
    'IsPaused', 'IsPlaying', 'LoadTrack', 'LogLevel', 'Loop', 'MPVFileName',
    'NextFrame', 'OnAudioReconfig', 'OnBuffering', 'OnCommandReplyEvent',
    'OnEndFile', 'OnEventReceived', 'OnFileLoaded', 'OnGetReplyEvent',
    'OnLogMessage', 'OnPause', 'OnPlay', 'OnPlaybackRestart', 'OnSeek',
    'OnSetReplyEvent', 'OnStartFile', 'OnStatusChange', 'OnStop',
    'OnTimeChanged', 'OnTracksChanged', 'OnVideoReconfig', 'OnVideoResize',
    'Pause', 'Play', 'PreviousFrame', 'ReloadTrack', 'RemoveOption',
    'RemoveTrack', 'ResetEqualizer', 'Resume', 'SMPTEMode',
    'ScreenshotToClipboard', 'ScreenshotToFile', 'SeekInFrames', 'SeekInMs',
    'SeekInPercent', 'SeekInSecs', 'SeekTo', 'SetAudioFilters', 'SetAudioMute',
    'SetAudioVolume', 'SetEqualizerBand', 'SetEqualizerPreset',
    'SetMediaPosInMs', 'SetPlaybackRate', 'SetPlaybackSpeed', 'SetPreamp',
    'SetSubtitleColor', 'SetSubtitleFont', 'SetSubtitleSize', 'SetTextColor',
    'SetTextFont', 'SetTextHAlign', 'SetTextSize', 'SetTextVAlign', 'SetTrack',
    'SetVideoCrop', 'SetVideoFilters', 'GetVideoCrop', 'IsVideoCropped', 'ShowOverlayText', 'ShowText',
    'StartOptions', 'Status', 'Stop', 'TogglePause', 'TrackList', 'UseHWDec',
    'YTDLPFileName', 'mpv_abort_async_command_', 'mpv_command_',
    'mpv_command_node_', 'mpv_get_property_boolean', 'mpv_get_property_double',
    'mpv_get_property_int64', 'mpv_get_property_string_',
    'mpv_set_option_string_', 'mpv_set_pause', 'mpv_set_property_boolean',
    'mpv_set_property_double', 'mpv_set_property_int64',
    'mpv_set_property_string_');

type
  TReplacer = class
    function Replace(ARe: TRegExpr): RegExprString;
  end;

var
  Members: TStringList;      // CORE_MEMBERS, sorted
  Players: TStringList;      // names of the TMPVPlayer components/variables
  Changed: Integer = 0;

function TReplacer.Replace(ARe: TRegExpr): RegExprString;
var
  m: String;
begin
  // Match[1]: the player with what qualifies it ("frmMain.MPV")
  m := ARe.Match[2];
  if SameText(m, 'IsVideoCropped') then
    Result := '(not ' + ARe.Match[1] + '.Core.VideoCrop.IsEmpty)'
  else if SameText(m, 'GetVideoCrop') then
    Result := ARe.Match[1] + '.Core.VideoCrop'
  else if Members.IndexOf(m) >= 0 then
    Result := ARe.Match[1] + '.Core.' + m
  else
    Result := ARe.Match[0];
end;

procedure Backup(const AFileName: String);
var
  src, dst: TFileStream;
begin
  // a byte for byte copy (encoding and line ends as they are)
  if FileExists(AFileName + '.bak') then Exit;
  src := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    dst := TFileStream.Create(AFileName + '.bak', fmCreate);
    try
      dst.CopyFrom(src, 0);
    finally
      dst.Free;
    end;
  finally
    src.Free;
  end;
end;

// the file as it is (encoding, BOM and line ends are kept)
function LoadText(const AFileName: String): String;
var
  fs: TFileStream;
begin
  Result := '';
  fs := TFileStream.Create(AFileName, fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, fs.Size);
    if fs.Size > 0 then fs.ReadBuffer(Result[1], fs.Size);
  finally
    fs.Free;
  end;
end;

procedure SaveText(const AFileName, AText: String);
var
  fs: TFileStream;
begin
  fs := TFileStream.Create(AFileName, fmCreate);
  try
    if AText <> '' then fs.WriteBuffer(AText[1], Length(AText));
  finally
    fs.Free;
  end;
end;

// the line end the file uses
function LineBreakOf(const AText: String): String;
begin
  if Pos(#13#10, AText) > 0 then
    Result := #13#10
  else
    Result := #10;
end;

// lines -> text with the line end and the final line end of the original
function JoinLines(const L: TStrings; const AOriginal: String): String;
var
  lb: String;
begin
  lb := LineBreakOf(AOriginal);
  L.LineBreak := lb;
  L.TrailingLineBreak := (AOriginal <> '') and (AOriginal[Length(AOriginal)] = #10);
  Result := L.Text;
end;

procedure FindFiles(const ADir: String; const AList: TStrings);
var
  sr: TSearchRec;
  ext: String;
begin
  if FindFirst(IncludeTrailingPathDelimiter(ADir) + '*', faAnyFile, sr) = 0 then
  try
    repeat
      if (sr.Name = '.') or (sr.Name = '..') then Continue;
      if (sr.Attr and faDirectory) <> 0 then
      begin
        if not SameText(sr.Name, 'lib') and not SameText(sr.Name, 'backup') then
          FindFiles(IncludeTrailingPathDelimiter(ADir) + sr.Name, AList);
      end
      else
      begin
        ext := LowerCase(ExtractFileExt(sr.Name));
        if (ext = '.lfm') or (ext = '.pas') or (ext = '.pp') or (ext = '.lpr') or (ext = '.inc') then
          AList.Add(IncludeTrailingPathDelimiter(ADir) + sr.Name);
      end;
    until FindNext(sr) <> 0;
  finally
    FindClose(sr);
  end;
end;

// "Core." before the core properties of every TMPVPlayer object of a form
function MigrateLfm(const L: TStrings): Boolean;
var
  i, depth, playerIndent, ind: Integer;
  s, t, prop: String;
  re: TRegExpr;
begin
  Result := False;
  playerIndent := -1;
  re := TRegExpr.Create('^\s*(object|inline|inherited)\s+(\w+)\s*:\s*TMPVPlayer\b');
  try
    for i := 0 to L.Count-1 do
    begin
      s := L[i];
      t := TrimLeft(s);
      ind := Length(s) - Length(t);
      if re.Exec(s) then
      begin
        playerIndent := ind;
        if Players.IndexOf(re.Match[2]) < 0 then Players.Add(re.Match[2]);
        Continue;
      end;
      if playerIndent < 0 then Continue;
      // the end of the player, or a child object: stop
      if (ind <= playerIndent) or StartsText('object ', t) or StartsText('inline ', t) or StartsText('inherited ', t) then
      begin
        if (ind <= playerIndent) then playerIndent := -1;
        Continue;
      end;
      if ind <> playerIndent + 2 then Continue; // values of a multi-line property
      depth := Pos('=', t);
      if depth = 0 then Continue;
      prop := Trim(Copy(t, 1, depth-1));
      // StartOptions.Strings -> StartOptions
      if Pos('.', prop) > 0 then prop := Copy(prop, 1, Pos('.', prop)-1);
      if Members.IndexOf(prop) >= 0 then
      begin
        L[i] := Copy(s, 1, ind) + 'Core.' + t;
        Result := True;
      end;
    end;
  finally
    re.Free;
  end;
end;

procedure FindPlayerVars(const L: TStrings);
var
  re: TRegExpr;
  names: TStringArray;
  n, w: String;
  k: Integer;
begin
  // "mpv: TMPVPlayer;", "a, b: TMPVPlayer;"
  re := TRegExpr.Create('([\w\s,]+?)\s*:\s*TMPVPlayer\s*[;=)]');
  try
    if re.Exec(L.Text) then
      repeat
        names := re.Match[1].Split([',']);
        for n in names do
        begin
          // the last word: "var mpv" -> mpv
          w := Trim(n);
          k := Length(w);
          while (k > 0) and (w[k] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do Dec(k);
          w := Copy(w, k+1, MaxInt);
          if IsValidIdent(w) and (Players.IndexOf(w) < 0) then
            Players.Add(w);
        end;
      until not re.ExecNext;
  finally
    re.Free;
  end;
end;

function MigratePas(const AFileName: String; var AText: String): Boolean;
var
  res, p: String;
  re, wre: TRegExpr;
  rep: TReplacer;
begin
  res := AText;
  for p in Players do
  begin
    // Player.Member, frmMain.Player.Member (not Player.Core.Member)
    re := TRegExpr.Create('\b((?:\w+\s*\.\s*)*?' + p + ')\s*\.\s*(\w+)\b');
    re.ModifierI := True;
    try
      rep := TReplacer.Create;
      try
        res := re.Replace(res, @rep.Replace);
      finally
        rep.Free;
      end;
    finally
      re.Free;
    end;

    wre := TRegExpr.Create('\bwith\s+(?:\w+\s*\.\s*)*' + p + '\s+do\b');
    wre.ModifierI := True;
    try
      if wre.Exec(res) then
        repeat
          WriteLn('  ', ExtractFileName(AFileName), ': "', wre.Match[0], '" -> check by hand (Core members)');
        until not wre.ExecNext;
    finally
      wre.Free;
    end;
  end;

  // what an older migrate27 left: "frmMain.(not MPV.Core.VideoCrop.IsEmpty)"
  re := TRegExpr.Create('\b((?:\w+\s*\.\s*)+)\(not\s+(\w[\w.]*\.Core\.VideoCrop\.IsEmpty)\)');
  try
    res := re.Replace(res, '(not $1$2)', True);
  finally
    re.Free;
  end;

  // "not Player.IsVideoCropped" -> "Player.Core.VideoCrop.IsEmpty"
  re := TRegExpr.Create('\bnot\s+\(not\s+([\w\s.]+?\.\s*Core\.VideoCrop\.IsEmpty)\)');
  re.ModifierI := True;
  try
    res := re.Replace(res, '$1', True);
  finally
    re.Free;
  end;

  // TMPVPlayerRendeFailAction (deprecated) -> TMPVPlayerRenderFailAction
  res := ReplaceText(res, 'TMPVPlayerRendeFailAction', 'TMPVPlayerRenderFailAction');

  // the core types (TMPVPlayerTrackType, ttAudio...) are in MPVPlayer.Core
  if (Pos('MPVPlayer.Core', res) = 0) then
  begin
    re := TRegExpr.Create('(\buses\b[^;]*?)\bMPVPlayer([^.\w])');
    re.ModifierI := True;
    try
      if re.Exec(res) then
        res := Copy(res, 1, re.MatchPos[0]-1) + re.Match[1] + 'MPVPlayer, MPVPlayer.Core' + re.Match[2] +
          Copy(res, re.MatchPos[0] + re.MatchLen[0], MaxInt);
    finally
      re.Free;
    end;
  end;

  Result := res <> AText;
  if Result then AText := res;
end;

var
  Files: TStringList;
  L: TStringList;
  f, dir, txt: String;
  i: Integer;
begin
  if ParamCount < 1 then
  begin
    WriteLn('Usage: migrate27 <folder of the project>');
    Halt(1);
  end;
  dir := ExpandFileName(ParamStr(1));
  // a file of the project (.lpr, .lpi, .pas...): its folder
  if FileExists(dir) and not DirectoryExists(dir) then
    dir := ExtractFileDir(dir);
  if not DirectoryExists(dir) then
  begin
    WriteLn('Folder not found: ', dir);
    Halt(1);
  end;

  Members := TStringList.Create;
  Members.CaseSensitive := False;
  for i := Low(CORE_MEMBERS) to High(CORE_MEMBERS) do Members.Add(CORE_MEMBERS[i]);
  Members.Sorted := True;
  Players := TStringList.Create;
  Players.CaseSensitive := False;
  Files := TStringList.Create;
  L := TStringList.Create;
  try
  try
    FindFiles(dir, Files);
    WriteLn('folder: ', dir, ' (', Files.Count, ' source and form files)');

    // forms first: they name the players
    for f in Files do
      if SameText(ExtractFileExt(f), '.lfm') then
      begin
        txt := LoadText(f);
        L.Text := txt;
        if MigrateLfm(L) then
        begin
          Backup(f);
          SaveText(f, JoinLines(L, txt));
          Inc(Changed);
          WriteLn('changed ', f);
        end;
      end;

    for f in Files do
      if not SameText(ExtractFileExt(f), '.lfm') then
      begin
        L.Text := LoadText(f);
        FindPlayerVars(L);
      end;

    if Players.Count > 0 then
      WriteLn('players: ', Players.CommaText)
    else
      WriteLn('no TMPVPlayer variables found in the .pas files');

    for f in Files do
      if not SameText(ExtractFileExt(f), '.lfm') then
      begin
        // every unit: "frmMain.MPV.Play" is also in units that don't name MPVPlayer
        txt := LoadText(f);
        if MigratePas(f, txt) then
        begin
          Backup(f);
          SaveText(f, txt);
          Inc(Changed);
          WriteLn('changed ', f);
        end;
      end;

    WriteLn(Changed, ' file(s) changed');
  except
    on E: Exception do
    begin
      WriteLn('Error: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
  finally
    L.Free;
    Files.Free;
    Players.Free;
    Members.Free;
  end;
end.
