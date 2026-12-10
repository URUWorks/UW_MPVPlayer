{*
 * URUWorks MPVPlayer
 *
 * Part of MPVPlayer.Core (included in its implementation): tracks (select, add, remove, reload, list)
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License"); you may
 * not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/2.0.html
 *
 * Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *}

// -----------------------------------------------------------------------------

const
  // mpv's names of each kind of track: its property and the prefix of its commands
  MPV_TRACK_PROPERTY: array[TMPVPlayerTrackType] of String = ('vid', 'aid', 'sid', '');
  MPV_TRACK_COMMAND: array[TMPVPlayerTrackType] of String = ('video', 'audio', 'sub', '');

// "<kind>-<command> [id]" (video-remove, sub-reload...)
procedure TMPVCore.TrackCommand(const TrackType: TMPVPlayerTrackType; const ACommand: String; const ID: Integer);
var
  s: String;
begin
  if TrackType = ttUnknown then Exit;
  s := MPV_TRACK_COMMAND[TrackType] + '-' + ACommand;
  if ID > -1 then
    mpv_command_([s, ID.ToString])
  else
    mpv_command_([s]);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer);
begin
  if TrackType <> ttUnknown then
    mpv_set_property_int64(MPV_TRACK_PROPERTY[TrackType], ID);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTrack(const Index: Integer);
begin
  if (Index < 0) or (Index > High(FTrackList)) then Exit;
  SetTrack(FTrackList[Index].Kind, FTrackList[Index].ID);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.GetTracks;
var
  i, j: Integer;
  Node: mpv_node;
  Track, Detail: Pmpv_node;
  Keys: PPChar;
  Key: String;

  function Str(const ANode: Pmpv_node): String;
  begin
    if (ANode^.format = MPV_FORMAT_STRING) and (ANode^.u._string <> NIL) then
      Result := StrPas(ANode^.u._string)
    else
      Result := '';
  end;

begin
  if not FInitialized or not Assigned(mpv_get_property) or not Assigned(FMPV_HANDLE) then Exit;

  Node := Default(mpv_node);
  FError := mpv_get_property(FMPV_HANDLE^, 'track-list', MPV_FORMAT_NODE, @Node);
  if FError <> MPV_ERROR_SUCCESS then Exit;
  try
    // the records have strings: assign Default() (FillByte over a record
    // that still had strings leaked them on every reconfig)
    SetLength(FTrackList, 0);
    if (Node.format <> MPV_FORMAT_NODE_ARRAY) or (Node.u.list = NIL) then Exit;

    SetLength(FTrackList, Node.u.list^.num);
    Track := Node.u.list^.values;
    for i := 0 to Node.u.list^.num-1 do
    begin
      FTrackList[i] := Default(TMPVPlayerTrackInfo);
      FTrackList[i].Kind := ttUnknown;
      if (Track <> NIL) and (Track^.format = MPV_FORMAT_NODE_MAP) and (Track^.u.list <> NIL) then
      begin
        Keys := Track^.u.list^.keys;
        Detail := Track^.u.list^.values;
        if (Keys <> NIL) and (Detail <> NIL) then
          for j := 0 to Track^.u.list^.num-1 do
          begin
            Key := StrPas(Keys^);
            if Key = 'id' then
            begin
              if Detail^.format = MPV_FORMAT_INT64 then
                FTrackList[i].ID := Detail^.u.int64_;
            end
            else if Key = 'type' then
            begin
              Key := Str(Detail);
              if Key = 'audio' then
                FTrackList[i].Kind := ttAudio
              else if Key = 'video' then
                FTrackList[i].Kind := ttVideo
              else if Key = 'sub' then
                FTrackList[i].Kind := ttSubtitle;
            end
            else if Key = 'title' then
              FTrackList[i].Title := Str(Detail)
            else if Key = 'lang' then
              FTrackList[i].Lang := Str(Detail)
            else if Key = 'codec' then
              FTrackList[i].Codec := Str(Detail)
            else if Key = 'decoder-desc' then
              FTrackList[i].Decoder := Str(Detail)
            else if Key = 'demux-channels' then
              FTrackList[i].Channels := Str(Detail)
            else if Key = 'selected' then
              FTrackList[i].Selected := (Detail^.format = MPV_FORMAT_FLAG) and (Detail^.u.flag <> 0);

            Inc(Keys);
            Inc(Detail);
          end;
      end;
      Inc(Track);
    end;
  finally
    mpv_free_node_contents(Node);
  end;
end;

// -----------------------------------------------------------------------------

function TMPVCore.HasVideoTrack: Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := 0 to Length(FTrackList)-1 do
    if FTrackList[i].Kind = ttVideo then
      Exit(True);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.LoadTrack(const TrackType: TMPVPlayerTrackType; const AFileName: String);
begin
  if AFileName.IsEmpty or (TrackType = ttUnknown) then Exit;
  mpv_command_([MPV_TRACK_COMMAND[TrackType] + '-add', AFileName]);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.RemoveTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer = -1);
begin
  TrackCommand(TrackType, 'remove', ID);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ReloadTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer = -1);
begin
  TrackCommand(TrackType, 'reload', ID);
end;
