{*
 * URUWorks MPVPlayer
 *
 * Part of MPVPlayer.Core (included in its implementation): video and audio filter chains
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

procedure TMPVCore.SetVideoFilters(const AVideoFilters: TMPVPlayerVideoFilters);
begin
  FVideoFilters := AVideoFilters;
  RebuildVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ClearVideoFilters;
begin
  SetVideoFilters([]);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetAudioFilters(const AAudioFilters: TMPVPlayerAudioFilters);
begin
  FAudioFilters := AAudioFilters;
  RebuildAudioFilters;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ClearAudioFilters;
begin
  SetAudioFilters([]);
end;

// -----------------------------------------------------------------------------

function TMPVCore.SetEntry(const AList: TStringList; const ALabel, AFilter: String): Boolean;
var
  i: Integer;
begin
  // True when the list changed
  i := AList.IndexOfName(ALabel);
  if AFilter.IsEmpty then
  begin
    Result := i > -1;
    if Result then AList.Delete(i);
  end
  else if i > -1 then
  begin
    Result := AList.ValueFromIndex[i] <> AFilter;
    if Result then AList.ValueFromIndex[i] := AFilter;
  end
  else
  begin
    AList.Add(ALabel + '=' + AFilter);
    Result := True;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetVideoFilterEntry(const ALabel, AFilter: String);
begin
  if SetEntry(FVideoFilterEntries, ALabel, AFilter) then
    RebuildVideoFilters;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetAudioFilterEntry(const ALabel, AFilter: String);
begin
  if SetEntry(FAudioFilterEntries, ALabel, AFilter) then
    RebuildAudioFilters;
end;

// -----------------------------------------------------------------------------

// the filter chain of mpv: "a,b=params,@label:c"
procedure AppendFilter(var AChain: String; const AName: String; const AParams: String = '');
var
  f: String;
begin
  if AParams.IsEmpty then f := AName else f := AName + '=' + AParams;
  if AChain.IsEmpty then AChain := f else AChain += ',' + f;
end;

procedure AppendFilterEntries(var AChain: String; const AEntries: TStringList);
var
  i: Integer;
begin
  for i := 0 to AEntries.Count-1 do
    AppendFilter(AChain, '@' + AEntries.Names[i] + ':' + AEntries.ValueFromIndex[i]);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.RebuildVideoFilters;
var
  vf: TMPVPlayerVideoFilter;
  s: String;
begin
  // the whole chain in one go: the basic filters, then the labeled ones of
  // the component, and the crop last (mpv < 0.38)
  s := '';
  for vf in FVideoFilters do
    AppendFilter(s, TMPVPlayerVideoFiltersInfo[vf].Name, TMPVPlayerVideoFiltersInfo[vf].Params);
  AppendFilterEntries(s, FVideoFilterEntries);

  // old mpv without "video-crop": the crop is the last filter
  if FVideoCropVF and not FVideoCrop.IsEmpty then
    AppendFilter(s, Format('@crop:crop=w=%d:h=%d:x=%d:y=%d', [FVideoCrop.Width, FVideoCrop.Height,
      FVideoCrop.Left, FVideoCrop.Top]));

  if FInitialized then
    mpv_set_option_string_('vf=' + s);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.RebuildAudioFilters;
var
  af: TMPVPlayerAudioFilter;
  s: String;
begin
  s := '';
  for af in FAudioFilters do
    AppendFilter(s, TMPVPlayerAudioFiltersInfo[af].Name, TMPVPlayerAudioFiltersInfo[af].Params);
  AppendFilterEntries(s, FAudioFilterEntries);

  // every change of "af" reinitializes the audio: only one per change
  if FInitialized then
    mpv_set_option_string_('af=' + s);
end;
