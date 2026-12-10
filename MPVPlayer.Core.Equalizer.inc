{*
 * URUWorks MPVPlayer
 *
 * Part of MPVPlayer.Core (included in its implementation): 10-band equalizer (ENABLE_EXT_EQUALIZER)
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
  // label of the equalizer's graph in "af"; its bands are MPV_EQ_LABEL + band
  // (mpveq0..mpveq9)
  MPV_EQ_LABEL = 'mpveq';
  MPV_EQ_PREAMP_LABEL = 'mpveqpre';

// -----------------------------------------------------------------------------

function TMPVCore.BuildEqualizerString: String;
var
  i: Integer;
begin
  // a single lavfi graph with every band (also the flat ones), each filter
  // with its own instance name: the gains are then changed with af-command,
  // without reinitializing the audio (see UpdateEqualizerLive)
  Result := Format('lavfi=[volume@%s=volume=%.1fdB', [MPV_EQ_PREAMP_LABEL, FPreampDb], FFormatSettings);
  for i := 0 to 9 do
    Result += Format(',equalizer@%s=f=%d:width_type=o:width=2:g=%.1f',
      [MPV_EQ_LABEL + IntToStr(i), MPV_EQ_FREQUENCIES[i], FEqBands[i]], FFormatSettings);
  Result += ']';
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ApplyEqualizer;
begin
  if FEqualizerEnabled then
    SetAudioFilterEntry(MPV_EQ_LABEL, BuildEqualizerString)
  else
    SetAudioFilterEntry(MPV_EQ_LABEL, '');
end;

// -----------------------------------------------------------------------------

function TMPVCore.UpdateEqualizerLive(const ABand: Integer): Boolean;

  function Send(const ACmd, AArg, ATarget: String): Boolean;
  begin
    Result := mpv_command_(['af-command', MPV_EQ_LABEL, ACmd, AArg, ATarget]) = MPV_ERROR_SUCCESS;
  end;

var
  i: Integer;
begin
  // ABand: 0..9, -1 the preamp, -2 everything
  Result := False;
  if not FInitialized or not FEqualizerEnabled or
    (FAudioFilterEntries.IndexOfName(MPV_EQ_LABEL) < 0) then Exit;

  Result := True;
  if (ABand = -1) or (ABand = -2) then
    Result := Send('volume', Format('%.1fdB', [FPreampDb], FFormatSettings), 'volume@' + MPV_EQ_PREAMP_LABEL);

  for i := 0 to 9 do
    if Result and ((ABand = -2) or (ABand = i)) then
      Result := Send('g', Format('%.1f', [FEqBands[i]], FFormatSettings), 'equalizer@' + MPV_EQ_LABEL + IntToStr(i));

  // keep the stored chain like the one playing, for the next rebuild
  if Result then
    SetEntry(FAudioFilterEntries, MPV_EQ_LABEL, BuildEqualizerString);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetEqualizerBand(const ABand: Integer; const AdB: Double);
begin
  if (ABand < 0) or (ABand > 9) then Exit;
  FEqBands[ABand] := EnsureRange(AdB, -20, 20);
  // now it's heard at once, like with SetEqualizerPreset (without a reinit
  // of the audio when the filter is already there)
  if not UpdateEqualizerLive(ABand) then ApplyEqualizer;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetEqualizerBand(const ABand: Integer): Double;
begin
  Result := 0;
  if (ABand >= 0) and (ABand <= 9) then
    Result := FEqBands[ABand];
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetEqualizerPreset(const AValues: String);
var
  SL: TStringList;
  i: Integer;
begin
  SL := TStringList.Create;
  try
    SL.Delimiter := ':';
    SL.StrictDelimiter := True;
    SL.DelimitedText := AValues;
    for i := 0 to Min(9, SL.Count - 1) do
      FEqBands[i] := EnsureRange(StrToFloatDef(SL[i], 0, FFormatSettings), -20, 20);
  finally
    SL.Free;
  end;
  if not UpdateEqualizerLive(-2) then ApplyEqualizer;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetEqualizerPreset: String;
var
  i: Integer;
  SL: TStringList;
begin
  SL := TStringList.Create;
  try
    for i := 0 to 9 do
      SL.Add(FloatToStr(FEqBands[i], FFormatSettings));

    SL.Delimiter := ':';
    SL.StrictDelimiter := True;
    Result := SL.DelimitedText;
  finally
    SL.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ResetEqualizer;
var
  i: Integer;
begin
  for i := 0 to 9 do FEqBands[i] := 0;
  FPreampDb := 0;
  if not UpdateEqualizerLive(-2) then ApplyEqualizer;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.EnableEqualizer(const AEnable: Boolean);
begin
  FEqualizerEnabled := AEnable;
  ApplyEqualizer;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetPreamp(const AdB: Double);
begin
  FPreampDb := EnsureRange(AdB, -20, 20);
  if not UpdateEqualizerLive(-1) then ApplyEqualizer;
end;
