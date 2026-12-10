{*
 * URUWorks MPVPlayer
 *
 * Part of MPVPlayer.Core (included in its implementation): OSD texts and subtitle style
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

procedure TMPVCore.InvalidateOverlayText;
begin
  FOverlayValid := False;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ShowOverlayText(const AText: String; const ATags: String = '{\an2}');
var
  i, StartPos, TextLen, TagPos, CurrentLineStart: Integer;
  GlobalStyle: String;
begin
  if not FInitialized then Exit;

  // it's called on every playback tick: only send the osd-overlay command
  // (synchronous, libass renders it again) when the text changes
  if FOverlayValid and (FOverlaySrc = ATags + #0 + AText) then Exit;
  FOverlaySrc   := ATags + #0 + AText;
  FOverlayValid := True;

  if AText.IsEmpty then
  begin
    FText := '';
    FTextNodeValues[2].u._string := 'none';
    FTextNodeValues[3].u._string := '';
    mpv_command_node_(FTextNode);
    Exit;
  end;

  FStringBuilder.Clear;
  FStringBuilder.EnsureCapacity(Length(AText) + 32);
  FStringBuilder.Append(ATags);
  FStringBuilder.Append('{\q2}');

  TextLen := Length(AText);
  StartPos := 1;

  while (StartPos <= TextLen) and (AText[StartPos] = '{') and
        (StartPos < TextLen) and (AText[StartPos+1] = '\') do
  begin
    TagPos := Pos('}', AText, StartPos);
    if TagPos = 0 then Break;
    StartPos := TagPos + 1;
  end;

  GlobalStyle := Copy(AText, 1, StartPos - 1);
  FStringBuilder.Append(GlobalStyle);

  CurrentLineStart := StartPos;
  i := StartPos;

  while i <= TextLen do
  begin
    if (AText[i] = #10) or (AText[i] = #13) then
    begin
      if i > CurrentLineStart then
        FStringBuilder.Append(AText, CurrentLineStart - 1, i - CurrentLineStart);

      FStringBuilder.Append('\N');
      if (AText[i] = #13) and (i < TextLen) and (AText[i+1] = #10) then
        i := i + 2
      else
        i := i + 1;

      CurrentLineStart := i;
    end
    else
      Inc(i);
  end;

  if CurrentLineStart <= TextLen then
    FStringBuilder.Append(AText, CurrentLineStart - 1, TextLen - CurrentLineStart + 1);

  FText := FStringBuilder.ToString;
  if FText.EndsWith('\N') then
    Delete(FText, Length(FText)-1, 2);

  FTextNodeValues[2].u._string := 'ass-events';
  FTextNodeValues[3].u._string := PChar(FText);
  mpv_command_node_(FTextNode);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ShowText(const AText: String; const ADuration: Integer = 1000; const ATags: String = '{\an7}');
begin
  if (AText <> FShowText) then
  begin
    FShowText := AText;
    mpv_command_(['expand-properties', 'show-text', '${osd-ass-cc/0}{\q2}' + ATags + AText.Replace(sLineBreak, '\N'), ADuration.ToString]);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTextColor(const AValue: String);
begin
  mpv_set_option_string_('osd-color='+AValue);
  FOverlayValid := False;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTextVAlign(const AValue: String);
begin
  mpv_set_option_string_('osd-align-y='+AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTextHAlign(const AValue: String);
begin
  mpv_set_option_string_('osd-align-x='+AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTextSize(const AValue: Int64);
begin
  mpv_set_property_int64('osd-font-size', AValue);
  FOverlayValid := False;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetTextFont(const AValue: String);
begin
  mpv_set_option_string_('osd-font='+AValue);
  FOverlayValid := False;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetSubtitleColor(const AValue: String);
begin
  mpv_set_option_string_('sub-color='+AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetSubtitleSize(const AValue: Int64);
begin
  mpv_set_property_int64('sub-font-size', AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetSubtitleFont(const AValue: String);
begin
  mpv_set_option_string_('sub-font='+AValue);
end;

// -----------------------------------------------------------------------------

// the node of "osd-overlay" (ShowOverlayText), built once per session
procedure TMPVCore.InitOverlayNode;
begin
  SetLength(FTextNodeKeys, 4);
  SetLength(FTextNodeValues, 4);
  FTextNodeKeys[0] := 'name';
  FTextNodeValues[0].format := MPV_FORMAT_STRING;
  FTextNodeValues[0].u._string := 'osd-overlay';
  FTextNodeKeys[1] := 'id';
  FTextNodeValues[1].format := MPV_FORMAT_INT64;
  FTextNodeValues[1].u.int64_ := 1;
  FTextNodeKeys[2] := 'format';
  FTextNodeValues[2].format := MPV_FORMAT_STRING;
  FTextNodeValues[2].u._string := NIL;
  FTextNodeKeys[3] := 'data';
  FTextNodeValues[3].format := MPV_FORMAT_STRING;
  FTextNodeValues[3].u._string := NIL;
  FTextNodeList.num := 4;
  FTextNodeList.keys := @FTextNodeKeys[0];
  FTextNodeList.values := @FTextNodeValues[0];
  FTextNode.format := MPV_FORMAT_NODE_MAP;
  FTextNode.u.list := @FTextNodeList;
end;
