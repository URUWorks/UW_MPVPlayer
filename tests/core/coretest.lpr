{*
 * URUWorks MPVPlayer - tests
 *
 * TMPVCore alone, without the LCL (a console program): options, events,
 * playback, seeks, tracks, filters, black bars and the equalizer.
 *
 *   coretest [media folder] [sections: options,playback,position,crop,tracks,equalizer]
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License").
 *}

program coretest;

// the defines of the package (ENABLE_EXT_EQUALIZER...)
{$I MPVPlayer.inc}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, Types, MPVPlayer.Core, MPVPlayer.Filters, MPVTests;

procedure TestOptions;
var
  C: TMPVCore;
  o: TStringList;
begin
  Section('StartOptions');
  C := TMPVCore.Create(NIL);
  try
    Check(C.StartOptions.Count = 0, 'StartOptions empty (defaults not stored)');
    C.AddOption('hwdec=auto-safe');
    C.RemoveOption('ytdl');
    o := C.GetEffectiveOptions;
    try
      Check((o.Values['hwdec'] = 'auto-safe') and (o.IndexOfName('ytdl') < 0) and (o.Values['keep-open'] = 'always'),
        'effective options: hwdec replaced, ytdl removed, keep-open default');
    finally
      o.Free;
    end;
    C.StartOptions.Add('osc=no');
    C.StartOptions.Add('foo=bar');
    C.CompactStartOptions;
    Check((C.StartOptions.IndexOf('osc=no') < 0) and (C.StartOptions.IndexOf('foo=bar') > -1),
      'CompactStartOptions drops only defaults');
    C.RemoveOption('foo');

    H.Reset;
    C.OnFileLoaded := @H.FileLoaded;
    C.OnTimeChanged := @H.Time;
    C.Play(Media('t.mkv'));
    Check(WaitFor(@H.Loaded, 1, 5000), 'OnFileLoaded in a console program (CheckSynchronize)');
    Pump(1500);
    Check((H.TimeEvents > 10) and (Abs(H.LastTime - C.GetMediaPosInMs) < 100),
      Format('OnTimeChanged from mpv events: %d calls, last %d ms', [H.TimeEvents, H.LastTime]));
    Check(C.mpv_get_property_string_('hwdec') = 'auto-safe', 'option applied: hwdec=' + C.mpv_get_property_string_('hwdec'));
    C.Pause;
    C.SetMediaPosInMs(7000);
    Pump(300);
    Check(H.LastTime = 7000, Format('OnTimeChanged after a paused seek: %d ms', [H.LastTime]));

    // renamed options: either name works on any mpv
    Check((MPVOtherOptionName('sub-border-color') = 'sub-outline-color') and
      (MPVOtherOptionName('sub-outline-size') = 'sub-border-size') and (MPVOtherOptionName('volume') = ''),
      'MPVOtherOptionName both ways');
    Check(C.mpv_set_option_string_('sub-outline-color=#FF0000') = 0, 'new name sub-outline-color set');
    Check(C.mpv_set_option_string_('sub-border-color=#00FF00') = 0, 'old name sub-border-color set');
    C.mpv_set_property_double('sub-outline-size', 4.5);
    Check(C.Error = 0, 'property sub-outline-size set');
    Check(Abs(C.mpv_get_property_double('sub-border-size') - 4.5) < 0.01, 'read back as sub-border-size');
    Check(Abs(C.mpv_get_property_double('sub-outline-size') - 4.5) < 0.01, 'read back as sub-outline-size');
  finally
    C.Free;
  end;
end;

procedure TestPlayback;
var
  C: TMPVCore;
  i, p0, p1, w, hh: Integer;
  vf: String;
  raw: TBytes;
begin
  Section('Playback, seeks, tracks and filters');
  H.Reset;
  C := TMPVCore.Create(NIL);
  try
    C.OnFileLoaded := @H.FileLoaded;
    C.OnPlaybackRestart := @H.Restart;
    C.OnTimeChanged := @H.Time;
    C.OnPause := @H.Pause;
    C.OnEndFile := @H.EndFile;
    // filters before start: must be applied at Initialize
    C.SetVideoFilters([vfHFlip]);
    C.Play(Media('t.mkv'));
    Check(C.Initialized, 'Initialize');
    Check(WaitFor(@H.Loaded, 1, 5000), 'OnFileLoaded via wakeup callback + queue');
    Check(WaitFor(@H.Restarts, 1, 5000), 'OnPlaybackRestart fired');
    Pump(1000);
    Check(H.TimeEvents > 5, Format('OnTimeChanged while playing (%d events, last %d ms)', [H.TimeEvents, H.LastTime]));
    Check(Abs(C.ObservedTimePos * 1000 - C.GetMediaPosInMs) < 200, Format('ObservedTimePos %.3f ~ time-pos %d ms', [C.ObservedTimePos, C.GetMediaPosInMs]));
    Check(C.ObservedDuration > 19, Format('ObservedDuration %.2f', [C.ObservedDuration]));
    Check(C.IsPlaying and not C.ObservedPause, 'IsPlaying');

    C.GetTracks;
    Check(Length(C.TrackList) = 2, Format('GetTracks: %d tracks', [Length(C.TrackList)]));
    if Length(C.TrackList) = 2 then
      Check((C.TrackList[0].Kind = ttVideo) and (C.TrackList[1].Kind = ttAudio) and C.TrackList[0].Selected and (C.TrackList[0].Codec <> ''),
        'GetTracks: kinds/selected/codec = ' + C.TrackList[0].Codec + ' / ' + C.TrackList[1].Codec);
    for i := 1 to 200 do C.GetTracks; // heaptrc: no leaked strings

    H.Pauses := 0;
    C.Pause;
    Check(C.IsPaused and C.ObservedPause, 'Pause: IsPaused and ObservedPause at once');
    Check(H.Pauses = 1, Format('OnPause once (%d)', [H.Pauses]));

    C.SetMediaPosInMs(5000);
    Check(C.GetMediaPosInMs = 5000, Format('SetMediaPosInMs paused -> %d', [C.GetMediaPosInMs]));
    H.Pauses := 0;
    C.NextFrame;
    Check(H.Pauses = 0, Format('StepFrames while paused: no OnPause (%d)', [H.Pauses]));
    p0 := C.GetCurrentFrame;
    Check(p0 = 121, Format('NextFrame -> frame %d (expected 121 at 24 fps)', [p0]));
    C.SeekInFrames(48);
    Check(C.GetMediaPosInMs = 2000, Format('SeekInFrames(48) -> %d ms (paused position updated)', [C.GetMediaPosInMs]));
    C.SeekInSecs(1.5, False);
    Check(C.GetMediaPosInMs = 3500, Format('SeekInSecs(+1.5) -> %d ms', [C.GetMediaPosInMs]));
    Pump(500);
    p1 := Round(C.mpv_get_property_double('time-pos') * 1000);
    Check(Abs(p1 - 3500) <= 42, Format('mpv time-pos after seeks %d ms', [p1]));

    // filters: the entries and the basic filters don't remove each other
    C.SetVideoFilterEntry('deint', 'bwdif');
    vf := C.mpv_get_property_string_('vf');
    Check((Pos('hflip', vf) > 0) and (Pos('bwdif', vf) > 0), 'vf with both: ' + vf);
    C.SetVideoFilters([vfVFlip]);
    vf := C.mpv_get_property_string_('vf');
    Check((Pos('vflip', vf) > 0) and (Pos('hflip', vf) = 0) and (Pos('bwdif', vf) > 0), 'SetVideoFilters keeps the entry: ' + vf);
    C.SetVideoFilterEntry('deint', '');
    C.SetAudioFilterEntry('norm', 'loudnorm');
    C.SetAudioFilters([afFlanger]);
    vf := C.mpv_get_property_string_('af');
    Check((Pos('flanger', vf) > 0) and (Pos('loudnorm', vf) > 0), 'af with both: ' + vf);

    // speed / volume
    C.SetPlaybackRate(0);
    Check(Abs(C.mpv_get_property_double('speed') - 0.01) < 0.0001, 'SetPlaybackRate(0) -> 0.01');
    C.SetPlaybackSpeed(1.0);

    Check(Pos('libmpv 2.', C.VersionString) = 1, 'VersionString ' + C.VersionString);
    Check(C.GetScreenshotRaw(w, hh, raw, smVideo) and (w = 320) and (hh = 240) and (Length(raw) = 320 * 240 * 4),
      Format('GetScreenshotRaw: %dx%d, %d bytes', [w, hh, Length(raw)]));

    // mpv quits by itself: the core must close (before: Initialized stayed True)
    C.Close(False);
    Pump(1500);
    Check(not C.Initialized, 'Close(False): core uninitialized after mpv shutdown');

    // again, after a close
    H.Reset;
    C.Play(Media('t.mkv'), 3000);
    Check(WaitFor(@H.Loaded, 1, 5000), 'Play again after Close(False)');
    Pump(300);
    Check(C.GetMediaPosInMs >= 2900, Format('start position %d ms', [C.GetMediaPosInMs]));
    vf := C.mpv_get_property_string_('vf');
    Check(Pos('vflip', vf) > 0, 'filters kept for the new session: ' + vf);
  finally
    C.Free;
  end;
end;

// GetMediaPosInMs uses the time-pos of mpv's events when it's recent, and
// asks mpv right after a seek
procedure TestPosition;
var
  C: TMPVCore;
  i, worst, p, q, n: Integer;
begin
  Section('GetMediaPosInMs from the observed time-pos');
  H.Reset;
  C := TMPVCore.Create(NIL);
  try
    C.OnFileLoaded := @H.FileLoaded;
    C.Play(Media('t.mkv'));
    WaitFor(@H.Loaded, 1, 5000);
    Pump(800);
    worst := 0;
    n := 0;
    for i := 1 to 100 do
    begin
      Pump(7);
      p := C.GetMediaPosInMs;
      q := Round(C.mpv_get_property_double('time-pos') * 1000);
      if Abs(p - q) > worst then worst := Abs(p - q);
      if C.ObservedTimePos * 1000 = p then Inc(n);
    end;
    Check(worst <= 60, Format('playing: differs from mpv''s time-pos by %d ms at most', [worst]));
    Check(n > 30, Format('playing: %d of 100 calls answered without asking mpv', [n]));
    // a seek while playing: until mpv lands, the position asked, not the
    // observed value from before the seek nor mpv's time-pos, which right
    // after the command can still be the old one (it failed on CI: 1875 ms)
    C.SeekInMs(15000);
    p := C.GetMediaPosInMs;
    Check(p = 15000, Format('right after a seek while playing: %d ms (asked 15000)', [p]));
    Pump(300);
    p := C.GetMediaPosInMs;
    Check((p >= 15000) and (p < 16000), Format('after the seek: %d ms', [p]));
  finally
    C.Free;
  end;
end;

procedure TestCrop;
var
  C: TMPVCore;
  R: TRect;
  res: TMPVPlayerCropDetect;
begin
  Section('DetectVideoCrop (letterbox 640x272 in 640x360)');
  H.Reset;
  C := TMPVCore.Create(NIL);
  try
    C.OnFileLoaded := @H.FileLoaded;
    C.Play(Media('lb.mkv'));
    WaitFor(@H.Loaded, 1, 5000);
    Pump(500);
    res := C.DetectVideoCrop(R);
    Check((res = cdOk) and (R.Top = 44) and (R.Bottom = 316) and (R.Left = 0) and (R.Right = 640),
      Format('DetectVideoCrop -> %d (%d,%d,%d,%d)', [Ord(res), R.Left, R.Top, R.Right, R.Bottom]));
    C.SetVideoCrop(R);
    Check(not C.VideoCrop.IsEmpty, 'SetVideoCrop -> VideoCrop');
  finally
    C.Free;
  end;
end;

procedure TestTracks;
var
  C: TMPVCore;
  i, n: Integer;
begin
  Section('External tracks');
  H.Reset;
  C := TMPVCore.Create(NIL);
  try
    C.OnFileLoaded := @H.FileLoaded;
    C.Play(Media('t.mkv'));
    WaitFor(@H.Loaded, 1, 5000);
    C.GetTracks;
    Check(Length(C.TrackList) = 2, Format('AutoLoadSubtitle off: t.srt next to the video not loaded (%d tracks)', [Length(C.TrackList)]));
    C.LoadTrack(ttSubtitle, Media('ext.srt'));
    Pump(500);
    C.GetTracks;
    n := 0;
    for i := 0 to High(C.TrackList) do
      if C.TrackList[i].Kind = ttSubtitle then Inc(n);
    Check(n = 1, Format('LoadTrack(ttSubtitle): %d subtitle track(s)', [n]));
    C.SetTrack(ttSubtitle, 1);
    Check(C.mpv_get_property_int64('sid') = 1, 'SetTrack(ttSubtitle, 1) -> sid ' + IntToStr(C.mpv_get_property_int64('sid')));
    C.ReloadTrack(ttSubtitle, 1);
    Check(C.Error = 0, 'ReloadTrack -> error ' + IntToStr(C.Error));
    C.RemoveTrack(ttSubtitle, 1);
    Pump(500);
    C.GetTracks;
    Check(Length(C.TrackList) = 2, Format('RemoveTrack: %d tracks', [Length(C.TrackList)]));
  finally
    C.Free;
  end;
end;

{$IFDEF ENABLE_EXT_EQUALIZER}
procedure TestEqualizer;
var
  C: TMPVCore;
  af: String;
  i: Integer;
begin
  Section('Equalizer');
  C := TMPVCore.Create(NIL);
  try
    C.EnableEqualizer(True); // before start: applied at Initialize
    C.SetEqualizerBand(0, 6);
    C.Play(Media('t.mkv'));
    Pump(1500);
    af := C.mpv_get_property_string_('af');
    Check(Pos('@mpveq:lavfi', af) > 0, 'equalizer in af at start: ' + Copy(af, 1, 60) + '...');
    Check(Pos('g=6.0', af) > 0, 'band 0 = 6 dB at start');
    Check(C.UpdateEqualizerLive(0), 'af-command on a band works (no audio reinit)');
    C.SetEqualizerBand(3, -4.5);
    af := C.mpv_get_property_string_('af');
    Check(Pos('g=-4.5', af) = 0, 'SetEqualizerBand changes the band live (af not rebuilt)');
    C.SetPreamp(-3);
    C.SetEqualizerPreset('1:2:3:4:5:6:7:8:9:10');
    Check(C.GetEqualizerPreset = '1:2:3:4:5:6:7:8:9:10', 'preset ' + C.GetEqualizerPreset);
    C.SetAudioFilters([]);
    Check(Pos('@mpveq', C.mpv_get_property_string_('af')) > 0, 'SetAudioFilters([]) keeps the equalizer');
    C.EnableEqualizer(False);
    af := C.mpv_get_property_string_('af');
    Check(Pos('@mpveq', af) = 0, 'EnableEqualizer(False) removes it: "' + af + '"');
    for i := 1 to 100 do C.ShowOverlayText('line ' + IntToStr(i) + LineEnding + 'second');
    Pump(500);
    Check(C.GetMediaPosInMs > 1500, 'still playing ' + IntToStr(C.GetMediaPosInMs));
  finally
    C.Free;
  end;
end;
{$ENDIF}

begin
  if Selected('options') then TestOptions;
  if Selected('playback') then TestPlayback;
  if Selected('position') then TestPosition;
  if Selected('crop') then TestCrop;
  if Selected('tracks') then TestTracks;
  {$IFDEF ENABLE_EXT_EQUALIZER}
  if Selected('equalizer') then TestEqualizer;
  {$ELSE}
  WriteLn('--- Equalizer: skipped (ENABLE_EXT_EQUALIZER is off in MPVPlayer.inc)');
  {$ENDIF}
  Finish;
end.
