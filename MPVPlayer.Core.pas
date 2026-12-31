{*
 * URUWorks MPVPlayer
 *
 * Author  : URUWorks
 * Website : uruworks.net
 *
 * The contents of this file are used with permission, subject to
 * the Mozilla Public License Version 2.0 (the "License"); you may
 * not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 * http://www.mozilla.org/MPL/2.0.html
 *
 * Software distributed under the License is distributed on an
 * "AS IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 * implied. See the License for the specific language governing
 * rights and limitations under the License.
 *
 * Copyright (C) 2021-2026 URUWorks, uruworks@gmail.com.
 *}

unit MPVPlayer.Core;

// -----------------------------------------------------------------------------
// TMPVCore: libmpv playback, events, properties, tracks, filters, OSD and
// screenshots, without any visual (LCL) unit: it can be used for other tasks
// (a tool without a window, thumbnails, audio...), in a GUI or a console
// program. TMPVPlayer (MPVPlayer.pas) is the visual control around it.
//
// The events of mpv are delivered in the main thread through TThread.Queue:
// a LCL program does it by itself; a console program must call
// CheckSynchronize in its loop.
// -----------------------------------------------------------------------------

{$I MPVPlayer.inc}

interface

uses
  Classes, SysUtils, Types, Math, libMPV.Client, MPVPlayer.Filters;

// -----------------------------------------------------------------------------

type

  TMPVPlayerTrackType = (ttVideo, ttAudio, ttSubtitle, ttUnknown);
  TMPVPlayerLogLevel = (llNo, llFatal, llError, llWarn, llInfo, llStatus, llV, llDebug, llTrace);
  TMPVPlayerScreenshotMode = (smSubtitles, smVideo, smWindow);
  // result of DetectVideoCrop: crop found, no black bars, or a frame that can't be used
  TMPVPlayerCropDetect = (cdOk, cdNoBars, cdNoImage);

  TMPVPlayerEventReceived = procedure(ASender: TObject; AEvent: Pmpv_event) of object;
  TMPVPlayerNotifyEvent = procedure(ASender: TObject; AParam: Integer) of object;
  TMPVPlayerEndFileEvent = procedure(ASender: TObject; AReason, AError: Integer) of object;
  {$IFDEF ENABLE_EXT_EVENTS}
  TMPVVideoResizeEvent = procedure(ASender: TObject; const AWidth, AHeight: Integer) of object;
  {$ENDIF}
  {$IFDEF ENABLE_EXT_STATUS}
  TMPVStatus = (
    msIdle,            // mpv: propiedad 'idle-active' = True
    msLoading,         // entre MPV_EVENT_START_FILE y MPV_EVENT_FILE_LOADED
    msPlaying,
    msPaused,          // mpv: propiedad 'pause' = True
    msPausedForCache,  // mpv: propiedad 'paused-for-cache' = True
    msEndOfFile,       // MPV_EVENT_END_FILE, reason = MPV_END_FILE_REASON_EOF
    msStopped,         // MPV_EVENT_END_FILE, reason = MPV_END_FILE_REASON_STOP
    msError,           // MPV_EVENT_END_FILE, reason = MPV_END_FILE_REASON_ERROR
    msUnloading        // no existe en mpv; guard interno de cierre
  );
  TMPVStatusChangeEvent = procedure(Sender: TObject; OldStatus, NewStatus: TMPVStatus) of object;
  {$ENDIF}
  TMPVPlayerLogEvent = procedure(ASender: TObject; APrefix, ALevel, AText: String) of object;
  TMPVPlayerGetReplyEvent = procedure(ASender: TObject; reply_userdata: Integer; error_code: mpv_error; event_property: Pmpv_event_property) of object;
  TMPVPlayerSetReplyEvent = procedure(ASender: TObject; reply_userdata: Integer; error_code: mpv_error) of object;
  TMPVPlayerCommandReplyEvent = procedure(ASender: TObject; reply_userdata: Integer; error_code: mpv_error; event_command: Pmpv_event_command) of object;

  TMPVPlayerTrackInfo = record
    Kind: TMPVPlayerTrackType;
    ID: Integer;
    Codec: String;
    Decoder: String;
    Channels: String;
    Title: String;
    Lang: String;
    Selected: Boolean;
  end;

  TMPVPlayerTrackList = array of TMPVPlayerTrackInfo;

  { TMPVWaker }

  // A thread that sleeps until a callback of libmpv (wakeup, render update)
  // signals Event, and then queues AMethod in the main thread, at most one at
  // a time. The callbacks run in mpv's own threads (not created by FPC),
  // where only RTLEventSetEvent is done: no memory allocation or other RTL
  // work there. Pass MPVWakerCallback as the callback and Event as its data.
  TMPVWaker = class(TThread)
  private
    FEvent: PRTLEvent;
    FMethod: TThreadMethod;
    FQueued: LongInt;
    procedure DoRun;
  protected
    procedure Execute; override;
  public
    constructor Create(const AMethod: TThreadMethod);
    destructor Destroy; override;
    procedure Stop; // ends the thread and drops a queued call
    property Event: PRTLEvent read FEvent;
  end;

  { TMPVCore }

  TMPVCore = class(TComponent)
  private
    FMPV_HANDLE: Pmpv_handle;
    FError: mpv_error;
    FVersion: DWord;
    FInitialized: Boolean;
    FUnInitCS: TRTLCriticalSection;
    FLibLoaded: Boolean;           // this instance holds a reference of libmpv
    FStartOptions: TStringList;    // the user's options (saved in the form)
    FDisabledDefaults: TStringList; // names of default options removed with RemoveOption
    FRuntimeOptions: TStringList;  // options of this session only (render mode...), not saved
    FLogLevel: TMPVPlayerLogLevel;
    // events: mpv's wakeup callback only signals FEventWaker, a thread that
    // sleeps until then and queues one drain of mpv's event queue in the main
    // thread (no polling, no Synchronize per event)
    FEventWaker: TMPVWaker;
    // OnTimeChanged: checked (queued) when mpv reports a new time-pos or the
    // paused position changes; no timer
    FTimeCheckQueued: Boolean;
    FLastPos: Integer;
    FInEvents: Boolean;
    FShutdownPending: Boolean;
    FRenderStuck: Boolean;
    // last values reported by mpv (observed), for the playback timer and the
    // paint path: they don't call into mpv
    FObsTimePos: Double;
    // FObsTimePos can be used instead of asking mpv: no seek since it came,
    // and it's recent (FObsTimeTick)
    FObsTimeValid: Boolean;
    FObsTimeTick: QWord;
    FSeekPending: Boolean;
    FObsDuration: Double;
    FObsPause: Boolean;
    FTrackList: TMPVPlayerTrackList;
    FAutoStart: Boolean;
    FAutoLoadSub: Boolean;
    FUseHWDec: Boolean;
    {$IFDEF ENABLE_SMPTE}
    FSMPTEMode: Boolean;
    {$ENDIF}
    FVideoFilters: TMPVPlayerVideoFilters; // the last ones set, to rebuild "vf"
    FAudioFilters: TMPVPlayerAudioFilters; // the last ones set, to rebuild "af"
    // labeled filters of the component (safe zone, deinterlace, equalizer,
    // normalization...) as "label=filter", added after the basic ones: every
    // "vf"/"af" change goes through RebuildVideoFilters/RebuildAudioFilters,
    // so one API doesn't remove the filters of another
    FVideoFilterEntries: TStringList;
    FAudioFilterEntries: TStringList;
    FVideoCrop: TRect;                     // empty = no crop
    FVideoCropVF: Boolean;                 // mpv < 0.38: no "video-crop", use vf=crop
    FStartAtPosMs: Integer;
    FPausePosMs: Integer;
    // the position asked with a seek while playing, until mpv lands
    // (MPV_EVENT_PLAYBACK_RESTART): right after the command, time-pos can
    // still be the one from before the seek (-1: none)
    FSeekTargetMs: Integer;
    FDefaultFPS: Double; // GetVideoFPS without video (audio files)
    FFileName: String;
    FMPVFileName: String;
    FYTDLPFileName: String;
    FFormatSettings: TFormatSettings;


    FShowText: String;
    FText: String;
    FOverlaySrc: String; // last ShowOverlayText input (tags + text)
    FOverlayValid: Boolean; // False: send the overlay again even if unchanged
    FTextNode: mpv_node;
    FTextNodeList: mpv_node_list;
    FTextNodeKeys: array of PChar;
    FTextNodeValues: array of mpv_node;
    FStringBuilder: TStringBuilder;

    // Eventos
    FOnEventReceived: TMPVPlayerEventReceived;
    FOnStartFile: TNotifyEvent;
    FOnEndFile: TMPVPlayerEndFileEvent;
    FOnFileLoaded: TNotifyEvent;
    FOnVideoReconfig: TNotifyEvent;
    FOnInternalVideoReconfig: TNotifyEvent; // uso interno
    FOnInternalBeforeUnInitialize: TNotifyEvent; // uso interno: free the render context first
    FOnInternalAfterUnInitialize: TNotifyEvent;  // uso interno: mpv was destroyed
    FOnInternalBeforePlay: TNotifyEvent; // uso interno: the owner starts mpv (window, render) before loadfile
    {$IFDEF ENABLE_EXT_EQUALIZER}
    FEqBands: array[0..9] of Double;
    FPreampDb: Double;
    FEqualizerEnabled: Boolean;
    {$ENDIF}
    {$IFDEF ENABLE_EXT_EVENTS}
    FOnVideoResize: TMPVVideoResizeEvent;
    {$ENDIF}
    {$IFDEF ENABLE_EXT_STATUS}
    FStatus: TMPVStatus;
    FOnStatusChange: TMPVStatusChangeEvent;
    {$ENDIF}
    FOnAudioReconfig: TNotifyEvent;
    FOnTracksChanged: TNotifyEvent;
    FOnSeek: TMPVPlayerNotifyEvent;
    FOnPlaybackRestart: TNotifyEvent;
    FOnPlay: TNotifyEvent;
    FOnStop: TNotifyEvent;
    FOnPause: TNotifyEvent;
    FOnTimeChanged: TMPVPlayerNotifyEvent;
    FOnBuffering: TMPVPlayerNotifyEvent;
    FOnLogMessage: TMPVPlayerLogEvent;
    FOnGetReplyEvent: TMPVPlayerGetReplyEvent;
    FOnSetReplyEvent: TMPVPlayerSetReplyEvent;
    FOnCommandReplyEvent: TMPVPlayerCommandReplyEvent;

    procedure ReceivedEvent(Sender: TObject; Event: Pmpv_event);
    procedure QueueTimeCheck;
    procedure DoTimeCheck;
    procedure ProcessEvents;
    procedure DestroyHandle;
    function LoadLib: Boolean;
    function SetEntry(const AList: TStringList; const ALabel, AFilter: String): Boolean;
    procedure TrackCommand(const TrackType: TMPVPlayerTrackType; const ACommand: String; const ID: Integer);
    procedure ApplyStartOptions(const AWindowID: Int64);
    procedure ObserveProperties;
    procedure ResetPlaybackState;
    procedure InitOverlayNode;
    procedure InvalidateObservedTime;
    function ObservedTimeFresh: Boolean;
    procedure DoPropertyChange(Sender: TObject; const AProp: Pmpv_event_property);
    procedure DoReconfig(Sender: TObject; const AEventID: mpv_event_id);
    procedure DoEndFile(Sender: TObject; const AEndFile: Pmpv_event_end_file);
    function GetProperty(const APropertyName: String; const AFormat: mpv_format; const AData: Pointer; const reply_userdata: Integer): Boolean;
    procedure SetProperty(const APropertyName: String; const AFormat: mpv_format; const AData: Pointer; const reply_userdata: Integer);
    function LogLevelToString: String;
    procedure SetLogLevel(const AValue: TMPVPlayerLogLevel);
    procedure SetStartOptions(const AValue: TStringList);
    procedure SetHWDec(const AValue: Boolean);


    {$IFDEF ENABLE_EXT_STATUS}
    procedure SetStatus(const ANewStatus: TMPVStatus);
    {$ENDIF}
  protected
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;

    function Initialize(AWindowID: Int64 = 0): Boolean;
    procedure UnInitialize(const CS: Boolean = True);

    function IsLibMPVAvailable: Boolean;

    // API
    function mpv_command_(args: array of String; const reply_userdata: Integer = 0): mpv_error;
    function mpv_command_node_(ANode: mpv_node; const reply_userdata: Integer = 0): mpv_error;
    procedure mpv_abort_async_command_(const reply_userdata: Integer);
    function mpv_set_option_string_(const AValue: String): Integer;
    function mpv_get_property_string_(const APropertyName: String; const reply_userdata: Integer = 0): String;
    procedure mpv_set_property_string_(const APropertyName: String; const AValue: String; const reply_userdata: Integer = 0);
    function mpv_get_property_boolean(const APropertyName: String; const reply_userdata: Integer = 0): Boolean;
    procedure mpv_set_property_boolean(const APropertyName: String; const AValue: Boolean; const reply_userdata: Integer = 0);
    function mpv_get_property_double(const APropertyName: String; const reply_userdata: Integer = 0): Double;
    procedure mpv_set_property_double(const APropertyName: String; const AValue: Double; const reply_userdata: Integer = 0);
    function mpv_get_property_int64(const APropertyName: String; const reply_userdata: Integer = 0): Int64;
    procedure mpv_set_property_int64(const APropertyName: String; const AValue: Int64; const reply_userdata: Integer = 0);
    procedure mpv_set_pause(const AValue: Boolean);

    // HELPERS
    function GetErrorString: String;
    function GetVersionString: String;
    function GetPlayerHandle: Pmpv_handle;

    // REPRODUCCION
    procedure Play(const AFileName: String; const AStartAtPositionMs: Integer = 0); overload;
    procedure Play(const AFromMs: Integer); overload;
    procedure Close(const AForce: Boolean = True);
    procedure Loop(const AStartTimeMs, BFinalTimeMs: Integer; const ALoopCount: Integer = -1);
    procedure Pause;
    procedure Resume(const AForcePlay: Boolean = False);
    procedure Stop;
    function IsMediaLoaded: Boolean;
    function IsPlaying: Boolean;
    function IsPaused: Boolean;
    function GetMediaLenInMs: Integer;
    function GetMediaPosInMs: Integer;
    procedure SetMediaPosInMs(const AValue: Integer);
    procedure SeekInMs(const MSecs: Integer; const SeekAbsolute: Boolean = True);
    procedure SeekInFrames(const AFrames: Int64; const SeekAbsolute: Boolean = True);
    procedure SeekInSecs(const ASecs: Double; const SeekAbsolute: Boolean = True);
    procedure SeekInPercent(const APercent: Double);
    procedure SeekTo(const AValue: Double; const AMethod: String); // 'exact', 'keyframes'
    function GetCurrentFrame: Int64;
    function GetMediaPosInSecs: Double;
    function GetMediaLenInSecs: Double;
    function GetMediaLenInFrames: Int64;
    procedure StepFrames(const AFrames: Integer; const AFPS: Double);
    function GetSeekFPS: Double;
    procedure NextFrame(const AStep: Integer = 1);
    procedure PreviousFrame(const AStep: Integer = 1);
    procedure SetPlaybackRate(const AValue: Byte); // percent, 1..255
    procedure SetPlaybackSpeed(const ASpeed: Double); // 1.0 = normal
    function GetAudioVolume: Byte;
    procedure SetAudioVolume(const AValue: Byte);
    function GetAudioMute: Boolean;
    procedure SetAudioMute(const AValue: Boolean);

    // TRACKS
    procedure SetTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer); overload;
    procedure SetTrack(const Index: Integer); overload;
    procedure GetTracks;
    function HasVideoTrack: Boolean;
    procedure LoadTrack(const TrackType: TMPVPlayerTrackType; const AFileName: String);
    procedure RemoveTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer = -1);
    procedure ReloadTrack(const TrackType: TMPVPlayerTrackType; const ID: Integer = -1);

    // OSD / SUBTITULOS
    procedure ShowOverlayText(const AText: String; const ATags: String = '{\an2}');
    procedure InvalidateOverlayText; // send the overlay again at the next ShowOverlayText (style changed)
    procedure ShowText(const AText: String; const ADuration: Integer = 1000; const ATags: String = '{\an7}');
    procedure SetTextColor(const AValue: String);
    procedure SetTextHAlign(const AValue: String);
    procedure SetTextVAlign(const AValue: String);
    procedure SetTextSize(const AValue: Int64);
    procedure SetTextFont(const AValue: String);
    procedure SetSubtitleColor(const AValue: String);
    procedure SetSubtitleSize(const AValue: Int64);
    procedure SetSubtitleFont(const AValue: String);

    function GetVideoWidth: Integer;
    function GetVideoHeight: Integer;
    function GetVideoTotalFrames: Integer;
    function GetVideoFPS: Double;

    // the image as 32-bit pixels, B G R 0 (the byte order of a 32-bit LCL
    // bitmap on little endian), rows of AWidth*4 bytes without padding.
    // TBitmap/clipboard: GetScreenshotToBitmap, ScreenshotToClipboard (unit MPVPlayer)
    function GetScreenshotRaw(out AWidth, AHeight: Integer; out AData: TBytes; const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo): Boolean;
    procedure ScreenshotToFile(const AFileName: String; const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo);

    function DetectVideoCrop(out ARect: TRect; const AThreshold: Byte = 32): TMPVPlayerCropDetect;
    procedure SetVideoCrop(const ARect: TRect);
    procedure ApplyVideoCrop;
    property VideoCrop: TRect read FVideoCrop write SetVideoCrop;
    // the frame rate of GetVideoFPS (frame steps...) when the media has none,
    // e.g. an audio file: the app sets the one of its project (23.976 before)
    property DefaultFPS: Double read FDefaultFPS write FDefaultFPS;

    procedure AddOption(const AValue: String);    // 'name=value' or 'name'
    procedure RemoveOption(const AValue: String); // also a default option
    procedure CompactStartOptions; // drops from StartOptions the ones equal to a default
    function GetEffectiveOptions: TStringList;    // defaults + StartOptions, the caller frees it

    procedure SetVideoFilters(const AVideoFilters: TMPVPlayerVideoFilters);
    procedure ClearVideoFilters;
    procedure SetAudioFilters(const AAudioFilters: TMPVPlayerAudioFilters);
    procedure ClearAudioFilters;
    // a labeled filter kept with the basic ones ("" removes it), e.g.
    // SetVideoFilterEntry('deint', 'bwdif'). ALabel without the "@".
    procedure SetVideoFilterEntry(const ALabel, AFilter: String);
    procedure SetAudioFilterEntry(const ALabel, AFilter: String);
    procedure RebuildVideoFilters;
    procedure RebuildAudioFilters;

    procedure TogglePause; // same as Pause: pauses when playing, plays when paused

    property mpv_handle: Pmpv_handle read FMPV_HANDLE;
    // options for the next Initialize only, in addition to StartOptions
    // (TMPVPlayer puts the ones of its render mode here); not saved in the form
    property RuntimeOptions: TStringList read FRuntimeOptions;
    property Error: mpv_error read FError;
    property ErrorString: String read GetErrorString;
    property Version: DWord read FVersion;
    property VersionString: String read GetVersionString;
    property Initialized: Boolean read FInitialized;
    // set by the owner (TMPVPlayer) when its render thread didn't end: the
    // render context was not freed, see DestroyHandle
    property RenderStuck: Boolean read FRenderStuck write FRenderStuck;
    property OnInternalVideoReconfig: TNotifyEvent read FOnInternalVideoReconfig write FOnInternalVideoReconfig;
    property OnInternalBeforeUnInitialize: TNotifyEvent read FOnInternalBeforeUnInitialize write FOnInternalBeforeUnInitialize;
    property OnInternalAfterUnInitialize: TNotifyEvent read FOnInternalAfterUnInitialize write FOnInternalAfterUnInitialize;
    property OnInternalBeforePlay: TNotifyEvent read FOnInternalBeforePlay write FOnInternalBeforePlay;
    // last values reported by mpv (no call into mpv). GetMediaPosInMs uses
    // ObservedTimePos when it's current (paused, or less than 20 ms old and
    // no seek since), and asks mpv otherwise
    property ObservedTimePos: Double read FObsTimePos;
    property ObservedDuration: Double read FObsDuration;
    property ObservedPause: Boolean read FObsPause;
    {$IFDEF ENABLE_EXT_EQUALIZER}
    function BuildEqualizerString: String;
    function UpdateEqualizerLive(const ABand: Integer): Boolean;
    procedure ApplyEqualizer;
    procedure SetEqualizerBand(const ABand: Integer; const AdB: Double);
    function GetEqualizerBand(const ABand: Integer): Double;
    procedure SetEqualizerPreset(const AValues: String); // "0:0:0:0:0:0:0:0:0:0"
    function GetEqualizerPreset: String;
    procedure ResetEqualizer;
    procedure EnableEqualizer(const AEnable: Boolean);
    procedure SetPreamp(const AdB: Double);
    property EqualizerEnabled: Boolean read FEqualizerEnabled;
    {$ENDIF}
    property TrackList: TMPVPlayerTrackList read FTrackList;
    property FileName: String read FFileName;
    property FormatSettings: TFormatSettings read FFormatSettings;
    {$IFDEF ENABLE_EXT_EVENTS}
    property OnVideoResize: TMPVVideoResizeEvent read FOnVideoResize write FOnVideoResize;
    {$ENDIF}
    {$IFDEF ENABLE_EXT_STATUS}
    property Status: TMPVStatus read FStatus;
    property OnStatusChange: TMPVStatusChangeEvent read FOnStatusChange write FOnStatusChange;
    {$ENDIF}
  published
    property AutoStartPlayback: Boolean read FAutoStart write FAutoStart;
    property AutoLoadSubtitle: Boolean read FAutoLoadSub write FAutoLoadSub;
    property UseHWDec: Boolean read FUseHWDec write SetHWDec;
    property LogLevel: TMPVPlayerLogLevel read FLogLevel write SetLogLevel;
    // the options added by the user, over the default ones (see
    // MPV_DEFAULT_OPTIONS). Only these are saved in the form: before, every
    // default option was saved too, so a form kept the defaults of the
    // version it was saved with.
    // (FPC only saves a TStrings property that has a setter: without it,
    // StartOptions was never saved in the form)
    property StartOptions: TStringList read FStartOptions write SetStartOptions;
    property MPVFileName: String read FMPVFileName write FMPVFileName;
    property YTDLPFileName: String read FYTDLPFileName write FYTDLPFileName;
    {$IFDEF ENABLE_SMPTE}
    property SMPTEMode: Boolean read FSMPTEMode write FSMPTEMode;
    {$ENDIF}

    property OnEventReceived: TMPVPlayerEventReceived read FOnEventReceived write FOnEventReceived;
    property OnStartFile: TNotifyEvent read FOnStartFile write FOnStartFile;
    property OnEndFile: TMPVPlayerEndFileEvent read FOnEndFile write FOnEndFile;
    property OnFileLoaded: TNotifyEvent read FOnFileLoaded write FOnFileLoaded;
    property OnVideoReconfig: TNotifyEvent read FOnVideoReconfig write FOnVideoReconfig;
    property OnAudioReconfig: TNotifyEvent read FOnAudioReconfig write FOnAudioReconfig;
    property OnTracksChanged: TNotifyEvent read FOnTracksChanged write FOnTracksChanged;
    property OnSeek: TMPVPlayerNotifyEvent read FOnSeek write FOnSeek;
    property OnPlaybackRestart: TNotifyEvent read FOnPlaybackRestart write FOnPlaybackRestart;
    property OnPlay: TNotifyEvent read FOnPlay write FOnPlay;
    property OnStop: TNotifyEvent read FOnStop write FOnStop;
    property OnPause: TNotifyEvent read FOnPause write FOnPause;
    property OnTimeChanged: TMPVPlayerNotifyEvent read FOnTimeChanged write FOnTimeChanged;
    property OnBuffering: TMPVPlayerNotifyEvent read FOnBuffering write FOnBuffering;
    property OnLogMessage: TMPVPlayerLogEvent read FOnLogMessage write FOnLogMessage;
    property OnGetReplyEvent: TMPVPlayerGetReplyEvent read FOnGetReplyEvent write FOnGetReplyEvent;
    property OnSetReplyEvent: TMPVPlayerSetReplyEvent read FOnSetReplyEvent write FOnSetReplyEvent;
    property OnCommandReplyEvent: TMPVPlayerCommandReplyEvent read FOnCommandReplyEvent write FOnCommandReplyEvent;
  end;

procedure MPVWakerCallback(d: Pointer); cdecl;
function MSToTimeStamp(const Time: Integer): String; // 'hh:mm:ss.zzz'
// the other name of an option that mpv renamed (the new one for an old name
// and the other way round), '' if it wasn't renamed. The core retries with it
// when mpv doesn't know a name, so both work with any mpv version
function MPVOtherOptionName(const AName: String): String;

// libmpv (FFmpeg, the renderers) expects the floating point exceptions masked,
// as in C; FPC unmasks some, and then an operation that only gives a NaN in C
// raises EInvalidOp ("Invalid floating point operation") in whatever thread
// it happens. Threads inherit the mask of the thread that creates them, so it
// is masked around mpv_create/mpv_initialize and around the render calls of
// the GUI thread, and for good in the threads of the component.
// MPVMaskFPU masks them and returns the previous mask, for MPVRestoreFPU
function MPVMaskFPU: TFPUExceptionMask;
procedure MPVRestoreFPU(const AMask: TFPUExceptionMask);

// -----------------------------------------------------------------------------

const
  // the 10 bands of the equalizer, in Hz
  MPV_EQ_FREQUENCIES: array[0..9] of Integer =
    (31, 62, 125, 250, 500, 1000, 2000, 4000, 8000, 16000);

implementation

// -----------------------------------------------------------------------------

const
  // the options every player starts with; StartOptions (the user's) can
  // replace them, and RemoveOption remove them
  MPV_DEFAULT_OPTIONS: array[0..13] of String = (
    'hwdec=no',
    'vd-lavc-dr=no',
    'osc=no',
    'keep-open=always',
    'hr-seek=yes',
    'hr-seek-framedrop=no',
    'osd-scale-by-window=yes',
    'osd-align-y=bottom',
    'osd-align-x=center',
    'sub-scale-with-window=yes',
    'sub-use-margins=no',
    'sub-ass-override=force',
    'sub-align-y=bottom',
    'ytdl=yes'
  );

  // options mpv renamed (old, new); the old names still work as aliases
  // for a while, then they are removed
  MPV_RENAMED_OPTIONS: array[0..10, 0..1] of String = (
    ('sub-border-color',          'sub-outline-color'),        // 0.39
    ('sub-border-size',           'sub-outline-size'),         // 0.39
    ('osd-border-color',          'osd-outline-color'),        // 0.39
    ('osd-border-size',           'osd-outline-size'),         // 0.39
    ('osd-bar-border-size',       'osd-bar-outline-size'),     // 0.39
    ('vd-lavc-software-fallback', 'hwdec-software-fallback'),  // 0.40
    ('sub-ass-line-spacing',      'sub-line-spacing'),         // 0.40
    ('sub-ass-shaper',            'sub-shaper'),               // 0.40
    ('sub-ass-hinting',           'sub-hinting'),              // 0.40
    ('load-osd-console',          'load-console'),             // 0.40
    ('sub-text-ass',              'sub-text/ass')              // 0.39, a property
  );

// -----------------------------------------------------------------------------

function MPVOtherOptionName(const AName: String): String;
var
  i: Integer;
begin
  for i := Low(MPV_RENAMED_OPTIONS) to High(MPV_RENAMED_OPTIONS) do
    if MPV_RENAMED_OPTIONS[i, 0] = AName then
      Exit(MPV_RENAMED_OPTIONS[i, 1])
    else if MPV_RENAMED_OPTIONS[i, 1] = AName then
      Exit(MPV_RENAMED_OPTIONS[i, 0]);
  Result := '';
end;

// -----------------------------------------------------------------------------

function OptionName(const AOption: String): String;
var
  i: Integer;
begin
  i := Pos('=', AOption);
  if i > 0 then
    Result := Copy(AOption, 1, i-1)
  else
    Result := AOption;
end;

// -----------------------------------------------------------------------------

function IsDefaultOption(const AName: String): Boolean;
var
  i: Integer;
begin
  for i := Low(MPV_DEFAULT_OPTIONS) to High(MPV_DEFAULT_OPTIONS) do
    if SameText(OptionName(MPV_DEFAULT_OPTIONS[i]), AName) then Exit(True);
  Result := False;
end;

// -----------------------------------------------------------------------------

function MPVMaskFPU: TFPUExceptionMask;
begin
  Result := GetExceptionMask;
  SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
end;

procedure MPVRestoreFPU(const AMask: TFPUExceptionMask);
begin
  // what happened while masked must not raise later
  ClearExceptions(False);
  SetExceptionMask(AMask);
end;

// -----------------------------------------------------------------------------

function MSToTimeStamp(const Time: Integer): String; // 'hh:mm:ss.zzz'
var
  Hour, Min, Secs, MSecs,
  h, m, x: Integer;
begin
  Hour := Trunc(Time / 3600000);
  h := Time - (Hour * 3600000);
  Min := Trunc(h / 60000);
  m := Min * 60000;
  x := h - m;
  Secs := Trunc(x / 1000);
  MSecs := Trunc(x - (Secs*1000));

  Result := Format('%.2d:%.2d:%.2d.%.3d', [Hour, Min, Secs, MSecs]);
end;

// -----------------------------------------------------------------------------

{$IFDEF WINDOWS}
// user32 (declared here: the Windows unit would hide Rect, TRect... of Types)
const
  QS_SENDMESSAGE    = $0040;
  PM_NOREMOVE       = $0000;
  PM_QS_SENDMESSAGE = QS_SENDMESSAGE shl 16;
  WAIT_OBJECT_0     = 0;
  WAIT_OBJECT_1     = 1; // WAIT_OBJECT_0 + nCount: a message arrived
  INFINITE_WAIT     = $FFFFFFFF;

type
  TWinMsg = record
    hwnd: PtrUInt;
    message: LongWord;
    wParam: PtrUInt;
    lParam: PtrInt;
    time: LongWord;
    pt: TPoint;
    lPrivate: LongWord;
  end;

function MsgWaitForMultipleObjects(nCount: LongWord; pHandles: Pointer;
  fWaitAll: LongBool; dwMilliseconds, dwWakeMask: LongWord): LongWord; stdcall;
  external 'user32.dll' name 'MsgWaitForMultipleObjects';
function PeekMessageW(var lpMsg: TWinMsg; hWnd: PtrUInt; wMsgFilterMin,
  wMsgFilterMax, wRemoveMsg: LongWord): LongBool; stdcall;
  external 'user32.dll' name 'PeekMessageW';

type

  { TMPVDestroyThread }

  // mpv_terminate_destroy outside the GUI thread (see TerminateDestroy)
  TMPVDestroyThread = class(TThread)
  private
    FHandle: Pmpv_handle;
  protected
    procedure Execute; override;
  public
    constructor Create(const AHandle: Pmpv_handle);
  end;

constructor TMPVDestroyThread.Create(const AHandle: Pmpv_handle);
begin
  FHandle := AHandle;
  FreeOnTerminate := False;
  inherited Create(False);
end;

procedure TMPVDestroyThread.Execute;
var
  fpu: TFPUExceptionMask;
begin
  // mpv's code runs in this thread: with the exceptions masked (MPVMaskFPU)
  fpu := MPVMaskFPU;
  try
    mpv_terminate_destroy(FHandle^);
  finally
    MPVRestoreFPU(fpu);
  end;
end;
{$ENDIF}

// -----------------------------------------------------------------------------

// Windows, embedding: mpv draws in a child window of ours (wid) that its own
// thread creates and destroys. While a window of another thread is a child of
// ours, Windows ties both threads: destroying it (the end of the file, when
// mpv ends) sends messages to our window and waits for the GUI thread to
// answer them (focus, activation...). mpv_terminate_destroy waits for that
// window to be destroyed, so called from the GUI thread both waited for each
// other and the app hung. It happened mostly when a file was opened again
// while mpv was still opening it (its window had just been created).
// Here mpv is destroyed in another thread and the GUI thread waits answering
// only the messages sent by other threads (no input, timers or posted
// messages: no LCL code runs in between, except the window procedures of
// those messages).
procedure TerminateDestroy(const AHandle: Pmpv_handle);
{$IFDEF WINDOWS}
var
  T: TMPVDestroyThread;
  H: THandle;
  Msg: TWinMsg;
begin
  T := TMPVDestroyThread.Create(AHandle);
  try
    H := T.Handle;
    // the ones already waiting, then each new one until the thread ends
    PeekMessageW(Msg, 0, 0, 0, PM_NOREMOVE or PM_QS_SENDMESSAGE);
    // only while new sent messages arrive: the thread ended (WAIT_OBJECT_0)
    // or the wait failed (WAIT_FAILED, it would loop forever): WaitFor
    while MsgWaitForMultipleObjects(1, @H, False, INFINITE_WAIT, QS_SENDMESSAGE) = WAIT_OBJECT_1 do
      // dispatches the sent messages, removes nothing from the queue
      PeekMessageW(Msg, 0, 0, 0, PM_NOREMOVE or PM_QS_SENDMESSAGE);
    T.WaitFor;
  finally
    T.Free;
  end;
end;
{$ELSE}
begin
  mpv_terminate_destroy(AHandle^);
end;
{$ENDIF}

// -----------------------------------------------------------------------------

{ TMPVWaker }

// -----------------------------------------------------------------------------

// From mpv's own threads (not created by FPC): only signal an event, no
// allocation or other RTL work there.
procedure MPVWakerCallback(d: Pointer); cdecl;
begin
  if d <> NIL then
    RTLEventSetEvent(PRTLEvent(d));
end;

// -----------------------------------------------------------------------------

constructor TMPVWaker.Create(const AMethod: TThreadMethod);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FMethod := AMethod;
  FQueued := 0;
  FEvent := RTLEventCreate;
  Start;
end;

// -----------------------------------------------------------------------------

destructor TMPVWaker.Destroy;
var
  E: PRTLEvent;
begin
  if not Finished then Stop;
  E := FEvent;
  // inherited Destroy also removes the calls this thread queued
  inherited Destroy;
  RTLEventDestroy(E);
end;

// -----------------------------------------------------------------------------

procedure TMPVWaker.Execute;
begin
  while not Terminated do
  begin
    RTLEventWaitFor(FEvent);
    if Terminated then Break;
    // one call at a time: the method reads everything that is pending
    if InterLockedExchange(FQueued, 1) = 0 then
      Queue(@DoRun);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVWaker.DoRun;
begin
  // main thread
  InterLockedExchange(FQueued, 0);
  if Assigned(FMethod) then FMethod();
end;

// -----------------------------------------------------------------------------

procedure TMPVWaker.Stop;
begin
  // it never waits on the main thread, so this ends at once
  Terminate;
  RTLEventSetEvent(FEvent);
  WaitFor;
  RemoveQueuedEvents(Self);
end;

// -----------------------------------------------------------------------------

{ TMPVCore }

// -----------------------------------------------------------------------------

constructor TMPVCore.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);

  FMPV_HANDLE := NIL;
  FVersion := 0;
  FError := 0;
  FInitialized := False;
  FLibLoaded := False;
  InitCriticalSection(FUnInitCS);
  FEventWaker := NIL;
  FTimeCheckQueued := False;
  FLastPos := -1;
  FInEvents := False;
  FShutdownPending := False;
  FRenderStuck := False;
  FObsTimePos := 0;
  FObsDuration := 0;
  FObsPause := False;
  FLogLevel := llStatus;
  FAutoStart := True;
  FAutoLoadSub := False;
  FUseHWDec := False;
  {$IFDEF ENABLE_SMPTE}
  FSMPTEMode := False;
  {$ENDIF}
  FPausePosMs := -1;
  FSeekTargetMs := -1;
  FFileName := '';
  FMPVFileName := '';
  FVideoFilters := [];
  FAudioFilters := [];
  FVideoFilterEntries := TStringList.Create;
  FAudioFilterEntries := TStringList.Create;
  FVideoCrop := Rect(0, 0, 0, 0);
  FVideoCropVF := False;
  FYTDLPFileName := '';
  FStartOptions := TStringList.Create;
  FRuntimeOptions := TStringList.Create;
  SetLength(FTrackList, 0);


  FFormatSettings := DefaultFormatSettings;
  with FFormatSettings do
  begin
    DecimalSeparator := '.';
    ThousandSeparator := DecimalSeparator;
  end;

  FStringBuilder := TStringBuilder.Create;

  FStartOptions.Sorted := True;
  FStartOptions.Duplicates := dupIgnore;
  FDisabledDefaults := TStringList.Create;
  FDisabledDefaults.Sorted := True;
  FDisabledDefaults.Duplicates := dupIgnore;

  // libmpv is loaded when it's first needed (Initialize, IsLibMPVAvailable,
  // GetVersionString): MPVFileName is only known after the form is loaded,
  // and the IDE doesn't load libmpv for a component in the designer.
end;

// -----------------------------------------------------------------------------

destructor TMPVCore.Destroy;
begin
  UnInitialize;
  DoneCriticalSection(FUnInitCS);

  TThread.RemoveQueuedEvents(NIL, @DoTimeCheck);

  FStringBuilder.Free;
  FStartOptions.Free;
  FDisabledDefaults.Free;
  FRuntimeOptions.Free;
  FVideoFilterEntries.Free;
  FAudioFilterEntries.Free;

  if FLibLoaded then
  begin
    FLibLoaded := False;
    Free_libMPV;
  end;
  inherited Destroy;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Loaded;
begin
  inherited Loaded;
  CompactStartOptions;
end;

// -----------------------------------------------------------------------------

function TMPVCore.LoadLib: Boolean;
begin
  if FLibLoaded then Exit(True);
  if csDesigning in ComponentState then Exit(False);

  // Load_libMPV keeps its reference count right also when it fails, so
  // Free_libMPV is only called for a successful load
  FError := Load_libMPV(FMPVFileName);
  FLibLoaded := (FError = MPV_ERROR_SUCCESS);
  if FLibLoaded and Assigned(mpv_client_api_version) then
    FVersion := mpv_client_api_version();

  Result := FLibLoaded;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.DestroyHandle;
var
  QuitArgs: array[0..1] of PChar;
  H: Pmpv_handle;
begin
  // the handle of a failed Initialize, or of a session that is closing
  if not Assigned(FMPV_HANDLE) then Exit;

  if Assigned(mpv_set_wakeup_callback) then
    mpv_set_wakeup_callback(FMPV_HANDLE^, NIL, NIL);
  // after mpv_set_wakeup_callback returns mpv doesn't call it anymore; then
  // stop the waker and drop a drain still queued
  FreeAndNil(FEventWaker);
  TThread.RemoveQueuedEvents(NIL, @ProcessEvents);
  TThread.RemoveQueuedEvents(NIL, @DoTimeCheck);
  FTimeCheckQueued := False;

  if Assigned(mpv_unobserve_property) then
    mpv_unobserve_property(FMPV_HANDLE^, 0);

  // nobody uses it from here: on Windows the GUI thread answers messages
  // while mpv is destroyed (see TerminateDestroy), and their handlers may call
  // the core (mpv_set_option_string_ checks only the handle) or even start a
  // new session (Initialize), whose handle must not be cleared afterwards
  H := FMPV_HANDLE;
  FMPV_HANDLE := NIL;

  if FRenderStuck then
  begin
    // the render thread didn't end and its render context was not freed:
    // mpv_terminate_destroy waits for the video output, which waits for that
    // context, and never returned (the app hung). mpv is told to quit (the
    // playback and the audio stop) without waiting, and the handle is left
    // behind, as the render thread is. The next file starts a new mpv.
    FRenderStuck := False;
    QuitArgs[0] := 'quit';
    QuitArgs[1] := NIL;
    if Assigned(mpv_command_async) then
      mpv_command_async(H^, 0, PPChar(@QuitArgs[0]));
  end
  else if Assigned(mpv_terminate_destroy) then
    TerminateDestroy(H);
end;

// -----------------------------------------------------------------------------

function TMPVCore.Initialize(AWindowID: Int64 = 0): Boolean;
var
  fpu: TFPUExceptionMask;
begin
  // the threads of mpv start here: with the exceptions masked (MPVMaskFPU)
  fpu := MPVMaskFPU;
  EnterCriticalSection(FUnInitCS);
  try
    if FInitialized then Exit(True);

    Result := False;

    if not LoadLib then Exit;

    FMPV_HANDLE := mpv_create();
    if not Assigned(FMPV_HANDLE) then
    begin
      FError := MPV_ERROR_UNSUPPORTED;
      Exit;
    end;

    if Assigned(mpv_client_api_version) and (FVersion = 0) then
      FVersion := mpv_client_api_version();

    ApplyStartOptions(AWindowID);

    if not FYTDLPFileName.IsEmpty then
      mpv_set_option_string(FMPV_HANDLE^, PChar('script-opts'), PChar('ytdl_hook-ytdl_path=' + FYTDLPFileName));

    if AWindowID <> 0 then
    begin
      FError := mpv_set_option(FMPV_HANDLE^, 'wid', MPV_FORMAT_INT64, @AWindowID);
      if FError <> MPV_ERROR_SUCCESS then
      begin
        // UnInitialize does nothing while FInitialized is False: destroy the
        // handle here, or it was lost
        DestroyHandle;
        Exit;
      end;
    end;

    ObserveProperties;

    FError := mpv_initialize(FMPV_HANDLE^);
    if FError <> MPV_ERROR_SUCCESS then
    begin
      DestroyHandle;
      Exit;
    end;

    mpv_request_log_messages(FMPV_HANDLE^, PChar(LogLevelToString));

    InitOverlayNode;
    ResetPlaybackState;
    FObsPause := not FAutoStart;
    FInitialized := True;
    Result := True;

    // the events of mpv are read in the GUI thread, when mpv says there are
    // some (the ones already queued are read right after this)
    FEventWaker := TMPVWaker.Create(@ProcessEvents);
    mpv_set_wakeup_callback(FMPV_HANDLE^, @MPVWakerCallback, FEventWaker.Event);
    // the events mpv already has
    TThread.ForceQueue(NIL, @ProcessEvents);

    // the filters set before the player started (vf/af were not there yet)
    if (FVideoFilters <> []) or (FVideoFilterEntries.Count > 0) then
      RebuildVideoFilters;
    if (FAudioFilters <> []) or (FAudioFilterEntries.Count > 0) then
      RebuildAudioFilters;
  finally
    LeaveCriticalSection(FUnInitCS);
    MPVRestoreFPU(fpu);
  end;
end;

// -----------------------------------------------------------------------------

// the options given to mpv before mpv_initialize: the defaults and the
// user's (GetEffectiveOptions), then the ones of this session
procedure TMPVCore.ApplyStartOptions(const AWindowID: Int64);
var
  sl: TStringList;
  i: Integer;
begin
  sl := GetEffectiveOptions;
  try
    if not FAutoStart then sl.Add('pause');
    // AutoLoadSubtitle off: mpv doesn't load the subtitle files next to the
    // video (sub-auto), nor selects a subtitle track (sub)
    if not FAutoLoadSub then
    begin
      sl.Values['sub-auto'] := 'no';
      sl.Add('sub=no');
    end;

    // the ones of this session (render mode, aspect...) win over the saved ones
    for i := 0 to FRuntimeOptions.Count-1 do
      if Pos('=', FRuntimeOptions[i]) > 0 then
        sl.Values[FRuntimeOptions.Names[i]] := FRuntimeOptions.ValueFromIndex[i]
      else
        sl.Add(FRuntimeOptions[i]);

    if AWindowID = 0 then
    begin
      sl.Values['vo'] := 'null'; // No video
      sl.Values['ao'] := 'null'; // No audio
    end;

    for i := 0 to sl.Count-1 do
      mpv_set_option_string_(sl[i]);
  finally
    sl.Free;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ObserveProperties;
begin
  // the timer and the paint path use these values, they don't ask mpv
  mpv_observe_property(FMPV_HANDLE^, 0, 'time-pos', MPV_FORMAT_DOUBLE);
  mpv_observe_property(FMPV_HANDLE^, 0, 'duration', MPV_FORMAT_DOUBLE);
  mpv_observe_property(FMPV_HANDLE^, 0, 'pause', MPV_FORMAT_FLAG);
  mpv_observe_property(FMPV_HANDLE^, 0, 'eof-reached', MPV_FORMAT_FLAG);
  mpv_observe_property(FMPV_HANDLE^, 0, 'cache-buffering-state', MPV_FORMAT_INT64);
  {$IFDEF ENABLE_EXT_STATUS}
  mpv_observe_property(FMPV_HANDLE^, 0, 'paused-for-cache', MPV_FORMAT_FLAG);
  mpv_observe_property(FMPV_HANDLE^, 0, 'idle-active', MPV_FORMAT_FLAG);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

// the state of a session: the same when mpv starts and when it ends
procedure TMPVCore.ResetPlaybackState;
begin
  FShowText := '';
  FText := '';
  FOverlayValid := False;
  FLastPos := -1;
  FPausePosMs := -1;
  FSeekTargetMs := -1;
  FObsTimePos := 0;
  FObsTimeValid := False;
  FSeekPending := False;
  FObsDuration := 0;
  FObsPause := False;
  FShutdownPending := False;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.UnInitialize(const CS: Boolean = True);
begin
  if CS then EnterCriticalSection(FUnInitCS);
  try
    if not FInitialized then Exit;
    {$IFDEF ENABLE_EXT_STATUS}
    // not while the owner (a form) is being destroyed: its handlers may use
    // controls already freed
    if not (csDestroying in ComponentState) then
      SetStatus(msUnloading);
    {$ENDIF}
    FInitialized := False;

    // a render context must be freed before mpv_terminate_destroy (also when
    // mpv quits by itself: "quit", Close(False))
    if Assigned(FOnInternalBeforeUnInitialize) then
      FOnInternalBeforeUnInitialize(Self);

    DestroyHandle;

    if Assigned(FOnInternalAfterUnInitialize) then
      FOnInternalAfterUnInitialize(Self);

    SetLength(FTextNodeKeys, 0);
    SetLength(FTextNodeValues, 0);
    SetLength(FTrackList, 0);
    FFileName := '';
    ResetPlaybackState;
  finally
    if CS then LeaveCriticalSection(FUnInitCS);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.QueueTimeCheck;
begin
  // main thread: one check pending at most, run after the current call (the
  // app's handler never runs inside a seek or inside the event loop)
  if FTimeCheckQueued or not Assigned(FOnTimeChanged) then Exit;
  FTimeCheckQueued := True;
  TThread.ForceQueue(NIL, @DoTimeCheck);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.DoTimeCheck;
var
  Pos: Integer;
  t: Double;
begin
  FTimeCheckQueued := False;
  // the values mpv reported (observed) or the paused position: no call
  // into mpv here
  if not FInitialized or (FObsDuration <= 0) or not Assigned(FOnTimeChanged) then Exit;

  if FPausePosMs > -1 then
    Pos := FPausePosMs
  else
  begin
    t := FObsTimePos * 1000.0;
    {$IFDEF ENABLE_SMPTE}
    if FSMPTEMode then
      t := t / 1.001;
    {$ENDIF}
    Pos := Round(t);
  end;

  if FLastPos <> Pos then
  begin
    FLastPos := Pos;
    FOnTimeChanged(Self, Pos);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ProcessEvents;
var
  Event: Pmpv_event;
begin
  // GUI thread
  if FInEvents then Exit; // a handler that processes messages: the outer loop goes on

  FInEvents := True;
  try
    // a handler may close the player (UnInitialize): check every time
    while FInitialized and Assigned(FMPV_HANDLE) do
    begin
      Event := mpv_wait_event(FMPV_HANDLE^, 0);
      if (Event = NIL) or (Event^.event_id = MPV_EVENT_NONE) then Break;

      if Event^.event_id = MPV_EVENT_SHUTDOWN then
      begin
        // mpv quit (Close(False), a "quit" command...): the handle can't be
        // used anymore, free it after this loop
        FShutdownPending := True;
        Break;
      end;

      ReceivedEvent(Self, Event);
    end;
  finally
    FInEvents := False;
  end;

  if FShutdownPending and FInitialized then
    UnInitialize;
end;

// -----------------------------------------------------------------------------

{$IFDEF ENABLE_EXT_STATUS}
procedure TMPVCore.SetStatus(const ANewStatus: TMPVStatus);
var
  OldStatus: TMPVStatus;
begin
  if FStatus = ANewStatus then Exit;
  OldStatus := FStatus;
  FStatus := ANewStatus;
  if Assigned(FOnStatusChange) then
    FOnStatusChange(Self, OldStatus, ANewStatus);
end;

// -----------------------------------------------------------------------------
{$ENDIF}

function TMPVCore.IsLibMPVAvailable: Boolean;
begin
  FError := IsLibMPV_Installed(FMPVFileName);
  Result := (FError = MPV_ERROR_SUCCESS);
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_command_(args: array of String; const reply_userdata: Integer = 0): mpv_error;
const
  MAX_STACK_ARGS = 10;
var
  StackArgs: array[0..MAX_STACK_ARGS] of PChar;
  DynArgs: array of PChar;
  pArgs: PPChar;
  i, Count: Integer;
begin
  Result := MPV_ERROR_INVALID_PARAMETER;
  Count := Length(Args);

  if Count = 0 then Exit
  else if not (FInitialized and (FMPV_HANDLE <> NIL)) then
  begin
    FError := MPV_ERROR_UNINITIALIZED;
    Exit(FError);
  end;

  if Count <= MAX_STACK_ARGS then
    pArgs := @StackArgs[0]
  else
  begin
    DynArgs := NIL;
    SetLength(DynArgs, Count + 1);
    pArgs := @DynArgs[0];
  end;

  for i := 0 to Count - 1 do
    pArgs[i] := PChar(Args[i]);

  // the position changes: don't use the observed one until mpv reports it
  case Args[0] of
    'seek', 'revert-seek', 'sub-seek', 'frame-step', 'frame-back-step', 'loadfile':
      InvalidateObservedTime;
  end;

  pArgs[Count] := NIL;

  if reply_userdata > 0 then
    FError := mpv_command_async(FMPV_HANDLE^, reply_userdata, pArgs)
  else
    FError := mpv_command(FMPV_HANDLE^, pArgs);

  if Count > MAX_STACK_ARGS then SetLength(DynArgs, 0);
  Result := FError;
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_command_node_(ANode: mpv_node; const reply_userdata: Integer = 0): mpv_error;
var
  Res: mpv_node;
begin
  FError := MPV_ERROR_UNINITIALIZED;
  if FInitialized and (FMPV_HANDLE <> NIL) then
  begin
    if reply_userdata > 0 then
      FError := mpv_command_node_async(FMPV_HANDLE^, reply_userdata, ANode)
    else
    begin
      Res := Default(mpv_node);
      FError := mpv_command_node(FMPV_HANDLE^, ANode, Res);
      // the result node is owned by the caller
      if (FError = MPV_ERROR_SUCCESS) and Assigned(mpv_free_node_contents) then
        mpv_free_node_contents(Res);
    end;
  end;
  Result := FError;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_abort_async_command_(const reply_userdata: Integer);
begin
  if FInitialized and (FMPV_HANDLE <> NIL) then
    mpv_abort_async_command(FMPV_HANDLE^, reply_userdata);
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_set_option_string_(const AValue: String): Integer;
var
  s1, s2: String;
  i: Integer;
begin
  FError := MPV_ERROR_OPTION_ERROR;
  if not Assigned(mpv_set_option_string) or (FMPV_HANDLE = NIL) or AValue.IsEmpty then Exit(FError);

  i := AValue.IndexOf('=');
  if i > -1 then
  begin
    s1 := AValue.Substring(0, i);
    s2 := AValue.Substring(i + 1);
  end
  else
  begin
    s1 := AValue;
    s2 := '';
  end;

  FError := mpv_set_option_string(FMPV_HANDLE^, PChar(s1), PChar(s2));
  // a name mpv renamed: the other one (an older or a newer mpv)
  if FError = MPV_ERROR_OPTION_NOT_FOUND then
  begin
    s1 := MPVOtherOptionName(s1);
    if s1 <> '' then
      FError := mpv_set_option_string(FMPV_HANDLE^, PChar(s1), PChar(s2));
  end;
  Result := FError;
end;

// -----------------------------------------------------------------------------

// the get/set of every type: async (the value comes in OnGetReplyEvent) when
// reply_userdata > 0. A get returns False when mpv didn't write the value.
function TMPVCore.GetProperty(const APropertyName: String; const AFormat: mpv_format; const AData: Pointer; const reply_userdata: Integer): Boolean;
begin
  Result := False;
  if not FInitialized or (FMPV_HANDLE = NIL) then Exit;
  if reply_userdata > 0 then
    FError := mpv_get_property_async(FMPV_HANDLE^, reply_userdata, PChar(APropertyName), AFormat)
  else
  begin
    FError := mpv_get_property(FMPV_HANDLE^, PChar(APropertyName), AFormat, AData);
    if (FError = MPV_ERROR_PROPERTY_NOT_FOUND) and (MPVOtherOptionName(APropertyName) <> '') then
      FError := mpv_get_property(FMPV_HANDLE^, PChar(MPVOtherOptionName(APropertyName)), AFormat, AData);
    Result := FError = MPV_ERROR_SUCCESS;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetProperty(const APropertyName: String; const AFormat: mpv_format; const AData: Pointer; const reply_userdata: Integer);
begin
  if not FInitialized or (FMPV_HANDLE = NIL) then Exit;
  case APropertyName of
    'time-pos', 'playback-time', 'percent-pos', 'time-start': InvalidateObservedTime;
  end;
  if reply_userdata > 0 then
    FError := mpv_set_property_async(FMPV_HANDLE^, reply_userdata, PChar(APropertyName), AFormat, AData)
  else
  begin
    FError := mpv_set_property(FMPV_HANDLE^, PChar(APropertyName), AFormat, AData);
    if (FError = MPV_ERROR_PROPERTY_NOT_FOUND) and (MPVOtherOptionName(APropertyName) <> '') then
      FError := mpv_set_property(FMPV_HANDLE^, PChar(MPVOtherOptionName(APropertyName)), AFormat, AData);
  end;
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_get_property_string_(const APropertyName: String; const reply_userdata: Integer = 0): String;
var
  p: PChar;
begin
  Result := '';
  p := NIL;
  if GetProperty(APropertyName, MPV_FORMAT_STRING, @p, reply_userdata) and (p <> NIL) then
  begin
    Result := StrPas(p);
    mpv_free(p);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_set_property_string_(const APropertyName: String; const AValue: String; const reply_userdata: Integer = 0);
var
  p: PChar;
begin
  p := PChar(AValue);
  SetProperty(APropertyName, MPV_FORMAT_STRING, @p, reply_userdata);
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_get_property_boolean(const APropertyName: String; const reply_userdata: Integer = 0): Boolean;
var
  p: Integer;
begin
  p := 0;
  Result := GetProperty(APropertyName, MPV_FORMAT_FLAG, @p, reply_userdata) and (p <> 0);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_set_property_boolean(const APropertyName: String; const AValue: Boolean; const reply_userdata: Integer = 0);
var
  p: Integer;
begin
  p := Ord(AValue);
  SetProperty(APropertyName, MPV_FORMAT_FLAG, @p, reply_userdata);
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_get_property_double(const APropertyName: String; const reply_userdata: Integer = 0): Double;
begin
  Result := 0;
  if not GetProperty(APropertyName, MPV_FORMAT_DOUBLE, @Result, reply_userdata) then Result := 0;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_set_property_double(const APropertyName: String; const AValue: Double; const reply_userdata: Integer = 0);
begin
  SetProperty(APropertyName, MPV_FORMAT_DOUBLE, @AValue, reply_userdata);
end;

// -----------------------------------------------------------------------------

function TMPVCore.mpv_get_property_int64(const APropertyName: String; const reply_userdata: Integer = 0): Int64;
begin
  Result := 0;
  if not GetProperty(APropertyName, MPV_FORMAT_INT64, @Result, reply_userdata) then Result := 0;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_set_property_int64(const APropertyName: String; const AValue: Int64; const reply_userdata: Integer = 0);
begin
  SetProperty(APropertyName, MPV_FORMAT_INT64, @AValue, reply_userdata);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.mpv_set_pause(const AValue: Boolean);
begin
  mpv_set_property_boolean('pause', AValue);
  if FError = MPV_ERROR_SUCCESS then FObsPause := AValue;
  case AValue of
    True  : if Assigned(FOnPause) then FOnPause(Self);
    False : if Assigned(FOnPlay) then FOnPlay(Self);
  end;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetErrorString: String;
begin
  if Assigned(mpv_error_string) then
    Result := mpv_error_string(FError)
  else
    Result := '';
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetVersionString: String;
begin
  if FVersion = 0 then LoadLib;
  // MPV_MAKE_VERSION: the minor version is the low 16 bits
  Result := Format('libmpv %d.%d', [FVersion shr 16, FVersion and $FFFF]);
end;

// -----------------------------------------------------------------------------

function TMPVCore.LogLevelToString: String;
begin
  case FLogLevel of
    llFatal  : Result := 'fatal';
    llError  : Result := 'error';
    llWarn   : Result := 'warn';
    llInfo   : Result := 'info';
    llStatus : Result := 'status';
    llV      : Result := 'v';
    llDebug  : Result := 'debug';
    llTrace  : Result := 'trace';
  else
    Result := 'no';
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetStartOptions(const AValue: TStringList);
begin
  FStartOptions.Assign(AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetLogLevel(const AValue: TMPVPlayerLogLevel);
begin
  if FLogLevel = AValue then Exit;
  FLogLevel := AValue;
  if FInitialized and (FMPV_HANDLE <> NIL) then
    mpv_request_log_messages(FMPV_HANDLE^, PChar(LogLevelToString));
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetPlayerHandle: Pmpv_handle;
begin
  Result := FMPV_HANDLE;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Play(const AFileName: String; const AStartAtPositionMs: Integer = 0);
begin
  // an owner (TMPVPlayer) starts mpv itself, with its window and renderer
  if Assigned(FOnInternalBeforePlay) then
    FOnInternalBeforePlay(Self)
  else
    Initialize();

  if FInitialized then
  begin
    FStartAtPosMs := AStartAtPositionMs;
    // the black bars of a video are not the ones of another
    if AFileName <> FFileName then
      FVideoCrop := Rect(0, 0, 0, 0);
    FFileName := AFileName;
    // "video-crop" is an option, it stays from the previous file if not reset
    ApplyVideoCrop;
    Loop(0, 0);
    FPausePosMs := -1;
    mpv_command_(['loadfile', FFileName]);
    mpv_set_property_boolean('pause', not FAutoStart);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Play(const AFromMs: Integer);
begin
  SeekInMs(AFromMs);
  Resume(True);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Close(const AForce: Boolean = True);
begin
  if AForce then
  begin
    // stop the file before the render context and mpv are freed. Windows:
    // without waiting, "stop" destroys mpv's window and the GUI thread must
    // be free to answer it (see TerminateDestroy)
    if FInitialized and IsPlaying then
      mpv_command_(['stop']{$IFDEF WINDOWS}, 1{$ENDIF});
    UnInitialize;
  end
  else
    mpv_command_(['quit']);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Loop(const AStartTimeMs, BFinalTimeMs: Integer; const ALoopCount: Integer = -1);
begin
  if (AStartTimeMs = 0) and (BFinalTimeMs = 0) then
  begin
    mpv_set_option_string_('ab-loop-a=no');
    mpv_set_option_string_('ab-loop-b=no');
  end
  else
  begin
    SeekInMs(AStartTimeMs);
    mpv_set_option_string_('ab-loop-a=' + MSToTimeStamp(AStartTimeMs));
    mpv_set_option_string_('ab-loop-b=' + MSToTimeStamp(BFinalTimeMs));
    if ALoopCount > 0 then
      mpv_set_option_string_('ab-loop-count=' + ALoopCount.ToString)
    else
      mpv_set_option_string_('ab-loop-count=0');

    if IsPaused then Resume;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Pause;
begin
  if not FInitialized then Exit;

  Loop(0, 0);
  if IsPlaying then
    mpv_set_pause(True)
  else
    Resume(True);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Resume(const AForcePlay: Boolean = False);
begin
  if not FInitialized then Exit;

  if AForcePlay or IsPaused then
  begin
    if GetMediaPosInMs >= GetMediaLenInMs then
      SetMediaPosInMs(0);

    FPausePosMs := -1;
    mpv_set_pause(False);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.Stop;
begin
  if not FInitialized then Exit;
  Loop(0, 0);

  if not IsPaused then
    mpv_set_pause(True);

  FPausePosMs := -1;
  SetMediaPosInMs(0);

  if Assigned(FOnStop) then
    FOnStop(Self);
end;

// -----------------------------------------------------------------------------

function TMPVCore.IsMediaLoaded: Boolean;
begin
  Result := GetMediaLenInMs > 0;
end;

// -----------------------------------------------------------------------------

function TMPVCore.IsPlaying: Boolean;
begin
  // not "playing" when nothing was loaded (mpv isn't paused then)
  Result := FInitialized and not FFileName.IsEmpty and not IsPaused;
end;

// -----------------------------------------------------------------------------

function TMPVCore.IsPaused: Boolean;
begin
  Result := (mpv_get_property_boolean('pause') = True);
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetMediaLenInMs: Integer;
begin
  Result := Round(mpv_get_property_double('duration') * 1000.0);
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetMediaLenInSecs: Double;
begin
  Result := mpv_get_property_double('duration');
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.InvalidateObservedTime;
begin
  FObsTimeValid := False;
  FSeekPending := True;
  // a seek of mpv or another command: its target is not known here
  FSeekTargetMs := -1;
end;

// -----------------------------------------------------------------------------

// the last time-pos of mpv's events is the position: paused, or playing and
// received less than a frame ago (the app may not read events in a loop)
function TMPVCore.ObservedTimeFresh: Boolean;
const
  MAX_AGE_MS = 20;
begin
  Result := FObsTimeValid and (FObsPause or (GetTickCount64 - FObsTimeTick <= MAX_AGE_MS));
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetMediaPosInMs: Integer;
var
  i: Double;
begin
  if FPausePosMs > -1 then Exit(FPausePosMs);
  if FSeekPending and (FSeekTargetMs > -1) then Exit(FSeekTargetMs);
  if ObservedTimeFresh then
    i := FObsTimePos * 1000.0
  else
    i := mpv_get_property_double('time-pos') * 1000.0;

  {$IFDEF ENABLE_SMPTE}
  if FSMPTEMode then
    Result := Round(i / 1.001)
  else
    Result := Round(i);
  {$ELSE}
  Result := Round(i);
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetMediaPosInSecs: Double;
begin
  if FPausePosMs > -1 then Exit(FPausePosMs / 1000.0);
  if FSeekPending and (FSeekTargetMs > -1) then Exit(FSeekTargetMs / 1000.0);
  if ObservedTimeFresh then
    Result := FObsTimePos
  else
    Result := mpv_get_property_double('time-pos');

  {$IFDEF ENABLE_SMPTE}
  if FSMPTEMode then
    Result := Result / 1.001;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetMediaPosInMs(const AValue: Integer);
var
  i, f, t, len: Double;
  s: String;
begin
  if IsPaused and (AValue <= GetMediaLenInMs) then
    FPausePosMs := AValue;

  i := AValue / 1000.0;
  {$IFDEF ENABLE_SMPTE}
  if FSMPTEMode then
    i := i * 1.001;
  {$ENDIF}

  // Send mpv the start of the frame the app means by this time. The app
  // rounds a time to the nearest frame (timecodes, cursor, StepFrames), but
  // an exact seek in mpv skips every frame whose pts is lower than
  // target - 5 ms and shows the next one. So a time more than 5 ms inside a
  // frame showed the following frame while the time shown was still the
  // previous one: a double click on the timeline (cursor + a quarter of frame)
  // always went one frame ahead of what the mouse wheel (StepFrames) showed,
  // and a single click on the time ruler or an entry time not aligned to
  // frames did the same some times. FPausePosMs keeps the value of the app.
  f := GetSeekFPS;
  if (f > 0) and (i > 0) then
  begin
    t := Round(i * f) / f;
    len := GetMediaLenInSecs;
    if (len <= 0) or (t <= len) then
      i := t;
  end;

  s := FloatToStr(i, FFormatSettings);
  mpv_command_(['seek', PChar(s), 'absolute+exact']);
  // after the command (it clears it): until mpv lands, the position is this
  // one, not mpv's time-pos, which can still be the one before the seek
  if (FPausePosMs = -1) and (FError >= 0) then
    FSeekTargetMs := Max(0, AValue);
  QueueTimeCheck;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetSeekFPS: Double;
const
  EPSILON = 0.1;
begin
  // Like GetVideoFPS, but 0 when there is no video (audio files) instead of
  // a default frame rate, so the seek isn't moved to a frame grid
  Result := mpv_get_property_double('container-fps');
  if (Result < EPSILON) then
    Result := mpv_get_property_double('estimated-vf-fps');
  if (Result < EPSILON) then
    Result := 0;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SeekInMs(const MSecs: Integer; const SeekAbsolute: Boolean = True);
begin
  if SeekAbsolute then
    SetMediaPosInMs(MSecs)
  else
    SetMediaPosInMs(GetMediaPosInMs + MSecs);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SeekInFrames(const AFrames: Int64; const SeekAbsolute: Boolean = True);
var
  f: Double;
begin
  f := GetVideoFPS;
  if f <= 0 then Exit;

  // through SetMediaPosInMs: the frame start, SMPTE and the paused position
  // (GetMediaPosInMs) like every other seek
  if SeekAbsolute then
    SetMediaPosInMs(Round(AFrames / f * 1000.0))
  else
    SetMediaPosInMs(GetMediaPosInMs + Round(AFrames / f * 1000.0));
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SeekInSecs(const ASecs: Double; const SeekAbsolute: Boolean = True);
begin
  if SeekAbsolute then
    SetMediaPosInMs(Round(ASecs * 1000.0))
  else
    SetMediaPosInMs(GetMediaPosInMs + Round(ASecs * 1000.0));
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SeekInPercent(const APercent: Double);
begin
  FPausePosMs := -1;
  mpv_command_(['seek', FloatToStr(APercent, FFormatSettings), 'absolute-percent']);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SeekTo(const AValue: Double; const AMethod: String);
var
  t: Double;
begin
  t := AValue;
  {$IFDEF ENABLE_SMPTE}
  if FSMPTEMode then
    t := t * 1.001;
  {$ENDIF}
  // the position isn't known before mpv lands (keyframes): ask mpv
  FPausePosMs := -1;
  mpv_command_(['seek', FloatToStr(t, FFormatSettings), 'absolute', AMethod]);
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetCurrentFrame: Int64;
var
  f: Double;
begin
  Result := 0;
  f := GetVideoFPS;
  if f <= 0 then Exit;

  // GetMediaPosInSecs: the paused position and SMPTE like the other functions
  Result := Round(GetMediaPosInSecs * f);
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetMediaLenInFrames: Int64;
begin
  Result := GetVideoTotalFrames;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.StepFrames(const AFrames: Integer; const AFPS: Double);
var
  NewPos, Len: Integer;
  Frame: Int64;
  Target: Double;
  s: String;
begin
  // Step from GetMediaPosInMs (it knows a seek done while paused that
  // time-pos may not report yet) and keep FPausePosMs updated with the new
  // position. Before, time-pos was set directly and FPausePosMs
  // kept the old position, so GetMediaPosInMs didn't change.

  // Pause first, like mpv's frame-step does
  if not IsPaused then
    mpv_set_pause(True); // fires OnPause

  // Work with frame numbers, adding rounded ms on every step drifts with
  // non integer frame rates (23.976...).
  Frame  := Round(GetMediaPosInMs * AFPS / 1000) + AFrames;
  if Frame < 0 then Frame := 0;
  // The position reported to the app (FPausePosMs) is a quarter of frame
  // inside it, so it truncates and rounds to the same frame.
  NewPos := Round((Frame + 0.25) * 1000 / AFPS);
  Len := GetMediaLenInMs;
  if NewPos < 0 then NewPos := 0;
  if (Len > 0) and (NewPos > Len) then NewPos := Len;
  if IsPaused and (NewPos <= Len) then
    FPausePosMs := NewPos;

  // But mpv must be sent the start of the frame: with hr-seek mpv skips every
  // frame whose pts is lower than target - 5 ms and shows the next one. A
  // target a quarter of frame inside (10 ms at 23.976) skipped the wanted
  // frame and showed the next one, so the video was one frame ahead of the
  // time shown, the subtitles and the shot changes. The 5 ms tolerance of
  // mpv already covers timestamps rounded by the container time base.
  Target := Frame / AFPS;
  {$IFDEF ENABLE_SMPTE}
  if FSMPTEMode then
    Target := Target * 1.001;
  {$ENDIF}
  if (Len > 0) and (Target * 1000 > Len) then
    Target := NewPos / 1000.0;
  s := FloatToStr(Target, FFormatSettings);
  mpv_command_(['seek', s, 'absolute+exact']);
  QueueTimeCheck;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.NextFrame(const AStep: Integer = 1);
var
  f: Double;
begin
  // Exact seek also for one frame (instead of mpv's asynchronous frame-step),
  // so the new position is known right away (e.g. for the waveform cursor)
  f := GetVideoFPS;
  if f > 0 then
    StepFrames(Max(AStep, 1), f);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.PreviousFrame(const AStep: Integer = 1);
var
  f: Double;
begin
  f := GetVideoFPS;
  if f > 0 then
    StepFrames(-Max(AStep, 1), f);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetPlaybackRate(const AValue: Byte);
begin
  // percent; 0 is not a valid speed
  SetPlaybackSpeed(Max(AValue, 1) / 100.0);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetPlaybackSpeed(const ASpeed: Double);
begin
  mpv_set_property_double('speed', EnsureRange(ASpeed, 0.01, 100.0));
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetAudioVolume: Byte;
begin
  // "volume" can go over 255 with a higher volume-max
  Result := EnsureRange(Round(mpv_get_property_double('volume')), 0, 255);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetAudioVolume(const AValue: Byte);
begin
  mpv_set_property_int64('volume', AValue);
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetAudioMute: Boolean;
begin
  Result := mpv_get_property_boolean('mute');
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetAudioMute(const AValue: Boolean);
begin
  mpv_set_property_boolean('mute', AValue);
end;

// -----------------------------------------------------------------------------

{$I MPVPlayer.Core.Tracks.inc}

// -----------------------------------------------------------------------------

{$I MPVPlayer.Core.Text.inc}

// -----------------------------------------------------------------------------

function TMPVCore.GetVideoWidth: Integer;
begin
  Result := mpv_get_property_int64('width');
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetVideoHeight: Integer;
begin
  Result := mpv_get_property_int64('height');
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetVideoTotalFrames: Integer;
begin
  Result := mpv_get_property_int64('estimated-frame-count');
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetVideoFPS: Double;
const
  EPSILON = 0.1;
begin
  // The cover of an audio file (and a still picture) is a video track of
  // 1 fps for mpv: a frame step was a whole second. Use the default fps.
  if mpv_get_property_boolean('current-tracks/video/image') then
    Result := 0
  else
  begin
    Result := mpv_get_property_double('container-fps');

    if (Result < EPSILON) then
      Result := mpv_get_property_double('estimated-vf-fps');
  end;

  if (Result < EPSILON) then
  begin
    if FDefaultFPS >= EPSILON then
      Result := FDefaultFPS
    else
      Result := 23.976;
  end;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetScreenshotRaw(out AWidth, AHeight: Integer; out AData: TBytes; const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo): Boolean;
var
  cmd, res: mpv_node;
  list: mpv_node_list;
  vals: array[0..1] of mpv_node;
  ssm: String;
  i, w, h, stride: Integer;
  data: PByte;
  datasize: PtrUInt;
  fmt: String;
  SrcPtr, DestPtr: PByte;
  pKeys: PPChar;
  pVals: Pmpv_node;
  Key: String;
begin
  Result := False;
  AWidth := 0;
  AHeight := 0;
  AData := NIL;
  if not FInitialized or (FMPV_HANDLE = NIL) then Exit;

  case AScreenshotMode of
    smSubtitles : ssm := 'subtitles';
    smWindow    : ssm := 'window';
  else
    ssm := 'video';
  end;

  vals[0].format := MPV_FORMAT_STRING;
  vals[0].u._string := 'screenshot-raw';
  vals[1].format := MPV_FORMAT_STRING;
  vals[1].u._string := PChar(ssm);

  list.num := 2;
  list.values := @vals[0];
  list.keys := NIL;

  cmd.format := MPV_FORMAT_NODE_ARRAY;
  cmd.u.list := @list;

  res := Default(mpv_node);
  if mpv_command_node(FMPV_HANDLE^, cmd, res) <> MPV_ERROR_SUCCESS then Exit;
  try
    if (res.format <> MPV_FORMAT_NODE_MAP) or (res.u.list = NIL) then Exit;

    w := 0;
    h := 0;
    stride := 0;
    data := NIL;
    datasize := 0;
    fmt := '';
    pKeys := res.u.list^.keys;
    pVals := res.u.list^.values;
    if (pKeys = NIL) or (pVals = NIL) then Exit;

    for i := 0 to res.u.list^.num - 1 do
    begin
      Key := StrPas(pKeys^);
      if (Key = 'w') and (pVals^.format = MPV_FORMAT_INT64) then
        w := pVals^.u.int64_
      else if (Key = 'h') and (pVals^.format = MPV_FORMAT_INT64) then
        h := pVals^.u.int64_
      else if (Key = 'stride') and (pVals^.format = MPV_FORMAT_INT64) then
        stride := pVals^.u.int64_
      else if (Key = 'format') and (pVals^.format = MPV_FORMAT_STRING) then
        fmt := StrPas(pVals^.u._string)
      else if (Key = 'data') and (pVals^.format = MPV_FORMAT_BYTE_ARRAY) and (pVals^.u.ba <> NIL) then
      begin
        data := PByte(pVals^.u.ba^.data);
        datasize := pVals^.u.ba^.size;
      end;
      Inc(pKeys);
      Inc(pVals);
    end;

    // never read past mpv's buffer
    if (data = NIL) or (w <= 0) or (h <= 0) or (fmt <> 'bgr0') or (stride < w * 4) or
      (datasize < PtrUInt(stride) * PtrUInt(h - 1) + PtrUInt(w * 4)) then Exit;

    SetLength(AData, w * 4 * h);
    SrcPtr := data;
    DestPtr := @AData[0];
    if stride = w * 4 then
      Move(SrcPtr^, DestPtr^, w * 4 * h)
    else
      for i := 0 to h - 1 do
      begin
        Move(SrcPtr^, DestPtr^, w * 4);
        Inc(SrcPtr, stride);
        Inc(DestPtr, w * 4);
      end;

    AWidth := w;
    AHeight := h;
    Result := True;
  finally
    if Assigned(mpv_free_node_contents) then
      mpv_free_node_contents(res);
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ScreenshotToFile(const AFileName: String; const AScreenshotMode: TMPVPlayerScreenshotMode = smVideo);
var
  ssm: String;
begin
  case AScreenshotMode of
    smSubtitles : ssm := 'subtitles';
    smWindow    : ssm := 'window';
  else
    ssm := 'video';
  end;
  mpv_command_(['screenshot-to-file', AFileName, ssm]);
end;

// -----------------------------------------------------------------------------

// Looks for the black bars (letterbox and/or pillarbox) in the current frame.
// The frame must have image: the first ones of a film are usually black.
// The edges are scanned inward, a row/column is a bar while (almost) all its
// pixels are black; burned-in text inside a bar stops the scan there, so it
// may crop less but never cuts the image.
function TMPVCore.DetectVideoCrop(out ARect: TRect; const AThreshold: Byte = 32): TMPVPlayerCropDetect;
const
  MaxLitPercent = 2; // % of non black pixels a bar can have (noise, logos)
  MinBar        = 2; // smaller "bars" are ignored (pixels of the screenshot)
var
  Raw: TBytes;
  Data: PByte;
  BPL, sw, sh, vw, vh, rot: Integer;
  t, b, l, r: Integer;
  vl, vt, vr, vb: Integer;

  function IsLit(const X, Y: Integer): Boolean; inline;
  var
    p: PByte;
  begin
    // 32 bit pixels, any channel order: the brightest channel decides
    p := Data + (Y * BPL) + (X * 4);
    Result := (p[0] > AThreshold) or (p[1] > AThreshold) or (p[2] > AThreshold);
  end;

  function RowIsBar(const Y, X0, X1: Integer): Boolean;
  var
    x, lit, n, step: Integer;
  begin
    step := Max(1, (X1 - X0 + 1) div 512);
    lit := 0;
    n := 0;
    x := X0;
    while x <= X1 do
    begin
      if IsLit(x, Y) then Inc(lit);
      Inc(n);
      Inc(x, step);
    end;
    Result := (lit * 100) <= (n * MaxLitPercent);
  end;

  function ColIsBar(const X, Y0, Y1: Integer): Boolean;
  var
    y, lit, n, step: Integer;
  begin
    step := Max(1, (Y1 - Y0 + 1) div 512);
    lit := 0;
    n := 0;
    y := Y0;
    while y <= Y1 do
    begin
      if IsLit(X, y) then Inc(lit);
      Inc(n);
      Inc(y, step);
    end;
    Result := (lit * 100) <= (n * MaxLitPercent);
  end;

begin
  Result := cdNoImage;
  ARect := Rect(0, 0, 0, 0);
  if not FInitialized or (FMPV_HANDLE = NIL) then Exit;

  // the crop is in pixels of the decoded video (what "video-crop" and the
  // crop filters of mpv/ffmpeg use)
  vw := GetVideoWidth;
  vh := GetVideoHeight;
  if (vw <= 0) or (vh <= 0) then Exit;
  // a rotated video would need to rotate the rect too: not supported
  rot := mpv_get_property_int64('video-params/rotate');
  if (rot mod 180) <> 0 then Exit;

  // the video without subtitles/OSD (it's scaled to the display size, so
  // anamorphic videos are converted below)
  // the raw image straight from mpv: no TBitmap
  if not GetScreenshotRaw(sw, sh, Raw, smVideo) then Exit;
  begin
    if (sw < 16) or (sh < 16) then Exit;
    Data := @Raw[0];
    BPL  := sw * 4;

    t := 0;
    while (t < sh) and RowIsBar(t, 0, sw-1) do Inc(t);
    if t >= sh then Exit; // all black
    b := sh - 1;
    while (b > t) and RowIsBar(b, 0, sw-1) do Dec(b);
    // the columns only inside the rows with image
    l := 0;
    while (l < sw) and ColIsBar(l, t, b) do Inc(l);
    if l >= sw then Exit;
    r := sw - 1;
    while (r > l) and ColIsBar(r, t, b) do Dec(r);

    // the image left is too small: a dark frame, not bars
    if ((r - l + 1) < (sw div 4)) or ((b - t + 1) < (sh div 4)) then Exit;

    if t < MinBar then t := 0;
    if l < MinBar then l := 0;
    if (sh - 1 - b) < MinBar then b := sh - 1;
    if (sw - 1 - r) < MinBar then r := sw - 1;

    if (t = 0) and (l = 0) and (b = sh - 1) and (r = sw - 1) then
    begin
      ARect := Rect(0, 0, vw, vh);
      Exit(cdNoBars);
    end;

    // to video pixels; the edges go to the image side so no black line is
    // left, and even values (chroma subsampling)
    vl := ((l * vw + sw - 1) div sw + 1) and not 1;
    vt := ((t * vh + sh - 1) div sh + 1) and not 1;
    vr := (((r + 1) * vw) div sw) and not 1;
    vb := (((b + 1) * vh) div sh) and not 1;
    if l = 0 then vl := 0;
    if t = 0 then vt := 0;
    if r = sw - 1 then vr := vw;
    if b = sh - 1 then vb := vh;
    if (vr - vl < 16) or (vb - vt < 16) then Exit;

    ARect := Rect(vl, vt, vl + ((vr - vl) and not 1), vt + ((vb - vt) and not 1));
    Result := cdOk;
  end;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.SetVideoCrop(const ARect: TRect);
begin
  if ARect.IsEmpty then
    FVideoCrop := Rect(0, 0, 0, 0)
  else
    FVideoCrop := ARect;

  ApplyVideoCrop;
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ApplyVideoCrop;
var
  s: String;
begin
  if not FInitialized or (FMPV_HANDLE = NIL) then Exit;

  if FVideoCrop.IsEmpty then
    s := '0x0+0+0' // no crop
  else
    s := Format('%dx%d+%d+%d', [FVideoCrop.Width, FVideoCrop.Height, FVideoCrop.Left, FVideoCrop.Top]);

  if not FVideoCropVF then
  begin
    // mpv 0.38+: cropped in the renderer, the image is centered by mpv
    if mpv_set_option_string_('video-crop=' + s) = MPV_ERROR_SUCCESS then Exit;
    // older mpv: with a filter
    FVideoCropVF := True;
  end;

  RebuildVideoFilters;
end;

// -----------------------------------------------------------------------------


// -----------------------------------------------------------------------------

procedure TMPVCore.AddOption(const AValue: String);
var
  i: Integer;
begin
  if AValue.IsEmpty then Exit;
  i := FStartOptions.IndexOfName(OptionName(AValue));
  if i < 0 then i := FStartOptions.IndexOf(OptionName(AValue));
  if i > -1 then FStartOptions.Delete(i);
  FStartOptions.Add(AValue);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.RemoveOption(const AValue: String);
var
  i: Integer;
  n: String;
begin
  // the name is without the "=" (before, it was included and the option was
  // never found, so repeated options piled up with different values)
  n := OptionName(AValue);
  i := FStartOptions.IndexOfName(n);
  if i < 0 then i := FStartOptions.IndexOf(n);
  if i > -1 then FStartOptions.Delete(i);
  // a default option isn't set anymore either
  if IsDefaultOption(n) then FDisabledDefaults.Add(n);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.CompactStartOptions;
var
  i, j: Integer;
begin
  // forms saved by older versions have every default option in StartOptions
  for i := FStartOptions.Count-1 downto 0 do
    for j := Low(MPV_DEFAULT_OPTIONS) to High(MPV_DEFAULT_OPTIONS) do
      if SameText(FStartOptions[i], MPV_DEFAULT_OPTIONS[j]) then
      begin
        FStartOptions.Delete(i);
        Break;
      end;
end;

// -----------------------------------------------------------------------------

function TMPVCore.GetEffectiveOptions: TStringList;
var
  i, k: Integer;
  n: String;
begin
  Result := TStringList.Create;
  for i := Low(MPV_DEFAULT_OPTIONS) to High(MPV_DEFAULT_OPTIONS) do
    if FDisabledDefaults.IndexOf(OptionName(MPV_DEFAULT_OPTIONS[i])) < 0 then
      Result.Add(MPV_DEFAULT_OPTIONS[i]);

  // the user's ones replace a default with the same name
  for i := 0 to FStartOptions.Count-1 do
  begin
    n := OptionName(FStartOptions[i]);
    k := Result.IndexOfName(n);
    if k < 0 then k := Result.IndexOf(n);
    if k > -1 then
      Result[k] := FStartOptions[i]
    else
      Result.Add(FStartOptions[i]);
  end;
end;

// -----------------------------------------------------------------------------

{$I MPVPlayer.Core.Filters.inc}

// -----------------------------------------------------------------------------

procedure TMPVCore.TogglePause;
begin
  Pause;
end;

// -----------------------------------------------------------------------------

{$IFDEF ENABLE_EXT_EQUALIZER}
{$I MPVPlayer.Core.Equalizer.inc}
{$ENDIF}

// -----------------------------------------------------------------------------

procedure TMPVCore.SetHWDec(const AValue: Boolean);
var
  s: String;
begin
  if AValue <> FUseHWDec then
  begin
    FUseHWDec := AValue;
    if FUseHWDec then
      s := 'auto-safe'
    else
      s := 'no';

    s := 'hwdec=' + s;
    AddOption(s);
    mpv_set_option_string_(s);
  end;
end;

// -----------------------------------------------------------------------------

// MPV_EVENT_PROPERTY_CHANGE of the observed properties
procedure TMPVCore.DoPropertyChange(Sender: TObject; const AProp: Pmpv_event_property);
var
  PropName: PChar;
  Prop: Pmpv_event_property;
  HasData: Boolean;
begin
  Prop := AProp;
  PropName := Prop^.Name;
  // data is NIL (format NONE) when the property isn't available (no file)
  HasData := (Prop^.data <> NIL) and (Prop^.format <> MPV_FORMAT_NONE);

  if StrComp(PropName, 'time-pos') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_DOUBLE) then
    begin
      FObsTimePos := PDouble(Prop^.data)^;
      FObsTimeTick := GetTickCount64;
      // the values queued before a seek are not the new position
      FObsTimeValid := not FSeekPending;
    end
    else
    begin
      FObsTimePos := 0;
      FObsTimeValid := False;
    end;
    // OnTimeChanged, in ms (without the timer it was "playback-time"
    // as INT64: seconds)
    QueueTimeCheck;
  end
  else if StrComp(PropName, 'duration') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_DOUBLE) then
      FObsDuration := PDouble(Prop^.data)^
    else
      FObsDuration := 0;
    QueueTimeCheck;
  end
  else if StrComp(PropName, 'pause') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_FLAG) then
    begin
      FObsPause := PInteger(Prop^.data)^ <> 0;
      {$IFDEF ENABLE_EXT_STATUS}
      if FObsPause then
      begin
        if not (FStatus in [msEndOfFile, msStopped, msError, msUnloading]) then
          SetStatus(msPaused);
      end
      else if FStatus in [msPaused, msPausedForCache] then
        SetStatus(msPlaying);
      {$ENDIF}
    end;
  end
  else if StrComp(PropName, 'eof-reached') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_FLAG) and (PInteger(Prop^.data)^ <> 0) then
    begin
      mpv_set_pause(True);
      if Assigned(OnEndFile) then OnEndFile(Sender, MPV_END_FILE_REASON_EOF, 0);
    end;
  end
  else if StrComp(PropName, 'cache-buffering-state') = 0 then
  begin
    // INT64 (it was read as a 32-bit integer)
    if Assigned(OnBuffering) and HasData and (Prop^.format = MPV_FORMAT_INT64) then
      OnBuffering(Sender, PInt64(Prop^.data)^);
  end
  {$IFDEF ENABLE_EXT_STATUS}
  else if StrComp(PropName, 'paused-for-cache') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_FLAG) and (PInteger(Prop^.data)^ <> 0) then
      SetStatus(msPausedForCache);
  end
  else if StrComp(PropName, 'idle-active') = 0 then
  begin
    if HasData and (Prop^.format = MPV_FORMAT_FLAG) and (PInteger(Prop^.data)^ <> 0) then
      SetStatus(msIdle);
  end
  {$ENDIF};
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.DoReconfig(Sender: TObject; const AEventID: mpv_event_id);
begin
  GetTracks;
  if AEventID = MPV_EVENT_VIDEO_RECONFIG then
  begin
    if Assigned(OnVideoReconfig) then OnVideoReconfig(Sender);
    if Assigned(FOnInternalVideoReconfig) then FOnInternalVideoReconfig(Sender);
    {$IFDEF ENABLE_EXT_EVENTS}
    if Assigned(FOnVideoResize) then FOnVideoResize(Sender, GetVideoWidth, GetVideoHeight);
    {$ENDIF}
  end
  else if Assigned(OnAudioReconfig) then
    OnAudioReconfig(Sender);

  if Assigned(FOnTracksChanged) then FOnTracksChanged(Sender);
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.DoEndFile(Sender: TObject; const AEndFile: Pmpv_event_end_file);
begin
  if Assigned(OnEndFile) then
    OnEndFile(Sender, AEndFile^.reason, AEndFile^.error);
  {$IFDEF ENABLE_EXT_STATUS}
  case AEndFile^.reason of
    MPV_END_FILE_REASON_EOF:   SetStatus(msEndOfFile);
    MPV_END_FILE_REASON_STOP:  SetStatus(msStopped);
    MPV_END_FILE_REASON_ERROR: SetStatus(msError);
  else
    SetStatus(msStopped);
  end;
  {$ENDIF}
end;

// -----------------------------------------------------------------------------

procedure TMPVCore.ReceivedEvent(Sender: TObject; Event: Pmpv_event);
begin
  if Event = NIL then Exit;

  if Assigned(FOnEventReceived) then
    FOnEventReceived(Self, Event);

  case (Event^.event_id) of
    MPV_EVENT_LOG_MESSAGE:
      if (Event^.Data <> NIL) and Assigned(OnLogMessage) then
        with Pmpv_event_log_message(Event^.Data)^ do
          OnLogMessage(Sender, prefix, level, Text);

    MPV_EVENT_START_FILE:
    begin
      InvalidateObservedTime;
      if Assigned(OnStartFile) then OnStartFile(Sender);
      {$IFDEF ENABLE_EXT_STATUS}
      SetStatus(msLoading);
      {$ENDIF}
    end;

    MPV_EVENT_FILE_LOADED:
    begin
      FLastPos := -1;
      if (FStartAtPosMs > 0) then
      begin
        SetMediaPosInMs(FStartAtPosMs);
        FStartAtPosMs := 0;
      end;
      if Assigned(OnFileLoaded) then OnFileLoaded(Sender);
      {$IFDEF ENABLE_EXT_STATUS}
      SetStatus(msPlaying);
      {$ENDIF}
    end;

    MPV_EVENT_SEEK:
    begin
      // also the seeks that mpv does by itself (ab-loop, keyboard). Ours
      // keep their target (FSeekTargetMs) until mpv lands
      FObsTimeValid := False;
      FSeekPending := True;
      if Assigned(OnSeek) then OnSeek(Sender, GetMediaPosInMs);
    end;

    MPV_EVENT_END_FILE:
      if (Event^.Data <> NIL) then
        DoEndFile(Sender, Pmpv_event_end_file(Event^.Data));

    MPV_EVENT_VIDEO_RECONFIG, MPV_EVENT_AUDIO_RECONFIG:
      DoReconfig(Sender, Event^.event_id);

    MPV_EVENT_GET_PROPERTY_REPLY:
      if (Event^.Data <> NIL) and Assigned(OnGetReplyEvent) then
        OnGetReplyEvent(Sender, Event^.reply_userdata, Event^.error, Pmpv_event_property(Event^.Data));

    MPV_EVENT_SET_PROPERTY_REPLY:
      if Assigned(OnSetReplyEvent) then OnSetReplyEvent(Sender, Event^.reply_userdata, Event^.error);

    MPV_EVENT_COMMAND_REPLY:
      if (Event^.Data <> NIL) and Assigned(OnCommandReplyEvent) then
        OnCommandReplyEvent(Sender, Event^.reply_userdata, Event^.error, Pmpv_event_command(Event^.Data));

    MPV_EVENT_PLAYBACK_RESTART:
    begin
      // the seek ended: the next time-pos is the new position
      FSeekPending := False;
      FSeekTargetMs := -1;
      if Assigned(FOnPlaybackRestart) then FOnPlaybackRestart(Sender);
    end;

    MPV_EVENT_PROPERTY_CHANGE:
      if (Event^.Data <> NIL) then
        DoPropertyChange(Sender, Pmpv_event_property(Event^.Data));
  end;
end;

// -----------------------------------------------------------------------------

end.
