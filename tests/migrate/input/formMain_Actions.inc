// a .inc of the form: only "MPV."
procedure TfrmMain.actPlay(Sender: TObject);
begin
  if MPV.IsMediaLoaded then MPV.Pause;
  MPVAutoCrop(not MPV.IsVideoCropped);
  R := MPV.GetVideoCrop;
  MPV.RendererMode := rmOpenGL;
  MPV.Core.Play(MPV.FileName);
end;