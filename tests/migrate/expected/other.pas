unit other;
interface
uses formMain;
implementation
procedure X;
begin
  if (not frmMain.MPV.Core.VideoCrop.IsEmpty) then
    frmMain.MPV.Core.SetMediaPosInMs(frmMain.MPV.Core.GetMediaLenInMs);
  with frmMain.MPV do
    Close;
end;
end.
