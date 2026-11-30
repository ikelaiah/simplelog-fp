program Rotation;

{ Keep log files small: plain backups and zip archives. }

{$mode objfpc}{$H+}{$J-}

uses
  SimpleLog;

var
  Plain, Zipped: TSimpleLog;
  i: Integer;

begin
  // rotating.log.1 (newest) ... rotating.log.3 (oldest)
  Plain := TSimpleLog.FileLog('rotating.log')
    .SetMaxFileSize(4 * 1024)
    .SetMaxRotateFiles(3);

  // zipped.log.1.zip (newest) ... zipped.log.3.zip (oldest)
  Zipped := TSimpleLog.FileLog('zipped.log')
    .SetMaxFileSize(4 * 1024)
    .SetMaxRotateFiles(3)
    .SetArchiveLogFiles(True);

  for i := 1 to 400 do
  begin
    Plain.Info('Plain message %d', [i]);
    Zipped.Info('Zipped message %d', [i]);
  end;

  WriteLn('Look for rotating.log.* and zipped.log.*.zip');
end.
