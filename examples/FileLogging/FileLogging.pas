program FileLogging;

{ Log to a file, or to the console and a file at once. }

{$mode objfpc}{$H+}{$J-}

uses
  SimpleLog;

var
  FileOnly, Log: TSimpleLog;

begin
  // Missing directories are created for you.
  FileOnly := TSimpleLog.FileLog('logs/quiet.log');
  FileOnly.Info('Only in logs/quiet.log');

  Log := TSimpleLog.Both('logs/app.log')
    .SetMinLevel(llInfo);
  Log.Debug('Hidden: below the minimum level');
  Log.Info('On the console and in %s', [Log.LogFile]);

  // Silence a logger and bring it back.
  Log := Log.SetSilent(True);
  Log.Error('Goes nowhere');
  Log := Log.SetSilent(False);
  Log.Info('Back again');
end.
