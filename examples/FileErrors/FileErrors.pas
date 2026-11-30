program FileErrors;

{ Decide what happens when the log file cannot be written. }

{$mode objfpc}{$H+}{$J-}

uses
  SimpleLog;

var
  Log: TSimpleLog;

begin
  // An empty file name cannot be written to.
  Log := TSimpleLog.FileLog('');

  // Default: a logging failure never stops your program.
  Log.Info('Lost, silently');
  WriteLn('lemSilent: still running');

  // Opt in to exceptions when the log matters.
  Log := Log.SetErrorMode(lemRaise);
  try
    Log.Info('Lost, loudly');
  except
    on E: ESimpleLogError do
      WriteLn('lemRaise: ', E.Message);
  end;
end.
