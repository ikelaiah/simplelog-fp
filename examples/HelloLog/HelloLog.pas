program HelloLog;

{ The five levels on the console. Start here. }

{$mode objfpc}{$H+}{$J-}

uses
  SimpleLog;

var
  Log: TSimpleLog;

begin
  Log := TSimpleLog.Console;

  Log.Debug('Cache miss for user 42');
  Log.Info('User %s logged in', ['Ada']);
  Log.Warning('Disk space low: %.1f%% left', [8.5]);
  Log.Error('Cannot reach %s:%d', ['db.local', 5432]);
  Log.Fatal('Out of retries, shutting down');

  // Hide everything below Warning.
  Log := Log.SetMinLevel(llWarning);
  Log.Info('You will not see this');
  Log.Warning('You will see this');
end.
