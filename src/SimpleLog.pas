unit SimpleLog;

{$mode objfpc}{$H+}{$J-}
{$ModeSwitch advancedrecords}

{ SimpleLog-FP: console and file logging in one unit.

    Log := TSimpleLog.Both('app.log');
    Log.Info('Loaded %d users', [Count]);

  Reading order: the TSimpleLog declaration, then WriteLogEntry, which leads to
  WriteToConsole and WriteToFile. }

interface

uses
  SysUtils;

type
  { Raised for file and rotation failures when ErrorMode is lemRaise. }
  ESimpleLogError = class(Exception);

  { Severity, lowest to highest. }
  TLogLevel = (llDebug, llInfo, llWarning, llError, llFatal);

  { Where messages go. }
  TOutputDestination = (odConsole, odFile);
  TOutputDestinations = set of TOutputDestination;

  { When the console is styled: on a terminal, always, or never. }
  TConsoleColorMode = (ccmAuto, ccmAlways, ccmNever);

  { Which part of a styled console line is colored. }
  TConsoleColorScope = (ccsLevel, ccsLine);

  { What happens when a log file cannot be written or rotated. }
  TLogErrorMode = (lemSilent, lemRaise);

  { A logger. It is a record, so there is nothing to free. }
  TSimpleLog = record
  private
    FOutputs: TOutputDestinations;
    FLogFile: string;
    FMinLevel: TLogLevel;
    FMaxFileSize: Int64;
    FSilent: Boolean;
    FColorMode: TConsoleColorMode;
    FColorScope: TConsoleColorScope;
    FErrorMode: TLogErrorMode;
    FArchiveLogFiles: Boolean;
    FMaxRotateFiles: Integer; // 0 = not set; see BackupLimit

    class function CreateLogger(AOutputs: TOutputDestinations; const AFileName: string): TSimpleLog; static;
    function Snapshot: TSimpleLog;

    // Writing
    function ShouldLog(ALevel: TLogLevel): Boolean;
    procedure LogFmt(ALevel: TLogLevel; const AFormat: string; const AArgs: array of const);
    procedure WriteLogEntry(ALevel: TLogLevel; const AMessage: string);
    function ShouldStyleConsole: Boolean;
    procedure WriteToConsole(ALevel: TLogLevel; const ATimestamp, AMessage: string);
    procedure WriteToFile(const ALine: string);
    procedure HandleError(const AOperation, ADetails: string);

    // Rotation
    function BackupLimit: Integer;
    function BackupFileName(AIndex: Integer): string;
    function ExpiredBackupFileName: string;
    procedure RotateLogFile;
    function StoreNewestBackup(const AStagedLog: string; out AErrorText: string): Boolean;
    function ShiftBackups(out AFreeSlot: Integer): Boolean;
    procedure UndoShiftBackups(AFirst, AFreeSlot: Integer);
    function MoveOrZip(const AStagedLog, ABackupFileName: string; out AErrorText: string): Boolean;

    function GetOutputs: TOutputDestinations;
    function GetLogFile: string;
    function GetMinLevel: TLogLevel;
    function GetMaxFileSize: Int64;
    function GetSilent: Boolean;
    function GetColorMode: TConsoleColorMode;
    function GetColorScope: TConsoleColorScope;
    function GetUseColors: Boolean;
    function GetErrorMode: TLogErrorMode;
    function GetArchiveLogFiles: Boolean;
    function GetMaxRotateFiles: Integer;
  public
    { Create a logger }
    class function Console: TSimpleLog; static;
    class function FileLog(const AFileName: string): TSimpleLog; static;
    class function Both(const AFileName: string): TSimpleLog; static;

    { Configure it. Each method changes the logger and returns a copy, so assign
      chains back: Log := Log.SetMinLevel(llInfo).SetSilent(False); }
    function SetOutputs(AOutputs: TOutputDestinations): TSimpleLog;
    function SetFile(const AFileName: string): TSimpleLog;
    function SetMinLevel(ALevel: TLogLevel): TSimpleLog;
    function SetMaxFileSize(ASize: Int64): TSimpleLog;
    function SetSilent(ASilent: Boolean): TSimpleLog;
    function SetColorMode(AMode: TConsoleColorMode): TSimpleLog;
    function SetUseColors(AUseColors: Boolean): TSimpleLog;
    function SetColorScope(AScope: TConsoleColorScope): TSimpleLog;
    function SetErrorMode(AMode: TLogErrorMode): TSimpleLog;
    function SetArchiveLogFiles(AArchive: Boolean): TSimpleLog;
    function SetMaxRotateFiles(ACount: Integer): TSimpleLog;

    { Log a message }
    procedure Log(ALevel: TLogLevel; const AMessage: string);
    procedure Debug(const AMessage: string);
    procedure Info(const AMessage: string);
    procedure Warning(const AMessage: string);
    procedure Error(const AMessage: string);
    procedure Fatal(const AMessage: string);

    { Log a formatted message }
    procedure Debug(const AFormat: string; const AArgs: array of const); overload;
    procedure Info(const AFormat: string; const AArgs: array of const); overload;
    procedure Warning(const AFormat: string; const AArgs: array of const); overload;
    procedure Error(const AFormat: string; const AArgs: array of const); overload;
    procedure Fatal(const AFormat: string; const AArgs: array of const); overload;

    { Read the configuration }
    property Outputs: TOutputDestinations read GetOutputs;
    property LogFile: string read GetLogFile;
    property MinLevel: TLogLevel read GetMinLevel;
    property MaxFileSize: Int64 read GetMaxFileSize;
    property Silent: Boolean read GetSilent;
    property ColorMode: TConsoleColorMode read GetColorMode;
    property ColorScope: TConsoleColorScope read GetColorScope;
    property UseColors: Boolean read GetUseColors;
    property ErrorMode: TLogErrorMode read GetErrorMode;
    property ArchiveLogFiles: Boolean read GetArchiveLogFiles;
    property MaxRotateFiles: Integer read GetMaxRotateFiles;
  end;

const
  DEFAULT_MAX_ROTATE_FILES = 10; // zip archives kept unless SetMaxRotateFiles is called
  MAX_ROTATE_FILES = 255;

implementation

uses
  Classes, Zipper
  {$IFDEF WINDOWS}, Windows{$ENDIF}
  {$IFDEF UNIX}, Termio{$ENDIF};

const
  DEFAULT_MAX_FILE_SIZE = 10 * 1024 * 1024; // 10MB
  MIN_MAX_FILE_SIZE = 1024; // 1KB minimum to prevent I/O overload
  DEFAULT_PLAIN_BACKUPS = 1;

  // Quoted colons are literal; unquoted ones follow the user's locale.
  TIMESTAMP_FORMAT = '"["yyyy-mm-dd hh":"nn":"ss.zzz"]"';

  LEVEL_TAGS: array[TLogLevel] of string =
    ('[DEBUG]', '[INFO]', '[WARNING]', '[ERROR]', '[FATAL]');
  LEVEL_TAG_WIDTH = Length('[WARNING]');

var
  GLogLock: TRTLCriticalSection;

procedure EnterLogLock;
begin
  System.EnterCriticalSection(GLogLock);
end;

procedure LeaveLogLock;
begin
  System.LeaveCriticalSection(GLogLock);
end;

{ ---- Console, per platform ------------------------------------------------ }

type
  TColorPart = (cpLine, cpTag);

{$IFDEF WINDOWS}
const
  COLORS: array[TColorPart, TLogLevel] of Word = (
    // gray, white, yellow, red, white on red
    (8, 7, 14, 12, 79),
    // gray, blue, yellow, red, white on red
    (8, 9, 14, 12, 79));

function OutputHandle: THandle;
begin
  Result := THandle(TextRec(Output).Handle);
end;

function OutputIsTerminal: Boolean;
var
  Mode: DWORD;
begin
  Mode := 0;
  Result := (OutputHandle <> INVALID_HANDLE_VALUE) and GetConsoleMode(OutputHandle, Mode);
end;

procedure WriteColored(const AText: string; ALevel: TLogLevel; APart: TColorPart);
var
  Original: TConsoleScreenBufferInfo;
  HaveOriginal: Boolean;
begin
  // Attributes apply immediately, so flush text written before and after them.
  Flush(Output);
  Original := Default(TConsoleScreenBufferInfo);
  HaveOriginal := GetConsoleScreenBufferInfo(OutputHandle, Original);
  SetConsoleTextAttribute(OutputHandle, COLORS[APart, ALevel]);
  try
    Write(AText);
  finally
    Flush(Output);
    if HaveOriginal then
      SetConsoleTextAttribute(OutputHandle, Original.wAttributes);
  end;
end;
{$ELSE}
{$IFDEF UNIX}
const
  COLOR_RESET = #27'[0m';
  COLORS: array[TColorPart, TLogLevel] of string = (
    // gray, default, yellow, red, white on red
    (#27'[90m', #27'[0m', #27'[33m', #27'[31m', #27'[97;41m'),
    // gray, blue, yellow, red, white on red
    (#27'[90m', #27'[34m', #27'[33m', #27'[31m', #27'[97;41m'));

function OutputIsTerminal: Boolean;
begin
  Result := IsATTY(Output) = 1;
end;

procedure WriteColored(const AText: string; ALevel: TLogLevel; APart: TColorPart);
begin
  Write(COLORS[APart, ALevel], AText, COLOR_RESET);
end;
{$ELSE}
function OutputIsTerminal: Boolean;
begin
  Result := False;
end;

procedure WriteColored(const AText: string; ALevel: TLogLevel; APart: TColorPart);
begin
  Write(AText);
end;
{$ENDIF}
{$ENDIF}

{ ---- Factories ------------------------------------------------------------ }

class function TSimpleLog.CreateLogger(AOutputs: TOutputDestinations; const AFileName: string): TSimpleLog;
begin
  Result.FOutputs := AOutputs;
  Result.FLogFile := AFileName;
  Result.FMinLevel := llDebug;
  Result.FMaxFileSize := DEFAULT_MAX_FILE_SIZE;
  Result.FSilent := False;
  Result.FColorMode := ccmAuto;
  Result.FColorScope := ccsLevel;
  Result.FErrorMode := lemSilent;
  Result.FArchiveLogFiles := False;
  Result.FMaxRotateFiles := 0;
end;

class function TSimpleLog.Console: TSimpleLog;
begin
  Result := CreateLogger([odConsole], '');
end;

class function TSimpleLog.FileLog(const AFileName: string): TSimpleLog;
begin
  Result := CreateLogger([odFile], AFileName);
end;

class function TSimpleLog.Both(const AFileName: string): TSimpleLog;
begin
  Result := CreateLogger([odConsole, odFile], AFileName);
end;

{ ---- Configuration -------------------------------------------------------- }

// Setters only assign fields, which cannot raise, so the lock needs no try..finally.

function TSimpleLog.SetOutputs(AOutputs: TOutputDestinations): TSimpleLog;
begin
  EnterLogLock;
  FOutputs := AOutputs;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetFile(const AFileName: string): TSimpleLog;
begin
  EnterLogLock;
  FLogFile := AFileName;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetMinLevel(ALevel: TLogLevel): TSimpleLog;
begin
  EnterLogLock;
  FMinLevel := ALevel;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetMaxFileSize(ASize: Int64): TSimpleLog;
begin
  if ASize < MIN_MAX_FILE_SIZE then
    ASize := MIN_MAX_FILE_SIZE;

  EnterLogLock;
  FMaxFileSize := ASize;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetSilent(ASilent: Boolean): TSimpleLog;
begin
  EnterLogLock;
  FSilent := ASilent;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetColorMode(AMode: TConsoleColorMode): TSimpleLog;
begin
  EnterLogLock;
  FColorMode := AMode;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetUseColors(AUseColors: Boolean): TSimpleLog;
begin
  if AUseColors then
    Result := SetColorMode(ccmAlways)
  else
    Result := SetColorMode(ccmNever);
end;

function TSimpleLog.SetColorScope(AScope: TConsoleColorScope): TSimpleLog;
begin
  EnterLogLock;
  FColorScope := AScope;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetErrorMode(AMode: TLogErrorMode): TSimpleLog;
begin
  EnterLogLock;
  FErrorMode := AMode;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetArchiveLogFiles(AArchive: Boolean): TSimpleLog;
begin
  EnterLogLock;
  FArchiveLogFiles := AArchive;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.SetMaxRotateFiles(ACount: Integer): TSimpleLog;
begin
  if ACount < 1 then
    ACount := 1
  else if ACount > MAX_ROTATE_FILES then
    ACount := MAX_ROTATE_FILES;

  EnterLogLock;
  FMaxRotateFiles := ACount;
  Result := Self;
  LeaveLogLock;
end;

{ ---- Logging -------------------------------------------------------------- }

procedure TSimpleLog.Debug(const AMessage: string);
begin
  Log(llDebug, AMessage);
end;

procedure TSimpleLog.Info(const AMessage: string);
begin
  Log(llInfo, AMessage);
end;

procedure TSimpleLog.Warning(const AMessage: string);
begin
  Log(llWarning, AMessage);
end;

procedure TSimpleLog.Error(const AMessage: string);
begin
  Log(llError, AMessage);
end;

procedure TSimpleLog.Fatal(const AMessage: string);
begin
  Log(llFatal, AMessage);
end;

procedure TSimpleLog.Debug(const AFormat: string; const AArgs: array of const);
begin
  LogFmt(llDebug, AFormat, AArgs);
end;

procedure TSimpleLog.Info(const AFormat: string; const AArgs: array of const);
begin
  LogFmt(llInfo, AFormat, AArgs);
end;

procedure TSimpleLog.Warning(const AFormat: string; const AArgs: array of const);
begin
  LogFmt(llWarning, AFormat, AArgs);
end;

procedure TSimpleLog.Error(const AFormat: string; const AArgs: array of const);
begin
  LogFmt(llError, AFormat, AArgs);
end;

procedure TSimpleLog.Fatal(const AFormat: string; const AArgs: array of const);
begin
  LogFmt(llFatal, AFormat, AArgs);
end;

procedure TSimpleLog.Log(ALevel: TLogLevel; const AMessage: string);
begin
  EnterLogLock;
  try
    if ShouldLog(ALevel) then
      WriteLogEntry(ALevel, AMessage);
  finally
    LeaveLogLock;
  end;
end;

procedure TSimpleLog.LogFmt(ALevel: TLogLevel; const AFormat: string; const AArgs: array of const);
begin
  EnterLogLock;
  try
    if ShouldLog(ALevel) then
      WriteLogEntry(ALevel, Format(AFormat, AArgs));
  finally
    LeaveLogLock;
  end;
end;

function TSimpleLog.ShouldLog(ALevel: TLogLevel): Boolean;
begin
  Result := (not FSilent) and (ALevel >= FMinLevel);
end;

procedure TSimpleLog.WriteLogEntry(ALevel: TLogLevel; const AMessage: string);
var
  Timestamp: string;
begin
  Timestamp := FormatDateTime(TIMESTAMP_FORMAT, Now);

  if odConsole in FOutputs then
    WriteToConsole(ALevel, Timestamp, AMessage);

  if odFile in FOutputs then
    WriteToFile(Timestamp + ' ' + LEVEL_TAGS[ALevel] + ' ' + AMessage);
end;

{ ---- Console output ------------------------------------------------------- }

function TSimpleLog.ShouldStyleConsole: Boolean;
begin
  case FColorMode of
    ccmAlways: Result := True;
    ccmNever: Result := False;
  else
    // https://no-color.org: any non-empty value disables color.
    Result := OutputIsTerminal and (SysUtils.GetEnvironmentVariable('NO_COLOR') = '');
  end;
end;

{ Plain lines match the log file exactly. Styled lines add color and pad the
  level tag so that messages line up. }
procedure TSimpleLog.WriteToConsole(ALevel: TLogLevel; const ATimestamp, AMessage: string);
var
  Tag: string;
  Padding: string;
begin
  // Windows GUI applications have no console; their Output is closed.
  if TextRec(Output).Mode = fmClosed then
    Exit;

  Tag := LEVEL_TAGS[ALevel];
  if not ShouldStyleConsole then
  begin
    WriteLn(ATimestamp, ' ', Tag, ' ', AMessage);
    Exit;
  end;

  Padding := StringOfChar(' ', LEVEL_TAG_WIDTH - Length(Tag) + 1);
  if FColorScope = ccsLine then
    WriteColored(ATimestamp + ' ' + Tag + Padding + AMessage, ALevel, cpLine)
  else
  begin
    Write(ATimestamp, ' ');
    WriteColored(Tag, ALevel, cpTag);
    Write(Padding, AMessage);
  end;
  WriteLn;
end;

{ ---- File output ---------------------------------------------------------- }

procedure TSimpleLog.WriteToFile(const ALine: string);
var
  Stream: TFileStream;
  Directory: string;
  Text: string;

  function OpenLogFile: TFileStream;
  begin
    if FileExists(FLogFile) then
      Result := TFileStream.Create(FLogFile, fmOpenReadWrite or fmShareDenyNone)
    else
      Result := TFileStream.Create(FLogFile, fmCreate);
  end;

begin
  if FLogFile = '' then
  begin
    HandleError('Unable to write log file', 'the log file name is empty');
    Exit;
  end;

  try
    Directory := ExtractFilePath(FLogFile);
    if (Directory <> '') and not ForceDirectories(Directory) then
    begin
      HandleError('Unable to create log directory', Directory);
      Exit;
    end;

    Stream := OpenLogFile;
    try
      if Stream.Size >= FMaxFileSize then
      begin
        FreeAndNil(Stream); // an open file cannot be renamed on Windows
        RotateLogFile;
        Stream := OpenLogFile;
      end;

      Text := ALine + LineEnding;
      Stream.Seek(0, soEnd);
      Stream.WriteBuffer(Text[1], Length(Text));
    finally
      Stream.Free;
    end;
  except
    on E: ESimpleLogError do
      raise;
    on E: Exception do
      HandleError('Unable to write log file', E.Message);
  end;
end;

procedure TSimpleLog.HandleError(const AOperation, ADetails: string);
begin
  if FErrorMode = lemRaise then
    raise ESimpleLogError.CreateFmt('%s "%s": %s', [AOperation, FLogFile, ADetails]);
end;

{ ---- Rotation --------------------------------------------------------------

  Backups are numbered newest first: app.log.1, app.log.2, ... With archiving
  they are app.log.1.zip, app.log.2.zip, ...

    1. Stage    app.log -> app.log.archive.tmp
    2. Shift    .1 -> .2 -> .3; a full set moves its oldest to app.log.expired.tmp
    3. Store    staged log -> .1 (moved, or zipped)
    4. Clean up staged log and expired backup

  Nothing is deleted before step 4. If steps 1 to 3 fail, files move back. }

procedure TSimpleLog.RotateLogFile;
var
  StagedLog: string;
  ErrorText: string;
begin
  // A staged log that already exists was left by an interrupted run: store it
  // now, and rotate the active log on a later write.
  StagedLog := FLogFile + '.archive.tmp';
  if not FileExists(StagedLog) and not RenameFile(FLogFile, StagedLog) then
  begin
    HandleError('Unable to rotate log file',
      'the active log could not be renamed; logging will continue in the active file');
    Exit;
  end;

  if not StoreNewestBackup(StagedLog, ErrorText) then
  begin
    if not FileExists(FLogFile) and not RenameFile(StagedLog, FLogFile) then
      ErrorText := ErrorText + '; the log remains in ' + StagedLog;
    HandleError('Unable to rotate log file',
      ErrorText + '; logging will continue in the active file');
    Exit;
  end;

  if FileExists(StagedLog) and not SysUtils.DeleteFile(StagedLog) then
    HandleError('Unable to finish log rotation',
      'the archived log could not be removed; it will be archived again on the next rotation');

  if FileExists(ExpiredBackupFileName) and not SysUtils.DeleteFile(ExpiredBackupFileName) then
    HandleError('Unable to finish log rotation',
      'the oldest backup could not be removed; rotation will retry next time');
end;

{ Puts AStagedLog in slot 1. On failure, existing backups are moved back. }
function TSimpleLog.StoreNewestBackup(const AStagedLog: string; out AErrorText: string): Boolean;
var
  FreeSlot: Integer;
begin
  // Shifting is cheap, so do it first: a locked backup fails before any zipping.
  Result := ShiftBackups(FreeSlot);
  if not Result then
  begin
    AErrorText := 'an existing backup could not be moved';
    Exit;
  end;

  Result := MoveOrZip(AStagedLog, BackupFileName(1), AErrorText);
  if not Result then
    UndoShiftBackups(1, FreeSlot);
end;

{ Empties slot 1 by moving backups up into the first free slot. }
function TSimpleLog.ShiftBackups(out AFreeSlot: Integer): Boolean;
var
  i: Integer;
begin
  Result := False;

  AFreeSlot := 1;
  while (AFreeSlot < BackupLimit) and FileExists(BackupFileName(AFreeSlot)) do
    Inc(AFreeSlot);

  // Left behind only if the oldest backup could not be deleted last time.
  if FileExists(ExpiredBackupFileName) and not SysUtils.DeleteFile(ExpiredBackupFileName) then
    Exit;

  // Every slot is taken: set the oldest aside so it can still be brought back.
  if FileExists(BackupFileName(AFreeSlot)) and
    not RenameFile(BackupFileName(AFreeSlot), ExpiredBackupFileName) then
    Exit;

  for i := AFreeSlot - 1 downto 1 do
    if not RenameFile(BackupFileName(i), BackupFileName(i + 1)) then
    begin
      UndoShiftBackups(i + 1, AFreeSlot);
      Exit;
    end;

  Result := True;
end;

{ Moves backups AFirst + 1 .. AFreeSlot back down by one. }
procedure TSimpleLog.UndoShiftBackups(AFirst, AFreeSlot: Integer);
var
  i: Integer;
begin
  for i := AFirst to AFreeSlot - 1 do
    RenameFile(BackupFileName(i + 1), BackupFileName(i));

  if FileExists(ExpiredBackupFileName) then
    RenameFile(ExpiredBackupFileName, BackupFileName(AFreeSlot));
end;

function TSimpleLog.MoveOrZip(const AStagedLog, ABackupFileName: string; out AErrorText: string): Boolean;
var
  TemporaryZip: string;
  LogZipper: TZipper;
begin
  Result := False;
  AErrorText := 'the new backup could not be moved into place';

  if not FArchiveLogFiles then
  begin
    Result := RenameFile(AStagedLog, ABackupFileName);
    Exit;
  end;

  // Zip to a temporary name so a half-written archive is never left in a slot.
  TemporaryZip := FLogFile + '.zip.tmp';
  try
    LogZipper := TZipper.Create;
    try
      LogZipper.FileName := TemporaryZip;
      LogZipper.UseLanguageEncoding := True; // store UTF-8 entry names
      LogZipper.Entries.AddFileEntry(AStagedLog, ExtractFileName(FLogFile));
      LogZipper.ZipAllFiles;
    finally
      LogZipper.Free;
    end;
    Result := RenameFile(TemporaryZip, ABackupFileName);
  except
    on E: Exception do
      AErrorText := E.Message;
  end;

  if not Result then
    SysUtils.DeleteFile(TemporaryZip);
end;

function TSimpleLog.BackupLimit: Integer;
begin
  if FMaxRotateFiles > 0 then
    Result := FMaxRotateFiles
  else if FArchiveLogFiles then
    Result := DEFAULT_MAX_ROTATE_FILES
  else
    Result := DEFAULT_PLAIN_BACKUPS;
end;

function TSimpleLog.BackupFileName(AIndex: Integer): string;
begin
  Result := FLogFile + '.' + IntToStr(AIndex);
  if FArchiveLogFiles then
    Result := Result + '.zip';
end;

function TSimpleLog.ExpiredBackupFileName: string;
begin
  Result := FLogFile + '.expired.tmp';
end;

{ ---- Property readers ----------------------------------------------------- }

{ A copy of the logger taken under the lock. }
function TSimpleLog.Snapshot: TSimpleLog;
begin
  EnterLogLock;
  Result := Self;
  LeaveLogLock;
end;

function TSimpleLog.GetOutputs: TOutputDestinations;
begin
  Result := Snapshot.FOutputs;
end;

function TSimpleLog.GetLogFile: string;
begin
  Result := Snapshot.FLogFile;
end;

function TSimpleLog.GetMinLevel: TLogLevel;
begin
  Result := Snapshot.FMinLevel;
end;

function TSimpleLog.GetMaxFileSize: Int64;
begin
  Result := Snapshot.FMaxFileSize;
end;

function TSimpleLog.GetSilent: Boolean;
begin
  Result := Snapshot.FSilent;
end;

function TSimpleLog.GetColorMode: TConsoleColorMode;
begin
  Result := Snapshot.FColorMode;
end;

function TSimpleLog.GetColorScope: TConsoleColorScope;
begin
  Result := Snapshot.FColorScope;
end;

function TSimpleLog.GetUseColors: Boolean;
begin
  Result := Snapshot.FColorMode <> ccmNever;
end;

function TSimpleLog.GetErrorMode: TLogErrorMode;
begin
  Result := Snapshot.FErrorMode;
end;

function TSimpleLog.GetArchiveLogFiles: Boolean;
begin
  Result := Snapshot.FArchiveLogFiles;
end;

function TSimpleLog.GetMaxRotateFiles: Integer;
begin
  Result := Snapshot.BackupLimit;
end;

initialization
  GLogLock := Default(TRTLCriticalSection);
  System.InitCriticalSection(GLogLock);

finalization
  System.DoneCriticalSection(GLogLock);

end.
