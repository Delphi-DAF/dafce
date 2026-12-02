unit RunOptions.Feat;

// Lo que aplica una ejecución sale de sus argumentos y de lo que alguien escribió en MiniSpec.ini,
// nunca de lo que pidió otra ejecución: un filtro, un dry-run o una pausa que se arrastran cambian
// el resultado de las siguientes sin que nadie los pida. El .ini se prueba en una carpeta temporal,
// porque el de verdad está junto al ejecutable.

interface

implementation

uses
  System.SysUtils,
  System.IOUtils,
  System.IniFiles,
  Daf.MiniSpec,
  Daf.MiniSpec.Types;

type
  /// Un TMiniSpec que lee los argumentos y el .ini que se le dan, no los del proceso.
  TArgsMiniSpec = class(TMiniSpec)
  public
    procedure Parse(const Args: TArray<string>; const ConfigFile: string);
  end;

  TRunOptionsWorld = class
  strict private
    FFolder: string;
    FLater: TArgsMiniSpec;
  public
    constructor Create;
    destructor Destroy; override;
    function ConfigFile: string;
    /// Una ejecución que lee el .ini de la carpeta, y lo crea si no está.
    function NewRun(const Args: TArray<string>): TArgsMiniSpec;
    /// La ejecución que se observa.
    property Later: TArgsMiniSpec read FLater write FLater;
  end;

procedure TArgsMiniSpec.Parse(const Args: TArray<string>; const ConfigFile: string);
begin
  ParseArgs(Args, ConfigFile);
end;

constructor TRunOptionsWorld.Create;
begin
  inherited;
  FFolder := TPath.Combine(TPath.GetTempPath, 'RunOptions-' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FFolder);
end;

destructor TRunOptionsWorld.Destroy;
begin
  FLater.Free;
  if TDirectory.Exists(FFolder) then
    TDirectory.Delete(FFolder, True);
  inherited;
end;

function TRunOptionsWorld.ConfigFile: string;
begin
  Result := TPath.Combine(FFolder, 'MiniSpec.ini');
end;

function TRunOptionsWorld.NewRun(const Args: TArray<string>): TArgsMiniSpec;
begin
  Result := TArgsMiniSpec.Create;
  Result.Parse(Args, ConfigFile);
end;

/// La primera ejecución en la carpeta: crea el .ini y se descarta.
procedure FirstRun(W: TRunOptionsWorld; const Args: TArray<string>);
begin
  W.NewRun(Args).Free;
  CheckGiven(FileExists(W.ConfigFile)).ToBeTrue;
end;

function IniValue(W: TRunOptionsWorld; const Section, Key: string): string;
begin
  var Ini := TMemIniFile.Create(W.ConfigFile);
  try
    Result := Ini.ReadString(Section, Key, '(none)');
  finally
    Ini.Free;
  end;
end;

initialization

Feature('''
The options a run applies @run-options

  As whoever launches the specs, a person or an agent
  I want a run to apply only the options it is given or that someone wrote in MiniSpec.ini
  So a run without -f is never a partial run that nobody asked for
''')

.UseWorld<TRunOptionsWorld>

.Rule('The MiniSpec.ini that the first run creates holds the defaults, not what that run asked for')

  .Scenario('A filter of the first run does not carry over')
    .Given('a first run with -f @unit created MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        FirstRun(W, ['-f', '@unit']);
      end)
    .When('a later run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the later run has no filter', procedure(W: TRunOptionsWorld)
      begin
        Expect(Format('filter: [%s]', [W.Later.Tags])).ToEqual('filter: []');
      end)

  .Scenario('A dry run of the first run does not carry over')
    .Given('a first run with --dry-run created MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        FirstRun(W, ['--dry-run']);
      end)
    .When('a later run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the later run is not a dry run', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Later.DryRun).ToBeFalse;
      end)

  .Scenario('A pause of the first run does not carry over')
    .Given('a first run with --pause created MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        FirstRun(W, ['--pause']);
      end)
    .When('a later run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the later run does not pause', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Later.Pause).ToBeFalse;
      end)

  .Scenario('A reporter of the first run does not carry over')
    .Given('a first run with -r junit:output=results.xml created MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        FirstRun(W, ['-r', 'junit:output=results.xml']);
      end)
    .When('a later run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('MiniSpec.ini names the console as its only reporter, with no options for junit', procedure(W: TRunOptionsWorld)
      begin
        Expect(Format('reporters: %s; junit output: %s',
          [IniValue(W, 'minispec', 'reporters'), IniValue(W, 'reporter.junit', 'output')]))
          .ToEqual('reporters: console; junit output: (none)');
      end)

  // El .ini se crea antes de aplicar los argumentos, así que lo de arriba no llega a SaveToFile. Lo
  // que el programa fija en código sí llega, y se quedaría en el .ini aunque el código cambie.
  .Scenario('A filter, a dry run or a pause set in code does not carry over')
    .Given('a first run whose program sets the filter @unit, a dry run and a pause in code created MiniSpec.ini',
      procedure(W: TRunOptionsWorld)
      begin
        var First := TArgsMiniSpec.Create;
        try
          First.Tags('@unit');
          First.DryRun(True);
          First.Pause(True);
          First.Parse([], W.ConfigFile);
        finally
          First.Free;
        end;
        CheckGiven(FileExists(W.ConfigFile)).ToBeTrue;
      end)
    .When('a later run reads it, with no arguments and nothing set in code', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the later run has no filter, is not a dry run and does not pause', procedure(W: TRunOptionsWorld)
      begin
        Expect(Format('filter: [%s], dry run: %s, pause: %s',
          [W.Later.Tags, BoolToStr(W.Later.DryRun, True), BoolToStr(W.Later.Pause, True)]))
          .ToEqual('filter: [], dry run: False, pause: False');
      end)

.Rule('What someone writes in MiniSpec.ini applies to every run')

  // Separa el arreglo de su caricatura: no leer el filtro del .ini pasaría la regla de arriba, y no esta.
  .Scenario('A filter written in MiniSpec.ini applies to a run without -f')
    .Given('a MiniSpec.ini in which someone wrote filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        TFile.WriteAllText(W.ConfigFile, '[minispec]' + sLineBreak + 'filter=@unit' + sLineBreak);
      end)
    .When('a run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the run filters by @unit', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Later.Tags).ToEqual('@unit');
      end)

;

end.
