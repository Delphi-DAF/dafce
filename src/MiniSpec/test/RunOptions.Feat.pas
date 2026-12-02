unit RunOptions.Feat;

// Lo que aplica una ejecución sale de sus argumentos y de lo que alguien escribió en MiniSpec.ini,
// nunca de lo que pidió otra ejecución: un filtro, un dry-run o una pausa que se arrastran cambian
// el resultado de las siguientes sin que nadie los pida, y una ejecución parcial se lee igual que
// una completa. Por eso una ejecución lee el .ini y no lo escribe nunca: lo escribe --init, que se
// pide. El .ini se prueba en una carpeta temporal, porque el de verdad está junto al ejecutable.

interface

implementation

uses
  System.SysUtils,
  System.IOUtils,
  System.IniFiles,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.Console;

type
  /// Un TMiniSpec que lee los argumentos y el .ini que se le dan, no los del proceso.
  TArgsMiniSpec = class(TMiniSpec)
  public
    procedure Parse(const Args: TArray<string>; const ConfigFile: string);
    function Init(const ConfigFile: string): Boolean;
  end;

  /// El informe de consola tal cual, sin pasar por la consola.
  TCapturedConsole = class(TConsoleReporter)
  strict private
    FText: TStringBuilder;
  protected
    procedure Emit(const Text: string); override;
  public
    constructor Create;
    destructor Destroy; override;
    function Text: string;
  end;

  TPlainWorld = class
  end;

  TRunOptionsWorld = class
  strict private
    FFolder: string;
    FLater: TArgsMiniSpec;
    FRun: TSpecRun;
    FConsole: TCapturedConsole;
  public
    InitWrote: Boolean;
    constructor Create;
    destructor Destroy; override;
    function ConfigFile: string;
    /// Una ejecución que lee el .ini de la carpeta, si lo hay.
    function NewRun(const Args: TArray<string>): TArgsMiniSpec;
    /// La ejecución que se observa.
    property Later: TArgsMiniSpec read FLater write FLater;
    /// Una ejecución anidada con el informe de consola capturado.
    property Run: TSpecRun read FRun;
    property Console: TCapturedConsole read FConsole;
  end;

procedure TArgsMiniSpec.Parse(const Args: TArray<string>; const ConfigFile: string);
begin
  ParseArgs(Args, ConfigFile);
end;

function TArgsMiniSpec.Init(const ConfigFile: string): Boolean;
begin
  Result := InitConfig(ConfigFile);
end;

constructor TCapturedConsole.Create;
begin
  inherited Create;
  FText := TStringBuilder.Create;
end;

destructor TCapturedConsole.Destroy;
begin
  FText.Free;
  inherited;
end;

procedure TCapturedConsole.Emit(const Text: string);
begin
  FText.Append(Text);
end;

function TCapturedConsole.Text: string;
begin
  Result := FText.ToString;
end;

constructor TRunOptionsWorld.Create;
begin
  inherited;
  FFolder := TPath.Combine(TPath.GetTempPath, 'RunOptions-' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FFolder);
  FRun := TSpecRun.Create('Nested');
  FConsole := TCapturedConsole.Create;
  FRun.AddListener(FConsole);
end;

destructor TRunOptionsWorld.Destroy;
begin
  FLater.Free;
  FRun.Free;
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

function ConfigFileState(W: TRunOptionsWorld): string;
begin
  if FileExists(W.ConfigFile) then
    Result := 'there is a MiniSpec.ini'
  else
    Result := 'there is no MiniSpec.ini';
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
  I want a run to apply only the options it is given or that someone wrote in MiniSpec.ini, and to say which filter it applies
  So a run without -f is never a partial run that reads as a whole one
''')

.UseWorld<TRunOptionsWorld>

.Rule('A run reads MiniSpec.ini, and never writes it')

  .Scenario('A run leaves no MiniSpec.ini behind')
    .Given('a folder with no MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        CheckGiven(ConfigFileState(W)).ToEqual('there is no MiniSpec.ini');
      end)
    .When('a run parses -f @unit --dry-run --pause -r junit:output=results.xml', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun(['-f', '@unit', '--dry-run', '--pause', '-r', 'junit:output=results.xml']);
      end)
    .&Then('the folder still has no MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        Expect(ConfigFileState(W)).ToEqual('there is no MiniSpec.ini');
      end)

  // El síntoma, además del mecanismo: si algo vuelve a guardar las opciones de una ejecución, por
  // la vía que sea, es esto lo que se nota.
  .Scenario('Nothing a run asks for carries over to the next')
    .Given('a first run with -f @unit --dry-run --pause, in a folder with no MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        W.NewRun(['-f', '@unit', '--dry-run', '--pause']).Free;
      end)
    .When('a later run parses no arguments', procedure(W: TRunOptionsWorld)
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

.Rule('--init writes MiniSpec.ini with every option, and never overwrites one')

  .Scenario('Init writes the defaults, and every other option commented out')
    .Given('a folder with no MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        CheckGiven(ConfigFileState(W)).ToEqual('there is no MiniSpec.ini');
      end)
    .When('init writes MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        var Run := TArgsMiniSpec.Create;
        try
          W.InitWrote := Run.Init(W.ConfigFile);
        finally
          Run.Free;
        end;
      end)
    .&Then('the file reads as the defaults: the console as reporter, and no filter, pause or dry run',
      procedure(W: TRunOptionsWorld)
      begin
        Expect(Format('reporters: %s; filter: %s; pause: %s; dry-run: %s',
          [IniValue(W, 'minispec', 'reporters'), IniValue(W, 'minispec', 'filter'),
           IniValue(W, 'minispec', 'pause'), IniValue(W, 'minispec', 'dry-run')]))
          .ToEqual('reporters: console; filter: (none); pause: (none); dry-run: (none)');
      end)
    // La plantilla es para descubrir lo que se puede configurar: cada opción tiene que estar escrita.
    .&And('it names every option, and a reporter section', procedure(W: TRunOptionsWorld)
      begin
        var Text := TFile.ReadAllText(W.ConfigFile);
        var Missing := '';
        for var Option in TArray<string>.Create(';filter=', ';pause=', ';dry-run=', ';[reporter.') do
          if not Text.Contains(Option) then
            Missing := Missing + ' ' + Option;
        Expect(Format('missing:[%s]', [Missing.Trim])).ToEqual('missing:[]');
      end)

  .Scenario('Init leaves alone a MiniSpec.ini that exists')
    .Given('a MiniSpec.ini in which someone wrote filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        TFile.WriteAllText(W.ConfigFile, '[minispec]' + sLineBreak + 'filter=@unit' + sLineBreak);
      end)
    .When('init is asked to write MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        var Run := TArgsMiniSpec.Create;
        try
          W.InitWrote := Run.Init(W.ConfigFile);
        finally
          Run.Free;
        end;
      end)
    .&Then('it does not write, and the file still says filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        Expect(Format('wrote: %s; filter: %s', [BoolToStr(W.InitWrote, True), IniValue(W, 'minispec', 'filter')]))
          .ToEqual('wrote: False; filter: @unit');
      end)

.Rule('The console report says which filter the run applies')

  .Scenario('A filtered run names its filter')
    .Given('a run with the filter @unit', procedure(W: TRunOptionsWorld)
      begin
        Feature('Something to run', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Scenario('It is tagged @unit')
            .When('it runs', procedure(P: TPlainWorld) begin end);
        W.Run.Options.Filter := '@unit';
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report says Filter: @unit', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Console.Text).ToContain('Filter: @unit');
      end)

  .Scenario('A run without a filter names none')
    .Given('a run with no filter', procedure(W: TRunOptionsWorld)
      begin
        Feature('Something to run', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Scenario('It runs')
            .When('it runs', procedure(P: TPlainWorld) begin end);
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report has no Filter line', procedure(W: TRunOptionsWorld)
      begin
        var Shown := 'no Filter line';
        if W.Console.Text.Contains('Filter:') then
          Shown := 'a Filter line';
        Expect(Shown).ToEqual('no Filter line');
      end)

;

end.
