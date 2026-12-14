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
  Daf.MiniSpec.Filter,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.Console;

type
  /// Un TMiniSpec que lee los argumentos y el .ini que se le dan, no los del proceso.
  TArgsMiniSpec = class(TMiniSpec)
  public
    procedure Parse(const Args: TArray<string>; const ConfigFile: string);
    function Init(const ConfigFile: string): Boolean;
    /// El filtro con el que Run elige los escenarios.
    function Filter: string;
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

  /// Los escenarios que ejecutó la ejecución anidada, en orden. Es de clase porque el World de la
  /// ejecución anidada ya no existe cuando se lee.
  TRanTrace = class
  public
    class var Text: string;
    class procedure Note(const What: string); static;
  end;

  TPlainWorld = class
  end;

  TRunOptionsWorld = class
  strict private
    FFolder: string;
    FLater: TArgsMiniSpec;
    FRun: TSpecRun;
    FConsole: TCapturedConsole;
    FSpecFilter: TSpecFilter;
  public
    InitWrote: Boolean;
    Ran: string;
    /// La fila: un argumento que la ejecución no conoce.
    Argument: string;
    constructor Create;
    destructor Destroy; override;
    function ConfigFile: string;
    /// Una ejecución que lee el .ini de la carpeta, si lo hay.
    function NewRun(const Args: TArray<string>): TArgsMiniSpec;
    /// Ejecuta la ejecución anidada con los escenarios que deja Filter, como hace Run con el suyo.
    procedure ExecuteWith(const Filter: string);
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

function TArgsMiniSpec.Filter: string;
begin
  Result := EffectiveFilter;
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

class procedure TRanTrace.Note(const What: string);
begin
  if Text <> '' then
    Text := Text + ' | ';
  Text := Text + What;
end;

constructor TRunOptionsWorld.Create;
begin
  inherited;
  FFolder := TPath.Combine(TPath.GetTempPath, 'RunOptions-' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FFolder);
  FRun := TSpecRun.Create('Nested');
  FConsole := TCapturedConsole.Create;
  FRun.AddListener(FConsole);
  TRanTrace.Text := '';
end;

destructor TRunOptionsWorld.Destroy;
begin
  FLater.Free;
  FRun.Free;
  FSpecFilter.Free;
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

procedure TRunOptionsWorld.ExecuteWith(const Filter: string);
begin
  FSpecFilter := TSpecFilter.Parse(Filter);
  FRun.Options.SpecMatcher := function(const Scenario: IScenario): Boolean
    begin
      Result := FSpecFilter.Matches(TSpecFilterContext.FromScenario(Scenario));
    end;
  FRun.Execute;
  Ran := TRanTrace.Text;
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

procedure WriteConfig(W: TRunOptionsWorld; const Line: string);
begin
  TFile.WriteAllText(W.ConfigFile, '[minispec]' + sLineBreak + Line + sLineBreak);
end;

/// Un escenario por combinación de etiquetas, para ver cuáles deja el filtro.
procedure DeclareTaggedScenarios(W: TRunOptionsWorld);
begin
  Feature('Tagged scenarios', W.Run.Suite)
    .UseWorld<TPlainWorld>
    .Scenario('unit @unit')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          TRanTrace.Note('unit');
        end)
    .Scenario('unit slow @unit @slow')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          TRanTrace.Note('unit slow');
        end)
    .Scenario('other @other')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          TRanTrace.Note('other');
        end)
    .Scenario('skipped @skip')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          TRanTrace.Note('skipped');
        end);
end;

procedure DeclareOneScenario(W: TRunOptionsWorld);
begin
  Feature('Something to run', W.Run.Suite)
    .UseWorld<TPlainWorld>
    .Scenario('It runs')
      .When('it runs', procedure(P: TPlainWorld) begin end);
end;

/// Las líneas del informe de consola que nombran un filtro, o '(none)'.
function FilterLines(W: TRunOptionsWorld): string;
begin
  Result := '';
  for var Line in W.Console.Text.Split([sLineBreak, #10]) do
    if Line.Contains('ilter: ') then
    begin
      if Result <> '' then
        Result := Result + ' / ';
      Result := Result + Line.Trim;
    end;
  if Result = '' then
    Result := '(none)';
end;

/// Las líneas de aviso del informe de consola, o '(none)'.
function WarningLines(W: TRunOptionsWorld): string;
begin
  Result := '';
  for var Line in W.Console.Text.Split([sLineBreak, #10]) do
    if Line.Trim.StartsWith('WARNING:') then
    begin
      if Result <> '' then
        Result := Result + ' / ';
      Result := Result + Line.Trim;
    end;
  if Result = '' then
    Result := '(none)';
end;

initialization

Feature('''
The options a run applies @run-options

  As whoever launches the specs, a person or an agent
  I want a run to apply only the options it is given or that someone wrote in MiniSpec.ini, to refuse the ones it does not know, and to say which filters it applies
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

// Ignorarlo da una ejecución completa que se lee como la pedida: una opción que no existe, una mal
// escrita o un filtro al que le falta su -f. Una fila por cada una de esas tres formas.
.Rule('An argument the run does not know is an error, and the run does not go on without it')

  .ScenarioOutline('A run given <Argument> fails, and names it')
    .Given('a folder with no MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        CheckGiven(ConfigFileState(W)).ToEqual('there is no MiniSpec.ini');
      end)
    .When('a run parses <Argument>', procedure(W: TRunOptionsWorld)
      begin
        // Del World antes de parsear: si Parse lanza, el World lo libera igual.
        W.Later := TArgsMiniSpec.Create;
        W.Later.Parse([W.Argument], W.ConfigFile);
      end)
    .&Then('it raises an error that names <Argument>, and points to --help', procedure(W: TRunOptionsWorld)
      begin
        ExpectException(Raised).ToHaveMessage(
          Format('Unknown option: %s. Use --help to see the options.', [W.Argument]));
      end)
    .Examples(
      [['Argument'],
       ['--no-config'],
       ['--dryrun'],
       ['@unit']])

.Rule('What someone writes in MiniSpec.ini applies to every run')

  // Separa el arreglo de su caricatura: no leer el filtro del .ini pasaría la regla de arriba, y no esta.
  .Scenario('A filter written in MiniSpec.ini applies to a run without -f')
    .Given('a MiniSpec.ini in which someone wrote filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'filter=@unit');
      end)
    .When('a run reads it, with no arguments', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
      end)
    .&Then('the run filters by @unit', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Later.Tags).ToEqual('@unit');
      end)

// Un filtro del .ini que -f sustituye deja de aplicarse justo cuando alguien filtra; uno que -f
// estrecha sigue aplicándose. El escenario marcado @skip comprueba que componerlos no se lleva
// la exclusión que MiniSpec aplica siempre.
.Rule('A base-filter written in MiniSpec.ini applies to every run, and -f narrows it')

  .Scenario('A run without -f runs what the base-filter keeps')
    .Given('a MiniSpec.ini with base-filter=~@slow, and scenarios tagged @unit, @unit @slow, @other and @skip',
      procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'base-filter=~@slow');
        DeclareTaggedScenarios(W);
      end)
    .When('a run with no arguments executes them', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun([]);
        W.ExecuteWith(W.Later.Filter);
      end)
    .&Then('the ones tagged @unit and @other ran', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Ran).ToEqual('unit | other');
      end)

  .Scenario('A run with -f runs only what both filters keep')
    .Given('a MiniSpec.ini with base-filter=~@slow, and scenarios tagged @unit, @unit @slow, @other and @skip',
      procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'base-filter=~@slow');
        DeclareTaggedScenarios(W);
      end)
    .When('a run with -f @unit executes them', procedure(W: TRunOptionsWorld)
      begin
        W.Later := W.NewRun(['-f', '@unit']);
        W.ExecuteWith(W.Later.Filter);
      end)
    .&Then('only the one tagged @unit ran', procedure(W: TRunOptionsWorld)
      begin
        Expect(W.Ran).ToEqual('unit');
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
        Expect(Format('reporters: %s; base-filter: %s; filter: %s; pause: %s; dry-run: %s',
          [IniValue(W, 'minispec', 'reporters'), IniValue(W, 'minispec', 'base-filter'),
           IniValue(W, 'minispec', 'filter'), IniValue(W, 'minispec', 'pause'),
           IniValue(W, 'minispec', 'dry-run')]))
          .ToEqual('reporters: console; base-filter: (none); filter: (none); pause: (none); dry-run: (none)');
      end)
    // La plantilla es para descubrir lo que se puede configurar: cada opción tiene que estar escrita.
    .&And('it names every option, and a reporter section', procedure(W: TRunOptionsWorld)
      begin
        var Text := TFile.ReadAllText(W.ConfigFile);
        var Missing := '';
        for var Option in TArray<string>.Create(';base-filter=', ';pause=', ';dry-run=', ';[reporter.') do
          if not Text.Contains(Option) then
            Missing := Missing + ' ' + Option;
        Expect(Format('missing:[%s]', [Missing.Trim])).ToEqual('missing:[]');
      end)

  .Scenario('Init leaves alone a MiniSpec.ini that exists')
    .Given('a MiniSpec.ini in which someone wrote filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'filter=@unit');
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

.Rule('The console report names the filters the run applies, and which come from MiniSpec.ini')

  .Scenario('A filtered run names its filter')
    .Given('a run with the filter @unit', procedure(W: TRunOptionsWorld)
      begin
        DeclareOneScenario(W);
        W.Run.Options.Filter := '@unit';
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report says Filter: @unit, and nothing else about filters', procedure(W: TRunOptionsWorld)
      begin
        Expect(FilterLines(W)).ToEqual('Filter: @unit');
      end)

  .Scenario('A run names the base-filter of MiniSpec.ini')
    .Given('a run that read a MiniSpec.ini with base-filter=~@slow', procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'base-filter=~@slow');
        DeclareOneScenario(W);
        W.Run.Options.LoadFromFile(W.ConfigFile);
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report says Base filter: ~@slow, and that it comes from MiniSpec.ini',
      procedure(W: TRunOptionsWorld)
      begin
        Expect(FilterLines(W)).ToEqual('Base filter: ~@slow (MiniSpec.ini)');
      end)
    .&And('it warns of nothing', procedure(W: TRunOptionsWorld)
      begin
        Expect(WarningLines(W)).ToEqual('(none)');
      end)

  .Scenario('A run names the filter of MiniSpec.ini as such')
    .Given('a run that read a MiniSpec.ini with filter=@unit', procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'filter=@unit');
        DeclareOneScenario(W);
        W.Run.Options.LoadFromFile(W.ConfigFile);
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report says Filter: @unit, and that it comes from MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        Expect(FilterLines(W)).ToEqual('Filter: @unit (MiniSpec.ini)');
      end)
    // Antes de la 2.2.0, la primera ejecución guardaba su -f en filter: uno que sigue aplicándose puede
    // ser ese, que nadie pidió.
    .&And('it warns that filter in MiniSpec.ini is deprecated, and to use base-filter', procedure(W: TRunOptionsWorld)
      begin
        Expect(WarningLines(W)).ToEqual(
          'WARNING: filter in MiniSpec.ini is deprecated: -f replaces it. Use base-filter, which -f narrows.');
      end)

  // Separa el origen de su caricatura: anotar «(MiniSpec.ini)» en cuanto el .ini trae un filtro
  // pasaría el escenario de arriba, y diría de dónde viene un filtro que ya no viene de ahí.
  .Scenario('A filter that replaces the one of MiniSpec.ini does not name it')
    .Given('a run that read a MiniSpec.ini with filter=@unit, and was then given the filter @fast',
      procedure(W: TRunOptionsWorld)
      begin
        WriteConfig(W, 'filter=@unit');
        DeclareOneScenario(W);
        W.Run.Options.LoadFromFile(W.ConfigFile);
        W.Run.Options.Filter := '@fast';
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report says Filter: @fast, and nothing about MiniSpec.ini', procedure(W: TRunOptionsWorld)
      begin
        Expect(FilterLines(W)).ToEqual('Filter: @fast');
      end)
    // Un filter del .ini que -f sustituye no se aplica: avisar en cada ejecución filtrada sería ruido.
    .&And('it warns of nothing', procedure(W: TRunOptionsWorld)
      begin
        Expect(WarningLines(W)).ToEqual('(none)');
      end)

  .Scenario('A run without a filter names none')
    .Given('a run with no filter', procedure(W: TRunOptionsWorld)
      begin
        DeclareOneScenario(W);
      end)
    .When('the run executes', procedure(W: TRunOptionsWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('its console report has no filter line', procedure(W: TRunOptionsWorld)
      begin
        Expect(FilterLines(W)).ToEqual('(none)');
      end)

;

end.
