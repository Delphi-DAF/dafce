unit Daf.MiniSpec;

interface

uses
  System.SysUtils,
  System.Generics.Collections,
  System.RegularExpressions,
  System.Diagnostics,
  System.Rtti,
  System.Classes,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Injection,
  Daf.MiniSpec.Builders,
  Daf.MiniSpec.Binding,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.Console,
  Daf.MiniSpec.Reporter.Json,
  Daf.MiniSpec.Reporter.JUnit,
  Daf.MiniSpec.Reporter.Gherkin,
  Daf.MiniSpec.Reporter.Live,
  Daf.MiniSpec.Expects;

type
{$SCOPEDENUMS ON}
  TRunMode = (rmRun, rmListTags, rmQuery, rmHelp, rmReporterHelp, rmInit);
{$SCOPEDENUMS Off}

  /// <summary>
  /// Reexportado de Daf.MiniSpec.Injection: marcar un miembro no exige un uses mas.
  /// </summary>
  /// <remarks>
  /// Quien escriba [MiniInject] sin esa unit en el uses se lleva un W1074 Unknown custom
  /// attribute, y en ejecucion el miembro no tiene atributo ninguno: no se inyecta, y nada lo dice.
  /// </remarks>
  MiniInjectAttribute = Daf.MiniSpec.Injection.MiniInjectAttribute;

  TMiniSpec = class
  public
    const Version = '2.2.0';
  strict private
    /// El entorno de ejecucion raiz. TMiniSpec no ejecuta: le anade lo que solo tiene sentido una
    /// vez por proceso --los argumentos, el .ini, el banner-- y es la unica que fija el ExitCode.
    FRoot: TSpecRun;
    FRunMode: TRunMode;
    FQueryExpr: string;
    FConfigFile: string;
    class var FInstance: TMiniSpec;
  protected
    class function CreateSingleton: TMiniSpec;
    class function Instance: TMiniSpec; static;
    class procedure ParseReporterSpec(const Spec: string; out Name: string; out Options: TRunnerOptions);
    function CreateListener(const Name: string; const Options: TRunnerOptions): ISpecListener;
    procedure ParseArgs; overload;
    /// Lee ConfigFile si existe, sin escribirlo nunca, y aplica Args, que mandan sobre el .ini.
    procedure ParseArgs(const Args: TArray<string>; const ConfigFile: string); overload;
    /// Escribe en ConfigFile la plantilla del .ini; False, sin tocarlo, si ya existe.
    function InitConfig(const ConfigFile: string): Boolean;
    /// El filtro con el que Run elige los escenarios.
    function EffectiveFilter: string;
    /// Lo que lista --tags de Suite: cuántas features y escenarios tiene, y en cuántos de sus
    /// elementos sale cada tag, por orden de tag.
    class function CountTags(const Suite: ISpecSuite; out FeatureCount, ScenarioCount: Integer):
      TArray<TPair<string, Integer>>;
    procedure ListTags;
    procedure QueryTags;
    procedure ShowBanner;
    procedure ShowHelp;
    /// Lo que hace Run, sin la red que convierte en un mensaje lo que se le escapa.
    procedure DoRun;
  public
    constructor Create;
    destructor Destroy; override;
    class destructor ClasDestroy;
    {$REGION 'Fluent api for setup'}
    function Reporter(const Spec: string): TMiniSpec;overload;
    function Runner: ISpecRunner;
    function Tags: string;overload;
    procedure Tags(const Value: string);overload;
    function Pause: Boolean;overload;
    function Pause(const Value: Boolean): TMiniSpec;overload;
    function DryRun: Boolean;overload;
    function DryRun(const Value: Boolean): TMiniSpec;overload;
    function AllowUndefined: Boolean;overload;
    function AllowUndefined(const Value: Boolean): TMiniSpec;overload;
    /// <summary>
    /// Sets the title/description of the test suite.
    /// </summary>
    function Category(const Name: string): TMiniSpec;
    /// <summary>
    /// Adds a Before hook that runs once before all features.
    /// </summary>
    function Before(const Description: string; Hook: THookProc): TMiniSpec;
    /// <summary>
    /// Adds an After hook that runs once after all features.
    /// </summary>
    function After(const Description: string; Hook: THookProc): TMiniSpec;
    /// <summary>
    /// Configures a context class to be shared across all features in the suite.
    /// The context is created once before all features and destroyed after all features.
    /// </summary>
    function UseSuiteContext<T: class, constructor>: TMiniSpec;
    {$ENDREGION}
    procedure Register(Feature: IFeature);
    procedure Run;
    /// <summary>
    /// Returns the test suite containing all features.
    /// </summary>
    function Suite: ISpecSuite;
 end;

function Expect(const Value: Variant): TExpect; overload;
function Expect(const Value: string): TExpect; overload;
function Expect(const Value: Integer): TExpect; overload;
function Expect(const Value: Boolean): TExpect; overload;
function Expect(const Value: Double): TExpect; overload;
/// <summary>
/// Checks the state a Given names, after reaching it: a mismatch fails the scenario at that Given,
/// as a precondition not met. Only in a Given step (an And or But that follows one, or a
/// Background): in a When or a Then, use Expect.
/// </summary>
function CheckGiven(const Value: Variant): TExpect; overload;
function CheckGiven(const Value: string): TExpect; overload;
function CheckGiven(const Value: Integer): TExpect; overload;
function CheckGiven(const Value: Boolean): TExpect; overload;
function CheckGiven(const Value: Double): TExpect; overload;
function ExpectException(Proc: TProc): TExpectException; overload;
function ExpectException(const Capture: TCapturedRaise): TExpectException; overload;
/// <summary>
/// Returns the captured exception from a When step.
/// Use in Then step: ExpectException(Raised).ToBe(EDivByZero)
/// </summary>
function Raised: TCapturedRaise;
/// <summary>
/// A comment before a feature, written back as # text: Comment('...').Feature('''...''').
/// </summary>
function Comment(const Text: string): TFeatureComments;
function Feature(const Description: string): TFeatureBuilder;overload;
/// Declara la feature en la suite indicada en vez de en la del proceso. Es la via por la que una
/// spec monta un arbol para una ejecucion anidada sin que aparezca en la suite que la ejecuta.
function Feature(const Description: string; const Suite: ISpecSuite): TFeatureBuilder;overload;
function MiniSpec: TMiniSpec;inline;

implementation
uses
  System.IOUtils,
  System.TypInfo,
  System.Generics.Defaults,
  Daf.MiniSpec.Utils,
  Daf.MiniSpec.Filter;

function MiniSpec: TMiniSpec;
begin
  Result := TMiniSpec.Instance;
end;

function Expect(const Value: Variant): TExpect;
begin
  Result := TExpect.Create(Value);
end;

function Expect(const Value: string): TExpect;
begin
  Result := TExpect.Create(Value);
end;

function Expect(const Value: Integer): TExpect;
begin
  Result := TExpect.Create(Value);
end;

function Expect(const Value: Boolean): TExpect;
begin
  Result := TExpect.Create(Value);
end;

function GivenCheck(const Value: Variant): TExpect;
begin
  var Context := SpecContext;
  if not Assigned(Context) or not Assigned(Context.Step) or (Context.Step.Kind <> sikGiven) then
    raise ExpectFail.Create('CheckGiven checks the state a Given names: in a When or a Then step, use Expect');
  Result := TExpect.Precondition(Value);
end;

function CheckGiven(const Value: Variant): TExpect;
begin
  Result := GivenCheck(Value);
end;

function CheckGiven(const Value: string): TExpect;
begin
  Result := GivenCheck(Value);
end;

function CheckGiven(const Value: Integer): TExpect;
begin
  Result := GivenCheck(Value);
end;

function CheckGiven(const Value: Boolean): TExpect;
begin
  Result := GivenCheck(Value);
end;

function CheckGiven(const Value: Double): TExpect;
begin
  Result := GivenCheck(Value);
end;

function Expect(const Value: Double): TExpect;
begin
  Result := TExpect.Create(Value);
end;

function ExpectException(Proc: TProc): TExpectException;
begin
  Result := TExpectException.Create(TExceptionCapture.Create(Proc));
end;

function ExpectException(const Capture: TCapturedRaise): TExpectException;
begin
  Result := TExpectException.Create(TExceptionCapture.CreateFrom(Capture));
end;

function Raised: TCapturedRaise;
var
  Scenario: IScenario;
begin
  Scenario := GetCurrentScenario;
  if not Assigned(Scenario) then
    raise TExpect.Fail('Raised called outside of a scenario context');
  Result := Scenario.ConsumeCapturedRaise;
end;

function Comment(const Text: string): TFeatureComments;
begin
  Result := TFeatureComments.Start(Text);
end;

function Feature(const Description: string): TFeatureBuilder;
begin
  Result := TFeatureBuilder.Create(Description);
end;

function Feature(const Description: string; const Suite: ISpecSuite): TFeatureBuilder;
begin
  Result := TFeatureBuilder.Create(Description, Suite);
end;

{ TMiniSpec }

class function TMiniSpec.CreateSingleton: TMiniSpec;
begin
  Result := TMiniSpec.Create;
end;

class function TMiniSpec.Instance: TMiniSpec;
begin
  if not Assigned(FInstance) then
    FInstance := CreateSingleton;
  Result := FInstance;
end;

constructor TMiniSpec.Create;
begin
  inherited;
  FRoot := TSpecRun.Create;
  FConfigFile := ExtractFilePath(ParamStr(0)) + 'MiniSpec.ini';
end;

destructor TMiniSpec.Destroy;
begin
  FRoot.Free;
  inherited;
end;

class destructor TMiniSpec.ClasDestroy;
begin
  FInstance.Free;
end;

function TMiniSpec.Suite: ISpecSuite;
begin
  Result := FRoot.Suite;
end;

function TMiniSpec.Category(const Name: string): TMiniSpec;
begin
  Result := Self;
  FRoot.Suite.Title := Name;
end;

function TMiniSpec.Before(const Description: string; Hook: THookProc): TMiniSpec;
begin
  Result := Self;
  FRoot.Suite.AddBeforeHook(Description, Hook);
end;

function TMiniSpec.After(const Description: string; Hook: THookProc): TMiniSpec;
begin
  Result := Self;
  FRoot.Suite.AddAfterHook(Description, Hook);
end;

function TMiniSpec.UseSuiteContext<T>: TMiniSpec;
begin
  Result := Self;
  FRoot.UseSuiteContext<T>;
end;

procedure TMiniSpec.Register(Feature: IFeature);
begin
  FRoot.Suite.AddFeature(Feature);
end;

class procedure TMiniSpec.ParseReporterSpec(const Spec: string; out Name: string; out Options: TRunnerOptions);
var
  ColonPos, EqPos: Integer;
  OptPart, Pair, Key, Value: string;
  Pairs: TArray<string>;
begin
  Options := TRunnerOptions.Create;
  ColonPos := Pos(':', Spec);
  if ColonPos = 0 then
  begin
    Name := Spec;
    Exit;
  end;
  Name := Copy(Spec, 1, ColonPos - 1);
  OptPart := Copy(Spec, ColonPos + 1, MaxInt);
  Pairs := OptPart.Split([',']);
  for Pair in Pairs do
  begin
    EqPos := Pos('=', Pair);
    if EqPos > 0 then
    begin
      Key := Copy(Pair, 1, EqPos - 1).Trim;
      Value := Copy(Pair, EqPos + 1, MaxInt).Trim;
      Options.AddOrSetValue(Key, Value);
    end
    else if Pair.Trim <> '' then
    begin
      // Flag sin valor: se interpreta como true
      Options.AddOrSetValue(Pair.Trim, 'true');
    end;
  end;
end;

function TMiniSpec.CreateListener(const Name: string; const Options: TRunnerOptions): ISpecListener;
var
  Port: Integer;
begin
  if SameText(Name, 'console') then
    Result := TConsoleReporter.Create
  else if SameText(Name, 'json') then
    Result := TJsonReporter.Create
  else if SameText(Name, 'junit') then
    Result := TJUnitReporter.Create
  else if SameText(Name, 'gherkin') then
    Result := TGherkinReporter.Create(False)
  else if SameText(Name, 'gherkin-results') then
    Result := TGherkinReporter.Create(True)
  else if SameText(Name, 'live') then
  begin
    Port := 8080;
    if Options.ContainsKey('port') then
      Port := StrToIntDef(Options['port'], 8080);
    Result := TLiveReporter.Create(Port);
  end
  else
    raise Exception.CreateFmt('Unknown reporter name: %s. Use --help to see the reporters.', [Name]);

  Result.Configure(Options);
end;

{$REGION 'Fluent api for setup'}
function TMiniSpec.Reporter(const Spec: string): TMiniSpec;
var
  Name: string;
  Options: TRunnerOptions;
  Pair: TPair<string, string>;
  Listener: ISpecListener;
begin
  Result := Self;
  ParseReporterSpec(LowerCase(Spec), Name, Options);
  try
    Listener := CreateListener(Name, Options);
    FRoot.AddListener(Listener);
    // Guardar en las opciones para persistencia
    FRoot.Options.AddReporterName(Name);
    for Pair in Options do
      FRoot.Options.SetReporterOption(Name, Pair.Key, Pair.Value);
    // Check if reporter help was requested
    if Options.ContainsKey('help') and SameText(Options['help'], 'true') then
      FRunMode := TRunMode.rmReporterHelp;
  finally
    Options.Free;
  end;
end;

function TMiniSpec.Runner: ISpecRunner;
begin
  Result := FRoot.Runner;
end;

procedure TMiniSpec.Tags(const Value: string);
begin
  FRoot.Options.Filter := Value;
end;

function TMiniSpec.Pause: Boolean;
begin
  Result := FRoot.Options.Pause;
end;

function TMiniSpec.Pause(const Value: Boolean): TMiniSpec;
begin
  Result := Self;
  FRoot.Options.Pause := Value;
end;

function TMiniSpec.Tags: string;
begin
  Result := FRoot.Options.Filter;
end;

function TMiniSpec.DryRun: Boolean;
begin
  Result := FRoot.Options.IsDryRun;
end;

function TMiniSpec.DryRun(const Value: Boolean): TMiniSpec;
begin
  Result := Self;
  FRoot.Options.IsDryRun := Value;
end;

function TMiniSpec.AllowUndefined: Boolean;
begin
  Result := FRoot.Options.AllowUndefined;
end;

function TMiniSpec.AllowUndefined(const Value: Boolean): TMiniSpec;
begin
  Result := Self;
  FRoot.Options.AllowUndefined := Value;
end;
{$ENDREGION}

function TMiniSpec.EffectiveFilter: string;
begin
  Result := FRoot.Options.EffectiveFilter;
end;

function TMiniSpec.InitConfig(const ConfigFile: string): Boolean;
const
  Template =
    '; MiniSpec.ini: options for every run of every specs executable in this folder. MiniSpec' + sLineBreak +
    '; reads it and never writes it: --init wrote this one. The command line takes priority over' + sLineBreak +
    '; it. The filter of each run goes in -f: a filter here is an error.' + sLineBreak +
    sLineBreak +
    '[minispec]' + sLineBreak +
    '; Reporters, separated by commas: console, json, junit, gherkin, gherkin-results, live.' + sLineBreak +
    'reporters=console' + sLineBreak +
    sLineBreak +
    '; A filter every run applies: -f narrows it, and does not replace it. The console report' + sLineBreak +
    '; names it in its Base filter line.' + sLineBreak +
    ';base-filter=~@slow' + sLineBreak +
    sLineBreak +
    '; Wait for a key before closing.' + sLineBreak +
    ';pause=true' + sLineBreak +
    sLineBreak +
    '; Execute no step and no hook.' + sLineBreak +
    ';dry-run=true' + sLineBreak +
    sLineBreak +
    '; The options of a reporter go in its own section, which also turns it on.' + sLineBreak +
    ';[reporter.junit]' + sLineBreak +
    ';output=results.xml' + sLineBreak;
begin
  // Una plantilla que pisara un .ini existente se llevaría lo que alguien decidió escribir en él.
  if FileExists(ConfigFile) then
    Exit(False);
  TFile.WriteAllText(ConfigFile, Template, TEncoding.UTF8);
  Result := True;
end;

procedure TMiniSpec.ParseArgs;
begin
  var Args: TArray<string>;
  SetLength(Args, ParamCount);
  for var i := 1 to ParamCount do
    Args[i - 1] := ParamStr(i);
  ParseArgs(Args, FConfigFile);
end;

procedure TMiniSpec.ParseArgs(const Args: TArray<string>; const ConfigFile: string);
var
  idxParam: Integer;
  function NextArg: string;
  begin
    if idxParam < Length(Args) then
      Result := Args[idxParam]
    else
      Result := '';
    Inc(idxParam);
  end;
begin
  // El .ini se lee si existe, y una ejecución no lo escribe nunca: si lo hiciera, su -f, su --dry-run
  // o su --pause se seguirían aplicando en las siguientes sin que nadie los pidiera. Lo escribe
  // --init, que se pide. Los listeners no se crean aquí, sino en Run(), con la configuración final.
  if FileExists(ConfigFile) then
    FRoot.Options.LoadFromFile(ConfigFile);

  // Luego los argumentos, que mandan sobre el .ini
  idxParam := 0;
  FRunMode := TRunMode.rmRun;
  while idxParam < Length(Args) do
  begin
    var Param := NextArg;
    if (Param = '--filter') or (Param = '-f') then
      Tags(NextArg)
    else if (Param = '--reporter') or (Param = '-r') then
      Reporter(NextArg)
    else if (Param = '--tags') or (Param = '-t') then
      FRunMode := TRunMode.rmListTags
    else if (Param = '--query') or (Param = '-q') then
    begin
      FRunMode := TRunMode.rmQuery;
      FQueryExpr := NextArg;
    end
    else if (Param = '--help') or (Param = '-h') then
      FRunMode := TRunMode.rmHelp
    else if Param = '--init' then
      FRunMode := TRunMode.rmInit
    else if Param = '--dry-run' then
      FRoot.Options.IsDryRun := True
    else if Param = '--pause' then
      FRoot.Options.Pause := True
    else if Param = '--stacktrace' then
      FRoot.Options.StackTrace := True
    else if Param = '--strict-pending' then
      FRoot.Options.StrictPending := True
    else if Param = '--allow-undefined' then
      FRoot.Options.AllowUndefined := True
    else
      // Ignorarlo daba una ejecución completa que se leía como la pedida: una opción que no existe, una
      // mal escrita o un filtro sin su -f. Run lo informa como Error y sale con código 1.
      raise Exception.CreateFmt('Unknown option: %s. Use --help to see the options.', [Param]);
  end;
end;

procedure TMiniSpec.Run;
begin
  // Lo que se escapa de DoRun no es un escenario que falla, que eso lo recoge la ejecucion: es la
  // configuracion o el entorno --un reporter que no existe, un informe que no se puede escribir--.
  // Sin tratar, el proceso acaba con un volcado de la RTL y la excepcion sin liberar.
  try
    DoRun;
  except
    on E: Exception do
    begin
      WriteLn('Error: ' + E.Message);
      ExitCode := 1;
    end;
  end;
end;

procedure TMiniSpec.DoRun;
var
  SpecFilter: TSpecFilter;
  Matcher: TSpecMatcher;
begin
  ParseArgs;

  // Modos de consulta sin ejecutar tests
  case FRunMode of
    TRunMode.rmHelp:
    begin
      ShowHelp;
      Exit;
    end;
    TRunMode.rmReporterHelp:
    begin
      ShowBanner;
      // Show help for the last reporter added
      if (FRoot.Listeners.Count > 0) and FRoot.Listeners.Last.ShowHelp then
        Exit
      else
      begin
        WriteLn('No help available for this reporter.');
        Exit;
      end;
    end;
    TRunMode.rmListTags:
    begin
      ListTags;
      Exit;
    end;
    TRunMode.rmQuery:
    begin
      QueryTags;
      Exit;
    end;
    TRunMode.rmInit:
    begin
      if InitConfig(FConfigFile) then
        WriteLn('Wrote ' + FConfigFile)
      else
      begin
        WriteLn(FConfigFile + ' already exists: it was left as it was.');
        ExitCode := 1;
      end;
      Exit;
    end;
  end;

  // Si no hay listeners explícitos, crear desde config o usar console por defecto
  if FRoot.Listeners.Count = 0 then
  begin
    if Length(FRoot.Options.ReporterNames) > 0 then
    begin
      for var RepName in FRoot.Options.ReporterNames do
      begin
        var RepOpts := FRoot.Options.GetReporterOptions(RepName);
        FRoot.AddListener(CreateListener(RepName, RepOpts));
      end;
    end
    else
      FRoot.AddListener(TConsoleReporter.Create);
  end;

  // Modo normal: ejecutar tests
  ShowBanner;

  SpecFilter := Default(TSpecFilter);
  try
    try
      SpecFilter := TSpecFilter.Parse(EffectiveFilter);
    except
      on E: Exception do
      begin
        WriteLn('Error in filter expression: ' + E.Message);
        WriteLn('Use --help to see the valid syntax.');
        ExitCode := 1;
        // No usar Exit aquí para evitar memory leaks de la excepción
      end;
    end;

    if ExitCode <> 0 then
      Exit;

    if SpecFilter.IsEmpty then
      Matcher := nil
    else
      Matcher := function(const Scenario: IScenario): Boolean
                 var
                   Context: TSpecFilterContext;
                 begin
                   Context := TSpecFilterContext.FromScenario(Scenario);
                   Result := SpecFilter.Matches(Context);
                 end;
    FRoot.Options.SpecMatcher := Matcher;

    FRoot.Execute;

    WriteLn('');
    WriteLn(Format('Passed: %d | Failed: %d | Pending: %d | Undefined: %d | Skipped: %d | Total: %d Specs in %d Features | %d ms | at %s',
      [FRoot.PassCount, FRoot.FailCount, FRoot.PendingCount, FRoot.UndefinedCount, FRoot.SkipCount,
       FRoot.TotalCount, FRoot.FeatureCount, FRoot.ElapsedMs,
       FormatDateTime('yyyy-mm-dd"T"hh:nn:ss', FRoot.Runner.CompletedAt)]));

    // La ejecucion raiz es la unica que lleva su veredicto al proceso: una anidada calcula el suyo
    // y se lo entrega a quien la lanzo.
    ExitCode := FRoot.ExitCode;

    if Pause then
      OSShell.WaitForShutdown;
  finally
    SpecFilter.Free;
  end;
end;

class function TMiniSpec.CountTags(const Suite: ISpecSuite; out FeatureCount, ScenarioCount: Integer):
  TArray<TPair<string, Integer>>;
var
  TagCounts: TDictionary<string, Integer>;

  procedure CollectTags(const Tags: TSpecTags);
  var
    Tag: string;
  begin
    for Tag in Tags.ToArray do
    begin
      if TagCounts.ContainsKey(Tag) then
        TagCounts[Tag] := TagCounts[Tag] + 1
      else
        TagCounts.Add(Tag, 1);
    end;
  end;

begin
  TagCounts := TDictionary<string, Integer>.Create;
  try
    FeatureCount := 0;
    ScenarioCount := 0;

    // Los escenarios de una feature están en sus Rules: los de fuera de todo Rule, en el implícito,
    // que no tiene descripción ni tags propios. F.Scenarios es solo ese.
    for var F in Suite.Features do
    begin
      Inc(FeatureCount);
      CollectTags(F.Tags);
      for var R in F.Rules do
      begin
        if R.Kind = sikRule then
          CollectTags(R.Tags);
        for var S in R.Scenarios do
        begin
          Inc(ScenarioCount);
          CollectTags(S.Tags);
        end;
      end;
    end;

    Result := TagCounts.ToArray;
    TArray.Sort<TPair<string, Integer>>(Result, TComparer<TPair<string, Integer>>.Construct(
      function(const L, R: TPair<string, Integer>): Integer
      begin
        Result := CompareText(L.Key, R.Key);
      end));
  finally
    TagCounts.Free;
  end;
end;

procedure TMiniSpec.ListTags;
var
  ScenarioCount: Integer;
  FeatureCount: Integer;
begin
  var TagCounts := CountTags(FRoot.Suite, FeatureCount, ScenarioCount);
  WriteLn(Format('Features: %d | Scenarios: %d', [FeatureCount, ScenarioCount]));
  WriteLn('');
  WriteLn('Tags:');
  for var Pair in TagCounts do
    WriteLn(Format('  @%-20s %d', [Pair.Key, Pair.Value]));
end;

procedure TMiniSpec.QueryTags;
var
  SpecFilter: TSpecFilter;
  MatchCount: Integer;
begin
  if FQueryExpr.IsEmpty then
  begin
    WriteLn('Error: --query requires a filter expression');
    WriteLn('Usage: --query "@tag1 and @tag2" or --query "F:Calculator"');
    Exit;
  end;

  SpecFilter := TSpecFilter.Parse(FQueryExpr);
  try
    MatchCount := 0;
    WriteLn(Format('Query: %s', [FQueryExpr]));
    WriteLn('');

    for var F in FRoot.Suite.Features do
    begin
      var FeatureShown := False;

      for var R in F.Rules do
        for var S in R.Scenarios do
        begin
          var Context := TSpecFilterContext.FromScenario(S);

          if SpecFilter.Matches(Context) then
          begin
            if not FeatureShown then
            begin
              WriteLn('Feature: ' + F.Title);
              FeatureShown := True;
            end;
            if (R.Kind = sikRule) then
              WriteLn('  Rule: ' + R.Description);
            WriteLn('    - ' + S.Description);
            Inc(MatchCount);
          end;
        end;
    end;

    WriteLn('');
    WriteLn(Format('Matching scenarios: %d', [MatchCount]));
  finally
    SpecFilter.Free;
  end;
end;

procedure TMiniSpec.ShowBanner;
begin
  OSShell.UseUTF8;
  WriteLn;
  WriteLn('+----------------------+');
  WriteLn('|   MiniSpec v' + Version + '    |');
  WriteLn('| Full specs, zero fat |');
  WriteLn('+----------------------+');
  WriteLn;
end;

procedure TMiniSpec.ShowHelp;
begin
  ShowBanner;
  WriteLn('Usage: ' + ExtractFileName(ParamStr(0)) + ' [options]');
  WriteLn('');
  WriteLn('Options:');
  WriteLn('  -h, --help              Show this help message');
  WriteLn('  -r, --reporter <spec>   Reporter with options: <name>[:<key>=<value>,...]');
  WriteLn('                          Repeat -r for multiple reporters');
  WriteLn('  -f, --filter <expr>     Run only scenarios matching tag expression');
  WriteLn('  -t, --tags              List all tags with scenario counts (no tests run)');
  WriteLn('  -q, --query <expr>      Show scenarios matching expression (no tests run)');
  WriteLn('  --dry-run               Show what would run without executing tests');
  WriteLn('  --init                  Write a MiniSpec.ini with every option, and exit');
  WriteLn('  --pause                 Wait for keypress before closing console');
  WriteLn('  --stacktrace            Show full stack trace on errors');
  WriteLn('  --strict-pending        Treat pending specs as failures (exit code 1)');
  WriteLn('  --allow-undefined       Undefined steps do not set the exit code (still reported)');
  WriteLn('');
  WriteLn('Reporters:');
  WriteLn('  console                 Console output (default)');
  WriteLn('  junit:output=<file>     JUnit XML report (CI/CD)');
  WriteLn('  json:output=<file>      JSON report');
  WriteLn('  gherkin:output=<dir>    Export .feature files');
  WriteLn('  gherkin-results:output=<dir>  Export .feature with results');
  WriteLn('  live[:port=N][,wait]    Live dashboard on localhost (default port: 8080)');
  WriteLn('');
  WriteLn('Filter expressions:');
  WriteLn('  @tag                    Scenarios with tag');
  WriteLn('  ~@tag                   Scenarios without tag (also: not @tag)');
  WriteLn('  @skip                   Reserved: always excluded (mark broken tests)');
  WriteLn('  Feat:text               Feature title contains text (case-insensitive)');
  WriteLn('  Scen:text               Scenario description contains text');
  WriteLn('  Rule:text               Rule description contains text');
  WriteLn('  Cat:text                Category name contains text');
  WriteLn('  @a and @b               Match both conditions');
  WriteLn('  @a or @b                Match either condition');
  WriteLn('  (expr) and ~@c          Complex expressions with parentheses');
  WriteLn('');
  WriteLn('Examples:');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -f "@unit"');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -f "@integration and ~@slow"');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -f "Feat:Calculator"');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -f "Cat:Lifecycle"');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -f "Scen:division and @arithmetic"');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -r junit:output=results.xml');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -r live:port=9000');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -r console -r junit:output=results.xml');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -t');
  WriteLn('  ' + ExtractFileName(ParamStr(0)) + ' -q "F:Calculator"');
  WriteLn('');
  WriteLn('Configuration file (MiniSpec.ini next to the executable, shared by every specs');
  WriteLn('executable in that folder):');
  WriteLn('  [minispec]');
  WriteLn('  reporters=console,live     # comma-separated reporter names');
  WriteLn('  base-filter=~@slow         # every run applies it; -f narrows it');
  WriteLn('');
  WriteLn('  [reporter.live]');
  WriteLn('  port=8080');
  WriteLn('');
  WriteLn('  CLI options override INI settings. The filter of each run goes in -f:');
  WriteLn('  filter in the INI is an error.');
end;

initialization
  TRttiContext.KeepContext;
finalization
  TRttiContext.DropContext;
end.
