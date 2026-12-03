unit DryRun.Feat;

// Un dry-run lista lo que ejecutaría la ejecución, lo que deja su filtro, y no ejecuta nada: ni los
// pasos, ni los hooks, ni los contextos de la suite o de una feature, que solo preparan lo que se
// ejecuta. Lo que lista lo leen todos los reporters por el mismo camino, así que estas specs lo leen
// con un listener que anota lo que recibe. Las ejecuciones son anidadas porque el dry-run es una
// opción de la ejecución de dentro.

interface

implementation

uses
  System.SysUtils,
  System.Classes,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  /// Lo que se ejecutó en la ejecución anidada, en orden. Es de clase porque ni los hooks ni los
  /// constructores de los contextos reciben World.
  TDryTrace = class
  public
    class var Text: string;
    class procedure Note(const What: string); static;
  end;

  TNotedSuiteContext = class
  public
    constructor Create;
  end;

  TNotedFeatureContext = class
  public
    constructor Create;
  end;

  TPlainWorld = class
  end;

  TRowWorld = class
  public
    N: Integer;
  end;

  /// Anota cada escenario y cada paso que reciben los reporters, con su resultado.
  TReportRecorder = class(TCustomListener)
  strict private
    FItems: TStringList;
  public
    constructor Create;
    destructor Destroy; override;
    procedure OnItem(const Context: IRunContext; const Item: ISpecItem); override;
    /// Lo anotado, en el orden en que llegó, separado por « | ».
    function Sequence: string;
  end;

  TDryRunWorld = class
  strict private
    FRun: TSpecRun;
    // La mantiene viva la ejecución, que guarda su interfaz: esta referencia es para leerla.
    FRecorder: TReportRecorder;
  public
    Ran: string;
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
    property Recorder: TReportRecorder read FRecorder;
  end;

class procedure TDryTrace.Note(const What: string);
begin
  if Text <> '' then
    Text := Text + ' | ';
  Text := Text + What;
end;

constructor TNotedSuiteContext.Create;
begin
  inherited;
  TDryTrace.Note('suite context');
end;

constructor TNotedFeatureContext.Create;
begin
  inherited;
  TDryTrace.Note('feature context');
end;

function ResultName(const Outcome: TSpecRunResult): string;
begin
  case Outcome of
    srrNone: Result := 'not run';
    srrSuccess: Result := 'passed';
    srrSkipped: Result := 'skipped';
  else
    Result := 'other';
  end;
end;

constructor TReportRecorder.Create;
begin
  inherited Create;
  FItems := TStringList.Create;
end;

destructor TReportRecorder.Destroy;
begin
  FItems.Free;
  inherited;
end;

procedure TReportRecorder.OnItem(const Context: IRunContext; const Item: ISpecItem);
begin
  if Item.Kind in [sikScenario, sikGiven, sikWhen, sikThen, sikAnd, sikBut] then
    FItems.Add(Format('%s: %s (%s)', [Item.KeyWord, Item.Description, ResultName(Item.RunInfo.Result)]));
end;

function TReportRecorder.Sequence: string;
begin
  Result := string.Join(' | ', FItems.ToStringArray);
end;

constructor TDryRunWorld.Create;
begin
  inherited;
  TDryTrace.Text := '';
  FRun := TSpecRun.Create('Nested');
  FRecorder := TReportRecorder.Create;
  FRun.AddListener(FRecorder);
end;

destructor TDryRunWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

/// Una suite con su contexto y sus hooks, y una feature con los suyos y un paso: todo apunta que
/// se ejecutó.
procedure DeclareSuite(const Run: TSpecRun);
begin
  Run.UseSuiteContext<TNotedSuiteContext>;
  Run.Suite.AddBeforeHook('note it', procedure
    begin
      TDryTrace.Note('suite before');
    end);
  Run.Suite.AddAfterHook('note it', procedure
    begin
      TDryTrace.Note('suite after');
    end);
  Feature('Everything notes that it ran', Run.Suite)
    .UseFeatureContext<TNotedFeatureContext>
    .UseWorld<TPlainWorld>
    .Before('note it', procedure
      begin
        TDryTrace.Note('before');
      end)
    .After('note it', procedure
      begin
        TDryTrace.Note('after');
      end)
    .Scenario('It notes its step')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          TDryTrace.Note('step');
        end);
end;

initialization

Feature('''
Dry run @dry-run

  As whoever wants to know what a run would cover
  I want a dry run to list what the run would execute, and to execute none of it
  So looking at a suite neither pays for its set-ups nor changes anything
''')

.UseWorld<TDryRunWorld>

.Rule('A dry run executes no step, no hook and no context')

  // Sin este, el de abajo pasaría igual con una traza que no apuntara nada.
  .Scenario('A run that is not dry executes all of it')
    .Given('a run with a suite context and hooks, and a feature with its context, its hooks and a step',
      procedure(W: TDryRunWorld)
      begin
        DeclareSuite(W.Run);
      end)
    .When('the run executes', procedure(W: TDryRunWorld)
      begin
        W.Run.Execute;
        W.Ran := TDryTrace.Text;
      end)
    .&Then('all of it ran, in order', procedure(W: TDryRunWorld)
      begin
        Expect(W.Ran).ToEqual(
          'suite context | suite before | feature context | before | step | after | suite after');
      end)

  .Scenario('A dry run executes none of it')
    .Given('that run, as a dry run', procedure(W: TDryRunWorld)
      begin
        DeclareSuite(W.Run);
        W.Run.Options.IsDryRun := True;
      end)
    .When('the run executes', procedure(W: TDryRunWorld)
      begin
        W.Run.Execute;
        W.Ran := TDryTrace.Text;
      end)
    .&Then('none of it ran', procedure(W: TDryRunWorld)
      begin
        Expect(Format('ran: [%s]', [W.Ran])).ToEqual('ran: []');
      end)

.Rule('A dry run reports what the run would execute, as skipped')

  .Scenario('A dry run reports the scenarios its filter keeps')
    .Given('a dry run whose filter keeps two of three scenarios', procedure(W: TDryRunWorld)
      begin
        Feature('Some to list', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Scenario('kept one')
            .When('it runs', procedure(P: TPlainWorld)
              begin
                TDryTrace.Note('kept one');
              end)
          .Scenario('kept two')
            .When('it runs', procedure(P: TPlainWorld)
              begin
                TDryTrace.Note('kept two');
              end)
          .Scenario('left out')
            .When('it runs', procedure(P: TPlainWorld)
              begin
                TDryTrace.Note('left out');
              end);
        W.Run.Options.SpecMatcher := function(const Scenario: IScenario): Boolean
          begin
            Result := Scenario.Description <> 'left out';
          end;
        W.Run.Options.IsDryRun := True;
      end)
    .When('the run executes', procedure(W: TDryRunWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the reporters get the two it keeps, with their steps, as skipped', procedure(W: TDryRunWorld)
      begin
        Expect(W.Recorder.Sequence).ToEqual('Scenario: kept one (skipped) | When: it runs (skipped) | ' +
          'Scenario: kept two (skipped) | When: it runs (skipped)');
      end)
    .&And('the summary counts them as skipped, and the run passes', procedure(W: TDryRunWorld)
      begin
        Expect(Format('%d skipped of %d, exit code %d', [W.Run.SkipCount, W.Run.TotalCount, W.Run.ExitCode]))
          .ToEqual('2 skipped of 2, exit code 0');
      end)

  // Cada fila de un outline es un escenario: una ejecución las cuenta una a una, y un dry-run también.
  .Scenario('A dry run counts each row of an outline')
    .Given('a dry run of a scenario outline with two rows', procedure(W: TDryRunWorld)
      begin
        Feature('An outline to list', W.Run.Suite)
          .UseWorld<TRowWorld>
          .ScenarioOutline('Row <N>')
            .When('it runs', procedure(R: TRowWorld)
              begin
                TDryTrace.Note('row');
              end)
            .Examples([['N'], [1], [2]]);
        W.Run.Options.IsDryRun := True;
      end)
    .When('the run executes', procedure(W: TDryRunWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the summary counts its two rows as skipped', procedure(W: TDryRunWorld)
      begin
        Expect(Format('%d skipped of %d, exit code %d', [W.Run.SkipCount, W.Run.TotalCount, W.Run.ExitCode]))
          .ToEqual('2 skipped of 2, exit code 0');
      end)

  // El Background de la feature prepara también los escenarios de sus reglas, y se informa desde la
  // regla implícita: es el camino en que su paso podía quedarse sin resultado.
  .Scenario('A dry run reports the Background of the feature as skipped')
    .Given('a dry run of a feature with a Background, whose only scenario is inside a rule',
      procedure(W: TDryRunWorld)
      begin
        Feature('Prepared by its Background', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Background
            .Given('it is set up', procedure(P: TPlainWorld)
              begin
                TDryTrace.Note('set up');
              end)
          .Rule('A rule')
            .Scenario('kept one')
              .When('it runs', procedure(P: TPlainWorld)
                begin
                  TDryTrace.Note('kept one');
                end);
        W.Run.Options.IsDryRun := True;
      end)
    .When('the run executes', procedure(W: TDryRunWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the reporters get the step of the Background as skipped, before the scenario', procedure(W: TDryRunWorld)
      begin
        Expect(W.Recorder.Sequence).ToEqual(
          'Given: it is set up (skipped) | Scenario: kept one (skipped) | When: it runs (skipped)');
      end)

;

end.
