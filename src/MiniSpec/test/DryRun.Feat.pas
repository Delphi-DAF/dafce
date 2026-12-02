unit DryRun.Feat;

// Un dry-run no ejecuta nada: ni los pasos, ni los hooks, ni los contextos de la suite o de una
// feature, que solo preparan lo que se ejecuta. Las ejecuciones son anidadas porque el dry-run es
// una opción de la ejecución de dentro.

interface

implementation

uses
  System.SysUtils,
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

  TDryRunWorld = class
  strict private
    FRun: TSpecRun;
  public
    Ran: string;
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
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

constructor TDryRunWorld.Create;
begin
  inherited;
  TDryTrace.Text := '';
  FRun := TSpecRun.Create('Nested');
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
  I want a dry run to execute nothing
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

;

end.
