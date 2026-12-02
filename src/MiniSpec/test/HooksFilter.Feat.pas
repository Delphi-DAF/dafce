unit HooksFilter.Feat;

// Los hooks y el contexto de una feature preparan y recogen lo que comparten SUS escenarios. Si el
// filtro no deja ninguno, no hay nada que preparar. Las ejecuciones son anidadas porque el filtro y
// los hooks son de la ejecución de dentro, y un hook de los de aquí lanza a propósito.

interface

implementation

uses
  System.SysUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  /// Lo que se ejecutó en la ejecución anidada, en orden. Es de clase porque ni los hooks de una
  /// feature ni el constructor de su contexto reciben World.
  THookTrace = class
  public
    class var Text: string;
    class procedure Note(const What: string); static;
  end;

  /// El contexto de la feature anidada: construirlo es lo que se apunta.
  TNotedContext = class
  public
    constructor Create;
  end;

  TPlainWorld = class
  end;

  THooksFilterWorld = class
  strict private
    FRun: TSpecRun;
  public
    Ran: string;
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
  end;

class procedure THookTrace.Note(const What: string);
begin
  if Text <> '' then
    Text := Text + ' | ';
  Text := Text + What;
end;

constructor TNotedContext.Create;
begin
  inherited;
  THookTrace.Note('context');
end;

constructor THooksFilterWorld.Create;
begin
  inherited;
  THookTrace.Text := '';
  FRun := TSpecRun.Create('Nested');
end;

destructor THooksFilterWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

/// Dos features: una con contexto y hooks, y otra sin nada, para que el filtro tenga algo que dejar
/// cuando descarta la primera. El After lanza si se pide.
procedure DeclareFeatures(const Run: TSpecRun; AfterRaises: Boolean);
begin
  Feature('The one with hooks', Run.Suite)
    .UseFeatureContext<TNotedContext>
    .UseWorld<TPlainWorld>
    .Before('note it', procedure
      begin
        THookTrace.Note('before');
      end)
    .After('note it, or raise', procedure
      begin
        if AfterRaises then
          raise Exception.Create('the After hook of the feature blew up');
        THookTrace.Note('after');
      end)
    .Scenario('hooked one')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          THookTrace.Note('hooked one');
        end)
    .Scenario('hooked two')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          THookTrace.Note('hooked two');
        end);

  Feature('The other one', Run.Suite)
    .UseWorld<TPlainWorld>
    .Scenario('other')
      .When('it runs', procedure(P: TPlainWorld)
        begin
          THookTrace.Note('other');
        end);
end;

function Keeps(const Name: string): TSpecMatcher;
begin
  Result := function(const Scenario: IScenario): Boolean
    begin
      Result := Scenario.Description = Name;
    end;
end;

initialization

Feature('''
The hooks of a feature under a filter @hooks-filter

  As whoever runs part of a suite with a filter
  I want the hooks of a feature the filter leaves out not to run
  So a filtered run neither pays for set-ups it does not use nor fails on a feature nobody asked for
''')

.UseWorld<THooksFilterWorld>

.Rule('The context and the hooks of a feature run only if the filter keeps one of its scenarios')

  .Scenario('The filter keeps none of its scenarios')
    .Given('a run with a feature that has a context and hooks, and a filter that keeps only another feature',
      procedure(W: THooksFilterWorld)
      begin
        DeclareFeatures(W.Run, False);
        W.Run.Options.SpecMatcher := Keeps('other');
      end)
    .When('the run executes', procedure(W: THooksFilterWorld)
      begin
        W.Run.Execute;
        W.Ran := THookTrace.Text;
      end)
    .&Then('only the scenario of the other feature ran', procedure(W: THooksFilterWorld)
      begin
        Expect(W.Ran).ToEqual('other');
      end)

  // Separa el arreglo de su caricatura: no ejecutar los hooks de ninguna feature en cuanto hay filtro
  // pasaría el escenario de arriba, y no este.
  .Scenario('The filter keeps one of its scenarios')
    .Given('a run with that feature, and a filter that keeps one of its two scenarios',
      procedure(W: THooksFilterWorld)
      begin
        DeclareFeatures(W.Run, False);
        W.Run.Options.SpecMatcher := Keeps('hooked one');
      end)
    .When('the run executes', procedure(W: THooksFilterWorld)
      begin
        W.Run.Execute;
        W.Ran := THookTrace.Text;
      end)
    .&Then('its context and its hooks ran around that scenario', procedure(W: THooksFilterWorld)
      begin
        Expect(W.Ran).ToEqual('context | before | hooked one | after');
      end)

.Rule('A hook of a feature the filter leaves out cannot fail the run')

  .Scenario('Its After hook would raise')
    .Given('a run with a feature whose After hook raises, and a filter that keeps only another feature',
      procedure(W: THooksFilterWorld)
      begin
        DeclareFeatures(W.Run, True);
        W.Run.Options.SpecMatcher := Keeps('other');
      end)
    .When('the run executes', procedure(W: THooksFilterWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the run passes', procedure(W: THooksFilterWorld)
      begin
        Expect(Format('%d passed, %d failed, exit code %d',
          [W.Run.PassCount, W.Run.FailCount, W.Run.ExitCode])).ToEqual('1 passed, 0 failed, exit code 0');
      end)

;

end.
