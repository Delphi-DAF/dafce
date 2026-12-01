unit GivenState.Feat;

// Un Given que llega a su estado ejecutando el sistema comprueba ese estado con CheckGiven. Si una
// regla nueva le impide llegar, el escenario tiene que fallar en el Given y decirlo, no pasar en
// verde con un texto falso. Las ejecuciones son anidadas porque sus escenarios fallan a proposito,
// sin tocar la suite de fuera.

interface

implementation

uses
  System.SysUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.Json;

type
  /// El World de la ejecucion anidada. Lo que la de fuera lee es de clase, porque cada escenario
  /// tiene su World.
  TGameWorld = class
  public
    // Saved antes de los class var: un campo declarado detras de un class var tambien es de clase.
    Saved: Boolean;
    /// Si guardar llega al estado: lo que cambia cuando una regla nueva lo prohibe.
    class var SaveReaches: Boolean;
    class var WhenRan: Boolean;
  end;

  TCheckGivenWorld = class
  strict private
    FRun: TSpecRun;
    // La mantiene viva la ejecucion, que guarda su interfaz: esta referencia es para leerla.
    FJson: TJsonReporter;
  public
    /// La columna de los Scenario Outline: en que paso se llama a CheckGiven.
    Where: string;
    Json: string;
    constructor Create;
    destructor Destroy; override;
    /// Declara la feature anidada: CheckGiven en el paso <Where>, sobre un estado que se alcanza o no.
    procedure Declare(const Where: string; const Reaches: Boolean);
    procedure Execute;
    function Outcome: string;
  end;

constructor TCheckGivenWorld.Create;
begin
  inherited;
  FRun := TSpecRun.Create('Nested');
  FJson := TJsonReporter.Create;
  FRun.AddListener(FJson);
end;

destructor TCheckGivenWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

procedure TCheckGivenWorld.Declare(const Where: string; const Reaches: Boolean);
begin
  TGameWorld.SaveReaches := Reaches;
  TGameWorld.WhenRan := False;
  if Where = 'Given' then
    Feature('A game is resumed', FRun.Suite)
      .UseWorld<TGameWorld>
      .Scenario('Resume a saved game')
        .Given('the game is saved', procedure(G: TGameWorld)
          begin
            G.Saved := TGameWorld.SaveReaches;
            CheckGiven(G.Saved).ToBeTrue;
          end)
        .When('the player opens the application', procedure(G: TGameWorld)
          begin
            TGameWorld.WhenRan := True;
          end)
        .&Then('the game is resumed', procedure(G: TGameWorld)
          begin
            Expect(G.Saved).ToBeTrue;
          end)
  else if Where = 'And' then
    Feature('A game is resumed', FRun.Suite)
      .UseWorld<TGameWorld>
      .Scenario('Resume a saved game')
        .Given('a game in progress', procedure(G: TGameWorld) begin end)
        .&And('the game is saved', procedure(G: TGameWorld)
          begin
            G.Saved := TGameWorld.SaveReaches;
            CheckGiven(G.Saved).ToBeTrue;
          end)
        .When('the player opens the application', procedure(G: TGameWorld)
          begin
            TGameWorld.WhenRan := True;
          end)
        .&Then('the game is resumed', procedure(G: TGameWorld)
          begin
            Expect(G.Saved).ToBeTrue;
          end)
  else if Where = 'Background' then
    Feature('A game is resumed', FRun.Suite)
      .UseWorld<TGameWorld>
      .Background
        .Given('the game is saved', procedure(G: TGameWorld)
          begin
            G.Saved := TGameWorld.SaveReaches;
            CheckGiven(G.Saved).ToBeTrue;
          end)
      .Scenario('Resume a saved game')
        .When('the player opens the application', procedure(G: TGameWorld)
          begin
            TGameWorld.WhenRan := True;
          end)
        .&Then('the game is resumed', procedure(G: TGameWorld)
          begin
            Expect(G.Saved).ToBeTrue;
          end)
  else if Where = 'When' then
    Feature('A game is saved', FRun.Suite)
      .UseWorld<TGameWorld>
      .Scenario('Save a game')
        .Given('a game in progress', procedure(G: TGameWorld) begin end)
        .When('the player saves the game', procedure(G: TGameWorld)
          begin
            TGameWorld.WhenRan := True;
            CheckGiven(True).ToBeTrue;
          end)
        .&Then('the game is saved', procedure(G: TGameWorld)
          begin
            Expect(True).ToBeTrue;
          end)
  else if Where = 'Then' then
    Feature('A game is saved', FRun.Suite)
      .UseWorld<TGameWorld>
      .Scenario('Save a game')
        .Given('a game in progress', procedure(G: TGameWorld) begin end)
        .When('the player saves the game', procedure(G: TGameWorld)
          begin
            TGameWorld.WhenRan := True;
          end)
        .&Then('the game is saved', procedure(G: TGameWorld)
          begin
            CheckGiven(True).ToBeTrue;
          end)
  else
    raise Exception.Create('No nested feature for the step ' + Where);
end;

procedure TCheckGivenWorld.Execute;
begin
  FRun.Execute;
  Json := FJson.GetContent;
end;

function TCheckGivenWorld.Outcome: string;
begin
  Result := Format('%d failed, %d passed, %d skipped, When ran: %s',
    [FRun.FailCount, FRun.PassCount, FRun.SkipCount, BoolToStr(TGameWorld.WhenRan, True)]);
end;

initialization

Feature('''
Checking the state a Given names @check-given

  As whoever writes a Given that reaches its state through the system
  I want the Given to check that state, and fail where it is not met
  So a rule that forbids that state turns the scenario red at its Given, not green with a false text
''')

.UseWorld<TCheckGivenWorld>

.Rule('A Given whose check holds lets the scenario run')

  .Scenario('The state the Given names is reached')
    .Given('a nested scenario whose Given reaches the state it names, and checks it', procedure(W: TCheckGivenWorld)
      begin
        W.Declare('Given', True);
      end)
    .When('the nested run is executed', procedure(W: TCheckGivenWorld)
      begin
        W.Execute;
      end)
    .&Then('the scenario passes, and its When runs', procedure(W: TCheckGivenWorld)
      begin
        Expect(W.Outcome).ToEqual('0 failed, 1 passed, 0 skipped, When ran: True');
      end)

.Rule('A Given whose check does not hold fails the scenario there: it is not skipped, and its When does not run')

  .ScenarioOutline('The state is not reached, checked in <Where>')
    .Given('a nested scenario whose state, checked in <Where>, is no longer reached', procedure(W: TCheckGivenWorld)
      begin
        W.Declare(W.Where, False);
      end)
    .When('the nested run is executed', procedure(W: TCheckGivenWorld)
      begin
        W.Execute;
      end)
    .&Then('the scenario fails, and its When does not run', procedure(W: TCheckGivenWorld)
      begin
        Expect(W.Outcome).ToEqual('1 failed, 0 passed, 0 skipped, When ran: False');
      end)
    .Examples(
      [['Where'],
       ['Given'],
       ['And'],
       ['Background']])

  .Scenario('The report says that the precondition of that Given was not met')
    .Given('a nested scenario whose Given checks a state that is no longer reached', procedure(W: TCheckGivenWorld)
      begin
        W.Declare('Given', False);
      end)
    .When('the nested run is executed and its JSON report read', procedure(W: TCheckGivenWorld)
      begin
        W.Execute;
      end)
    .&Then('its error names the Given, and says the precondition was not met', procedure(W: TCheckGivenWorld)
      begin
        Expect(W.Json).ToContain('"error": "Given the game is saved: Precondition not met: Expected value to be True"');
      end)

.Rule('CheckGiven checks a Given: in a When or a Then it is an error, even when its value holds')

  .ScenarioOutline('CheckGiven in a <Where> step')
    .Given('a nested scenario that calls CheckGiven in its <Where>, on a value that holds', procedure(W: TCheckGivenWorld)
      begin
        W.Declare(W.Where, True);
      end)
    .When('the nested run is executed and its JSON report read', procedure(W: TCheckGivenWorld)
      begin
        W.Execute;
      end)
    .&Then('the scenario fails, and the report says that CheckGiven is for a Given', procedure(W: TCheckGivenWorld)
      begin
        Expect(W.Outcome).ToStartWith('1 failed, 0 passed');
        Expect(W.Json).ToContain('CheckGiven checks the state a Given names');
      end)
    .Examples(
      [['Where'],
       ['When'],
       ['Then']]);

end.
