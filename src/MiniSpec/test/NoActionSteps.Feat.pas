unit NoActionSteps.Feat;

// Un paso marcado NoAction no ejecuta su cuerpo y deja seguir a los de detrás, así que el escenario
// sale en verde, a diferencia de uno Pending. Las ejecuciones son anidadas para que cada escenario lo
// compruebe en su Then: un hook de la feature solo puede juzgarlos todos juntos, y en una ejecución
// filtrada juzga los que no corrieron.

interface

implementation

uses
  System.SysUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  /// Los pasos que ejecutaron su cuerpo en la ejecución anidada, en orden. Es de clase porque el
  /// World de la ejecución anidada ya no existe cuando se lee.
  TStepTrace = class
  public
    class var Text: string;
    class procedure Note(const What: string); static;
  end;

  TPlainWorld = class
  end;

  TNoActionWorld = class
  strict private
    FRun: TSpecRun;
  public
    Ran: string;
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
  end;

class procedure TStepTrace.Note(const What: string);
begin
  if Text <> '' then
    Text := Text + ' | ';
  Text := Text + What;
end;

constructor TNoActionWorld.Create;
begin
  inherited;
  TStepTrace.Text := '';
  FRun := TSpecRun.Create('Nested');
end;

destructor TNoActionWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

initialization

Feature('''
NoAction Steps @noaction

  As a test author
  I want to mark steps as no-action (descriptive only)
  So I can have steps that appear in reports but don't need implementation
''')

.UseWorld<TNoActionWorld>

.Scenario('NoAction Given allows When and Then to execute')
  .Given('a run with a scenario whose Given is marked as no-action', procedure(W: TNoActionWorld)
    begin
      Feature('Its Given is no-action', W.Run.Suite)
        .UseWorld<TPlainWorld>
        .Scenario('It has a no-action Given')
          .Given('a step marked as no-action', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('Given');
            end).NoAction
          .When('it acts', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('When');
            end)
          .&Then('it checks', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('Then');
            end);
    end)
  .When('the run executes', procedure(W: TNoActionWorld)
    begin
      W.Run.Execute;
      W.Ran := TStepTrace.Text;
    end)
  .&Then('the When and the Then ran, and the body of the Given did not', procedure(W: TNoActionWorld)
    begin
      Expect(W.Ran).ToEqual('When | Then');
    end)
  .&And('the scenario passed', procedure(W: TNoActionWorld)
    begin
      Expect(Format('%d passed, %d failed', [W.Run.PassCount, W.Run.FailCount])).ToEqual('1 passed, 0 failed');
    end)

.Scenario('NoAction When allows Then to execute')
  .Given('a run with a scenario whose When is marked as no-action', procedure(W: TNoActionWorld)
    begin
      Feature('Its When is no-action', W.Run.Suite)
        .UseWorld<TPlainWorld>
        .Scenario('It has a no-action When')
          .Given('a normal step', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('Given');
            end)
          .When('a step marked as no-action', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('When');
            end).NoAction
          .&Then('it checks', procedure(P: TPlainWorld)
            begin
              TStepTrace.Note('Then');
            end);
    end)
  .When('the run executes', procedure(W: TNoActionWorld)
    begin
      W.Run.Execute;
      W.Ran := TStepTrace.Text;
    end)
  .&Then('the Given and the Then ran, and the body of the When did not', procedure(W: TNoActionWorld)
    begin
      Expect(W.Ran).ToEqual('Given | Then');
    end)
  .&And('the scenario passed', procedure(W: TNoActionWorld)
    begin
      Expect(Format('%d passed, %d failed', [W.Run.PassCount, W.Run.FailCount])).ToEqual('1 passed, 0 failed');
    end)

;

end.
