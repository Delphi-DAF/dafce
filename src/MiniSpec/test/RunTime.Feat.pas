unit RunTime.Feat;

// Lo que tarda una ejecución lo leen el resumen de consola (« | N ms | »), el informe JUnit y el panel
// Live, y todos lo sacan de la suite. Se prueba con una ejecución anidada cuyo único escenario espera un
// tiempo conocido: la duración tiene que ser al menos esa. Cuándo empezó la ejecución, y cada feature, lo
// leen los informes JSON y JUnit: se prueba con features que apuntan la hora mientras corren.

interface

implementation

uses
  System.SysUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  TPlainWorld = class
  end;

  TRunTimeWorld = class
  strict private
    FRun: TSpecRun;
  public
    // La hora que apunta cada feature mientras corre.
    FirstAt, SecondAt: TDateTime;
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
  end;

constructor TRunTimeWorld.Create;
begin
  inherited;
  FRun := TSpecRun.Create('Nested');
end;

destructor TRunTimeWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

/// Los milisegundos de A a B: negativos si B es anterior.
function MsFrom(const A, B: TDateTime): Int64;
begin
  Result := Round((B - A) * MSecsPerDay);
end;

function StartOf(const Run: TSpecRun; const Index: Integer): TDateTime;
begin
  Result := (Run.Suite.Features[Index] as ISpecItem).RunInfo.StartedAt;
end;

initialization

Feature('''
Run time @run-time

  As whoever reads how long a suite took
  I want the run to note the time it took
  So the summary and the JUnit report say it
''')

.UseWorld<TRunTimeWorld>

.Scenario('A run notes how long it took')
  .Given('a run whose only scenario waits 60 ms', procedure(W: TRunTimeWorld)
    begin
      Feature('Slow', W.Run.Suite)
        .UseWorld<TPlainWorld>
        .Scenario('Waits')
          .When('it waits 60 ms', procedure(P: TPlainWorld)
            begin
              Sleep(60);
            end);
    end)
  .When('the run is executed', procedure(W: TRunTimeWorld)
    begin
      W.Run.Execute;
    end)
  .&Then('it took at least 50 ms', procedure(W: TRunTimeWorld)
    begin
      // 50 y no 60: el reloj de Sleep tiene una resolución de unos 15 ms.
      Expect(W.Run.ElapsedMs).ToBeGreaterOrEqual(50);
    end)

.Scenario('A run notes when it started, and so does each feature')
  .Given('a run whose first feature notes the time and waits 60 ms, and whose second notes the time',
    procedure(W: TRunTimeWorld)
    begin
      Feature('First', W.Run.Suite)
        .UseWorld<TPlainWorld>
        .Scenario('Notes and waits')
          .When('it notes the time and waits 60 ms', procedure(P: TPlainWorld)
            begin
              W.FirstAt := Now;
              Sleep(60);
            end);
      Feature('Second', W.Run.Suite)
        .UseWorld<TPlainWorld>
        .Scenario('Notes')
          .When('it notes the time', procedure(P: TPlainWorld)
            begin
              W.SecondAt := Now;
            end);
    end)
  .When('the run is executed', procedure(W: TRunTimeWorld)
    begin
      W.Run.Execute;
    end)
  // Con cota de arriba: un inicio sin apuntar vale 0, y queda antes de todo.
  .&Then('the run started, and then the first feature, before the first note', procedure(W: TRunTimeWorld)
    begin
      Expect(MsFrom(W.Run.Suite.RunInfo.StartedAt, StartOf(W.Run, 0))).ToBeBetween(0, 5000);
      Expect(MsFrom(StartOf(W.Run, 0), W.FirstAt)).ToBeBetween(0, 5000);
    end)
  .&And('the second feature started at least 50 ms after the first note, and before its own', procedure(W: TRunTimeWorld)
    begin
      Expect(MsFrom(W.FirstAt, StartOf(W.Run, 1))).ToBeBetween(50, 5000);
      Expect(MsFrom(StartOf(W.Run, 1), W.SecondAt)).ToBeBetween(0, 5000);
    end)

end.
