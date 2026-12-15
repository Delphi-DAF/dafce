unit RunTime.Feat;

// Lo que tarda una ejecución lo leen el resumen de consola (« | N ms | »), el informe JUnit y el panel
// Live, y todos lo sacan de la suite. Se prueba con una ejecución anidada cuyo único escenario espera un
// tiempo conocido: la duración tiene que ser al menos esa.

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

end.
