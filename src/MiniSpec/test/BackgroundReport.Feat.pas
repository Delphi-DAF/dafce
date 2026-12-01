unit BackgroundReport.Feat;

// Lo que el runner informa de un Background lo reciben todos los reporters por el mismo camino: la
// consola, el JSON, el .feature exportado y el panel. Por eso estas specs lo leen con un listener que
// anota lo que recibe, y no con uno de los reporters. Las ejecuciones son anidadas para no tocar la
// suite de fuera.

interface

implementation

uses
  System.SysUtils,
  System.Classes,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  TPlainWorld = class end;

  /// Anota cada elemento que recibe, como «Palabra: descripcion».
  TItemRecorder = class(TCustomListener)
  strict private
    FItems: TStringList;
  public
    constructor Create;
    destructor Destroy; override;
    procedure OnItem(const Context: IRunContext; const Item: ISpecItem); override;
    /// Los elementos en el orden en que llegaron, separados por « | ».
    function Sequence: string;
    /// Cuantos elementos son del tipo AKeyWord.
    function CountOf(const AKeyWord: string): Integer;
  end;

  TBackgroundReportWorld = class
  strict private
    FRun: TSpecRun;
    // La mantiene viva la ejecucion, que guarda su interfaz: esta referencia es para leerla.
    FRecorder: TItemRecorder;
  public
    constructor Create;
    destructor Destroy; override;
    property Run: TSpecRun read FRun;
    property Recorder: TItemRecorder read FRecorder;
  end;

constructor TItemRecorder.Create;
begin
  inherited Create;
  FItems := TStringList.Create;
end;

destructor TItemRecorder.Destroy;
begin
  FItems.Free;
  inherited;
end;

procedure TItemRecorder.OnItem(const Context: IRunContext; const Item: ISpecItem);
begin
  FItems.Add((Item.KeyWord + ': ' + Item.Description).Trim);
end;

function TItemRecorder.Sequence: string;
begin
  Result := string.Join(' | ', FItems.ToStringArray);
end;

function TItemRecorder.CountOf(const AKeyWord: string): Integer;
begin
  Result := 0;
  for var Line in FItems do
    if Line.StartsWith(AKeyWord + ':') then
      Inc(Result);
end;

constructor TBackgroundReportWorld.Create;
begin
  inherited;
  FRun := TSpecRun.Create('Nested');
  FRecorder := TItemRecorder.Create;
  FRun.AddListener(FRecorder);
end;

destructor TBackgroundReportWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

initialization

Feature('''
The Background in the report @background-report

  As whoever reads the result of a suite
  I want the Background of a feature in the report whenever it prepared a scenario
  So the report says how each scenario was prepared, and an exported .feature keeps its Background
''')

.UseWorld<TBackgroundReportWorld>

.Rule('The Background of a feature is reported once, before its rules, wherever its scenarios are')

  .Scenario('A feature whose scenarios are all inside rules reports its Background')
    .Given('a run with a feature whose Background has one step, and whose only scenario is inside a rule',
      procedure(W: TBackgroundReportWorld)
      begin
        Feature('All of it in rules', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Background
            .Given('the environment is set up', procedure(P: TPlainWorld) begin end)
          .Rule('A rule')
            .Scenario('Inside')
              .When('it uses the environment', procedure(P: TPlainWorld) begin end);
      end)
    .When('the suite is executed', procedure(W: TBackgroundReportWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the report goes from the feature to its Background and its step, and then to the rule',
      procedure(W: TBackgroundReportWorld)
      begin
        Expect(W.Recorder.Sequence).ToEqual('Feature: All of it in rules | Background: | ' +
          'Given: the environment is set up | Rule: A rule | Scenario: Inside | When: it uses the environment');
      end)

  .Scenario('A feature with scenarios outside and inside rules reports its Background once')
    .Given('a run with a feature whose Background has one step, a scenario outside any rule, and a rule with another',
      procedure(W: TBackgroundReportWorld)
      begin
        Feature('Some of it in rules', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Background
            .Given('the environment is set up', procedure(P: TPlainWorld) begin end)
          .Scenario('Outside')
            .When('it uses the environment', procedure(P: TPlainWorld) begin end)
          .Rule('A rule')
            .Scenario('Inside')
              .When('it uses the environment', procedure(P: TPlainWorld) begin end);
      end)
    .When('the suite is executed', procedure(W: TBackgroundReportWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the report has one Background', procedure(W: TBackgroundReportWorld)
      begin
        Expect(W.Recorder.CountOf('Background')).ToEqual(1);
      end)

.Rule('A Background that prepared no scenario is not reported')

  .Scenario('A feature that fails before its first scenario reports no Background')
    .Given('a run with a feature whose Before hook throws, with a Background and its only scenario inside a rule',
      procedure(W: TBackgroundReportWorld)
      begin
        Feature('Its Before hook throws', W.Run.Suite)
          .UseWorld<TPlainWorld>
          .Before('the hook that blows up', procedure
            begin
              raise Exception.Create('the Before hook of the feature blew up');
            end)
          .Background
            .Given('the environment is set up', procedure(P: TPlainWorld) begin end)
          .Rule('A rule')
            .Scenario('Inside')
              .When('it uses the environment', procedure(P: TPlainWorld) begin end);
      end)
    .When('the suite is executed', procedure(W: TBackgroundReportWorld)
      begin
        W.Run.Execute;
      end)
    .&Then('the feature is in the report, and no Background', procedure(W: TBackgroundReportWorld)
      begin
        Expect(Format('%d feature, %d Background',
          [W.Recorder.CountOf('Feature'), W.Recorder.CountOf('Background')])).ToEqual('1 feature, 0 Background');
      end);

end.
