unit TagList.Feat;

// -t lista cuántas features y escenarios tiene la suite y en cuántos elementos sale cada tag, sin
// ejecutar nada. El recuento vive en TMiniSpec.CountTags, que recibe la suite: así se cuenta un árbol
// montado para la spec, y no el de la suite que la ejecuta.

interface

implementation

uses
  System.SysUtils,
  System.Generics.Collections,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner;

type
  /// Da acceso a CountTags, que es de TMiniSpec y no se publica.
  TTagCountingMiniSpec = class(TMiniSpec)
  end;

  TPlainWorld = class
  end;

  TTagListWorld = class
  strict private
    FRun: TSpecRun;
  public
    FeatureCount: Integer;
    ScenarioCount: Integer;
    Tags: TArray<TPair<string, Integer>>;
    constructor Create;
    destructor Destroy; override;
    procedure Count;
    /// Los tags contados, «tag=veces» separados por espacios.
    function TagLine: string;
    property Run: TSpecRun read FRun;
  end;

constructor TTagListWorld.Create;
begin
  inherited;
  FRun := TSpecRun.Create('Nested');
end;

destructor TTagListWorld.Destroy;
begin
  FRun.Free;
  inherited;
end;

procedure TTagListWorld.Count;
begin
  Tags := TTagCountingMiniSpec.CountTags(FRun.Suite, FeatureCount, ScenarioCount);
end;

function TTagListWorld.TagLine: string;
begin
  Result := '';
  for var Pair in Tags do
    Result := Result + Format('%s=%d ', [Pair.Key, Pair.Value]);
  Result := Result.Trim;
end;

procedure ScenarioOutsideAndTwoInsideARule(W: TTagListWorld);
begin
  Feature('Mixed @f', W.Run.Suite)
    .UseWorld<TPlainWorld>
    .Scenario('Outside @s')
      .When('it runs', procedure(P: TPlainWorld) begin end)
    .Rule('A rule @r')
      .Scenario('Inside @s')
        .When('it runs', procedure(P: TPlainWorld) begin end)
      .Scenario('Also inside @t')
        .When('it runs', procedure(P: TPlainWorld) begin end);
end;

initialization

Feature('''
Tag listing @tag-list

  As whoever looks for what to filter by
  I want -t to count every scenario and every tag, also inside rules
  So the count I read is the suite I have
''')

.UseWorld<TTagListWorld>

.Scenario('The scenarios inside a rule are counted')
  .Given('a feature with one scenario outside any rule and two inside a rule',
    ScenarioOutsideAndTwoInsideARule)
  .When('its tags are counted', procedure(W: TTagListWorld)
    begin
      W.Count;
    end)
  .&Then('it counts one feature and three scenarios', procedure(W: TTagListWorld)
    begin
      Expect(W.FeatureCount).ToEqual(1);
      Expect(W.ScenarioCount).ToEqual(3);
    end)

.Scenario('The tags of a rule and of its scenarios are counted')
  .Given('a feature with one scenario outside any rule and two inside a rule',
    ScenarioOutsideAndTwoInsideARule)
  .When('its tags are counted', procedure(W: TTagListWorld)
    begin
      W.Count;
    end)
  .&Then('each tag counts the elements it is written on, in tag order', procedure(W: TTagListWorld)
    begin
      Expect(W.TagLine).ToEqual('f=1 r=1 s=2 t=1');
    end)

end.
