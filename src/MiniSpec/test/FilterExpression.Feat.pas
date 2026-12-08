unit FilterExpression.Feat;

// Una expresión de filtro llega por -f, por el base-filter del .ini y por --query, y se parsea antes
// de elegir ningún escenario. Una mal escrita se rechaza entera: aceptar una parte haría que la
// ejecución eligiera otros escenarios sin decirlo. Y rechazarla no deja memoria reservada. Eso se
// mide contando los bloques que el gestor de memoria tiene dados antes y después de parsear, dentro
// del mismo paso: entre dos pasos el runner reserva lo suyo.

interface

implementation

uses
  System.SysUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Filter,
  Daf.MiniSpec.Runner;

type
  TFilterWorld = class
  strict private
    FOptions: TMiniSpecOptions;
  public
    Expression: string;
    Rejected: Boolean;
    BlocksBefore: Int64;
    BlocksAfter: Int64;
    constructor Create;
    destructor Destroy; override;
    property Options: TMiniSpecOptions read FOptions;
  end;

constructor TFilterWorld.Create;
begin
  inherited;
  FOptions := TMiniSpecOptions.Create;
end;

destructor TFilterWorld.Destroy;
begin
  FOptions.Free;
  inherited;
end;

/// Los bloques que el gestor de memoria tiene dados en este momento, de todos los tamaños.
function AllocatedBlocks: Int64;
var
  State: TMemoryManagerState;
begin
{$WARN SYMBOL_PLATFORM OFF}
  GetMemoryManagerState(State);
{$WARN SYMBOL_PLATFORM ON}
  Result := State.AllocatedMediumBlockCount + State.AllocatedLargeBlockCount;
  for var Small in State.SmallBlockTypeStates do
    Inc(Result, Small.AllocatedBlockCount);
end;

/// Parsea Expression y libera lo parseado; True si el parser la rechaza. Es una función aparte para
/// que el TSpecFilter que devuelve Parse se finalice al volver: si no, sus cadenas seguirían en uso
/// al contar.
function Rejects(const Expression: string): Boolean;
var
  Filter: TSpecFilter;
begin
  try
    Filter := TSpecFilter.Parse(Expression);
    Filter.Free;
    Result := False;
  except
    Result := True;
  end;
end;

procedure ParseAndFree(W: TFilterWorld);
begin
  var Filter := TSpecFilter.Parse(W.Expression);
  Filter.Free;
end;

procedure CountAround(W: TFilterWorld);
begin
  W.BlocksBefore := AllocatedBlocks;
  W.Rejected := Rejects(W.Expression);
  W.BlocksAfter := AllocatedBlocks;
end;

initialization

Feature('''
Filter expression @filter

  As whoever narrows a run with -f, base-filter or --query
  I want a malformed filter expression rejected whole, saying why
  So a typo neither runs other scenarios than I asked nor leaves memory behind
''')

.UseWorld<TFilterWorld>

.Scenario('An unclosed parenthesis is rejected')
  .Given('the filter a run builds from -f "Scen:("', procedure(W: TFilterWorld)
    begin
      W.Options.Filter := 'Scen:(';
      W.Expression := W.Options.EffectiveFilter;
    end)
  .When('it is parsed', ParseAndFree)
  .&Then('it is rejected for the missing parenthesis', procedure(W: TFilterWorld)
    begin
      ExpectException(Raised).ToMatchMessage('Expected \)');
    end)

.Scenario('Rejecting an expression leaves no memory behind')
  .Given('the filter a run builds from -f "Scen:("', procedure(W: TFilterWorld)
    begin
      W.Options.Filter := 'Scen:(';
      W.Expression := W.Options.EffectiveFilter;
    end)
  .When('it is parsed', CountAround)
  .&Then('it is rejected', procedure(W: TFilterWorld)
    begin
      Expect(W.Rejected).ToBeTrue;
    end)
  .&And('the memory in use is what it was before', procedure(W: TFilterWorld)
    begin
      Expect(W.BlocksAfter).ToEqual(W.BlocksBefore);
    end)

// El control del anterior: sin él, un Rejects que diera siempre True, o una cuenta que no viera
// nada, lo pasarían igual.
.Scenario('A well-formed expression is accepted and leaves no memory behind once freed')
  .Given('the expression "@a and (Scen:x or ~@b)"', procedure(W: TFilterWorld)
    begin
      W.Expression := '@a and (Scen:x or ~@b)';
    end)
  .When('it is parsed', CountAround)
  .&Then('it is accepted', procedure(W: TFilterWorld)
    begin
      Expect(W.Rejected).ToBeFalse;
    end)
  .&And('the memory in use is what it was before', procedure(W: TFilterWorld)
    begin
      Expect(W.BlocksAfter).ToEqual(W.BlocksBefore);
    end)

// --query parsea la expresión tal cual, sin envolverla: lo que sobra al final no lo cierra ningún
// paréntesis, y hay que verlo al acabar.
.Scenario('Text left over after a complete expression is rejected')
  .Given('the expression "@a @b"', procedure(W: TFilterWorld)
    begin
      W.Expression := '@a @b';
    end)
  .When('it is parsed', ParseAndFree)
  .&Then('it is rejected naming what was left over', procedure(W: TFilterWorld)
    begin
      ExpectException(Raised).ToMatchMessage('@b');
    end)

.Scenario('An expression that ends too soon is rejected saying so')
  .Given('the expression "@a and"', procedure(W: TFilterWorld)
    begin
      W.Expression := '@a and';
    end)
  .When('it is parsed', ParseAndFree)
  .&Then('it is rejected because it ended', procedure(W: TFilterWorld)
    begin
      ExpectException(Raised).ToMatchMessage('end of the filter expression');
    end)

end.
