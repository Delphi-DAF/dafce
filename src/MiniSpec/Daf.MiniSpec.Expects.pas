unit Daf.MiniSpec.Expects;

interface
uses
  System.SysUtils,
  System.Math,
  Daf.MiniSpec.Types;

type
  ExpectFail = class(Exception);
  /// <summary>
  /// A CheckGiven that does not hold: the Given did not reach the state it names. It fails the
  /// scenario at that Given, like any failed check.
  /// </summary>
  EPreconditionNotMet = class(ExpectFail);

  /// <summary>
  /// Tipo para capturar una excepción lanzada por un procedimiento
  /// </summary>
  TExceptionCapture = record
  strict private
    FExceptionClass: ExceptClass;
    FExceptionMessage: string;
    FWasRaised: Boolean;
  public
    constructor Create(Proc: TProc); overload;
    constructor Create(E: Exception); overload;
    constructor CreateFrom(const Captured: TCapturedRaise);
    property WasRaised: Boolean read FWasRaised;
    property ExceptionClass: ExceptClass read FExceptionClass;
    property ExceptionMessage: string read FExceptionMessage;
  end;

  TExpect = record
  strict private
    FValue: Variant;
    FPrecondition: Boolean;
    function Failure(const Text: string): ExpectFail; overload;
    function Failure(const TextFmt: string; const Args: array of const): ExpectFail; overload;
  public
    class function Fail(Text: string): ExpectFail;overload;static;
    class function Fail(TextFmt: string; Args: array of const): ExpectFail;overload;static;
    constructor Create(const AValue: Variant);
    /// <summary>
    /// The check of a Given: a mismatch is reported as a precondition not met. CheckGiven builds it.
    /// </summary>
    class function Precondition(const AValue: Variant): TExpect; static;
    procedure ToEqual(const AExpected: Variant); overload;
    procedure ToEqual<T>(const AExpected: T); overload;
    procedure ToNotEqual(const AExpected: Variant); overload;
    procedure ToNotEqual<T>(const AExpected: T); overload;
    procedure ToBeGreaterThan(const Value: Variant);
    procedure ToBeGreaterOrEqual(const AExpected: Variant);
    procedure ToBeLessOrEqual(const AExpected: Variant);
    procedure ToBeLessThan(const AExpected: Variant);
    procedure ToBeTrue;
    procedure ToBeFalse;
    procedure ToBeEmpty;
    procedure ToBeNull;
    procedure ToNotBeNull;
    procedure ToContain(const SubStr: string);
    procedure ToStartWith(const Prefix: string);
    procedure ToEndWith(const Suffix: string);
    procedure ToMatch(const Pattern: string);
    procedure ToHaveCount(Expected: Integer);
    /// <summary>
    /// Verifica que el valor esté cerca del esperado dentro de una tolerancia absoluta
    /// </summary>
    procedure ToBeCloseTo(const Expected: Double; Tolerance: Double = 0.0001);
    /// <summary>
    /// Verifica que el valor esté dentro de un porcentaje del esperado
    /// </summary>
    procedure ToBeWithinPercent(const Expected: Double; Percent: Double);
    /// <summary>
    /// Verifica que el valor esté en el rango [Min, Max] (inclusivo)
    /// </summary>
    procedure ToBeBetween(const Min, Max: Variant);
  end;

  TExpectException = record
  strict private
    FCapture: TExceptionCapture;
  public
    constructor Create(const ACapture: TExceptionCapture);
    /// <summary>
    /// Verifica que se lanzó una excepción (de cualquier tipo)
    /// </summary>
    procedure ToBeAny;
    /// <summary>
    /// Verifica que se lanzó una excepción del tipo especificado
    /// </summary>
    procedure ToBe(ExceptClass: ExceptClass);overload;
    /// <summary>
    /// Verifica que se lanzó una excepción del tipo genérico especificado
    /// </summary>
    procedure ToBe<T: Exception>;overload;
    /// <summary>
    /// Verifica que se lanzó una excepción con el mensaje indicado (substring)
    /// </summary>
    procedure ToHaveMessage(const Msg: string);
    /// <summary>
    /// Verifica que el mensaje de la excepción matchea el patrón regex
    /// </summary>
    procedure ToMatchMessage(const Pattern: string);
    /// <summary>
    /// Verifica que NO se lanzó ninguna excepción
    /// </summary>
    procedure ToBeNone;
  end;

implementation
uses
  System.Rtti,
  System.StrUtils,
  System.Variants,
  System.RegularExpressions;

procedure CheckNoPendingException;
var
  Scenario: IScenario;
  Captured: TCapturedRaise;
begin
  Scenario := GetCurrentScenario;
  if Assigned(Scenario) then
  begin
    Captured := Scenario.CapturedRaise;
    if Captured.WasRaised then
      raise ExpectFail.CreateFmt(
        'Unhandled exception from When step: %s. Verify it with ExpectException(Raised).',
        [Captured.ExceptionMessage]);
  end;
end;

{ TExceptionCapture }

constructor TExceptionCapture.Create(Proc: TProc);
begin
  FWasRaised := False;
  FExceptionClass := nil;
  FExceptionMessage := '';
  try
    Proc;
  except
    on E: Exception do
    begin
      FWasRaised := True;
      FExceptionClass := ExceptClass(E.ClassType);
      FExceptionMessage := E.Message;
    end;
  end;
end;

constructor TExceptionCapture.Create(E: Exception);
begin
  if Assigned(E) then
  begin
    FWasRaised := True;
    FExceptionClass := ExceptClass(E.ClassType);
    FExceptionMessage := E.Message;
  end
  else
  begin
    FWasRaised := False;
    FExceptionClass := nil;
    FExceptionMessage := '';
  end;
end;

constructor TExceptionCapture.CreateFrom(const Captured: TCapturedRaise);
begin
  FWasRaised := Captured.WasRaised;
  FExceptionClass := Captured.ExceptionClass;
  FExceptionMessage := Captured.ExceptionMessage;
end;

{ TExpect }

class function TExpect.Fail(Text: string): ExpectFail;
begin
  Result := ExpectFail.Create(Text);
end;

class function TExpect.Fail(TextFmt: string; Args: array of const): ExpectFail;
begin
  Result := ExpectFail.CreateFmt(TextFmt, Args);
end;

constructor TExpect.Create(const AValue: Variant);
begin
  CheckNoPendingException;
  FValue := AValue;
  FPrecondition := False;
end;

class function TExpect.Precondition(const AValue: Variant): TExpect;
begin
  Result.FValue := AValue;
  Result.FPrecondition := True;
end;

function TExpect.Failure(const Text: string): ExpectFail;
begin
  if FPrecondition then
    Result := EPreconditionNotMet.Create('Precondition not met: ' + Text)
  else
    Result := ExpectFail.Create(Text);
end;

function TExpect.Failure(const TextFmt: string; const Args: array of const): ExpectFail;
begin
  Result := Failure(Format(TextFmt, Args));
end;

procedure TExpect.ToEqual(const AExpected: Variant);
begin
  if FValue <> AExpected then
    raise Failure('Expected %s but got %s', [VarToStr(AExpected), VarToStr(FValue)]);
end;

procedure TExpect.ToEqual<T>(const AExpected: T);
begin
  ToEqual(TValue.From<T>(AExpected).AsVariant);
end;

procedure TExpect.ToNotEqual(const AExpected: Variant);
begin
  if FValue = AExpected then
    raise Failure('Expected value to not equal %s', [VarToStr(AExpected)]);
end;

procedure TExpect.ToNotEqual<T>(const AExpected: T);
begin
  ToNotEqual(TValue.From<T>(AExpected).AsVariant);
end;

procedure TExpect.ToBeLessThan(const AExpected: Variant);
begin
  if not (FValue < AExpected) then
    raise Failure('Expected less than %s but got %s', [VarToStr(AExpected), VarToStr(FValue)]);
end;

procedure TExpect.ToBeLessOrEqual(const AExpected: Variant);
begin
  if not (FValue <= AExpected) then
    raise Failure('Expected less or equal to %s but got %s', [VarToStr(AExpected), VarToStr(FValue)]);
end;

procedure TExpect.ToBeGreaterOrEqual(const AExpected: Variant);
begin
  if not (FValue >= AExpected) then
    raise Failure('Expected greater or equal to %s but got %s', [VarToStr(AExpected), VarToStr(FValue)]);
end;

procedure TExpect.ToBeTrue;
begin
  if not FValue then
    raise Failure('Expected value to be True');
end;

procedure TExpect.ToBeFalse;
begin
  if FValue then
    raise Failure('Expected value to be False');
end;

procedure TExpect.ToBeGreaterThan(const Value: Variant);
begin
  if FValue <= Value then
    raise Failure('Expected greater than %s but got %s', [VarToStr(Value), VarToStr(FValue)]);
end;

procedure TExpect.ToBeNull;
begin
  if not VarIsNull(FValue) then
    raise Failure('Expected value to be Null');
end;

procedure TExpect.ToNotBeNull;
begin
  if VarIsNull(FValue) then
    raise Failure('Expected value to not be Null');
end;

procedure TExpect.ToContain(const SubStr: string);
begin
  if not ContainsText(VarToStr(FValue), SubStr) then
    raise Failure('Expected "%s" to contain "%s"', [VarToStr(FValue), SubStr]);
end;

procedure TExpect.ToStartWith(const Prefix: string);
var
  S: string;
begin
  S := VarToStr(FValue);
  if not S.StartsWith(Prefix, True) then
    raise Failure('Expected "%s" to start with "%s"', [S, Prefix]);
end;

procedure TExpect.ToEndWith(const Suffix: string);
var
  S: string;
begin
  S := VarToStr(FValue);
  if not S.EndsWith(Suffix, True) then
    raise Failure('Expected "%s" to end with "%s"', [S, Suffix]);
end;

procedure TExpect.ToMatch(const Pattern: string);
var
  S: string;
begin
  S := VarToStr(FValue);
  if not TRegEx.IsMatch(S, Pattern) then
    raise Failure('Expected "%s" to match pattern "%s"', [S, Pattern]);
end;

procedure TExpect.ToBeEmpty;
begin
  if not VarIsEmpty(FValue) and (VarToStr(FValue) <> '') then
    raise Failure('Expected value to be empty');
end;

procedure TExpect.ToBeBetween(const Min, Max: Variant);
begin
  if (FValue < Min) or (FValue > Max) then
    raise Failure('Expected %s to be between %s and %s', [VarToStr(FValue), VarToStr(Min), VarToStr(Max)]);
end;

procedure TExpect.ToHaveCount(Expected: Integer);
begin
  if VarArrayDimCount(FValue) = 0 then
    raise Failure('Expected array value');
  if VarArrayHighBound(FValue, 1) - VarArrayLowBound(FValue, 1) + 1 <> Expected then
    raise Failure('Expected count %d but got %d', [Expected, VarArrayHighBound(FValue, 1) - VarArrayLowBound(FValue, 1) + 1]);
end;

procedure TExpect.ToBeCloseTo(const Expected: Double; Tolerance: Double);
var
  Actual: Double;
  Diff: Double;
begin
  Actual := FValue;
  Diff := Abs(Actual - Expected);
  if Diff > Tolerance then
    raise Failure('Expected %g to be close to %g (tolerance: %g, diff: %g)',
      [Actual, Expected, Tolerance, Diff]);
end;

procedure TExpect.ToBeWithinPercent(const Expected: Double; Percent: Double);
var
  Tolerance: Double;
begin
  Tolerance := Abs(Expected * Percent / 100);
  ToBeCloseTo(Expected, Tolerance);
end;

{ TExpectException }

constructor TExpectException.Create(const ACapture: TExceptionCapture);
begin
  FCapture := ACapture;
end;

procedure TExpectException.ToBeAny;
begin
  if not FCapture.WasRaised then
    raise TExpect.Fail('Expected an exception to be raised');
end;

procedure TExpectException.ToBe(ExceptClass: ExceptClass);
begin
  if not FCapture.WasRaised then
    raise TExpect.Fail('Expected exception of type %s but none was raised', [ExceptClass.ClassName]);
  if not FCapture.ExceptionClass.InheritsFrom(ExceptClass) then
    raise TExpect.Fail('Expected exception of type %s but got %s',
      [ExceptClass.ClassName, FCapture.ExceptionClass.ClassName]);
end;

procedure TExpectException.ToBe<T>;
begin
  ToBe(T);
end;

procedure TExpectException.ToHaveMessage(const Msg: string);
begin
  if not FCapture.WasRaised then
    raise TExpect.Fail('Expected exception with message "%s" but none was raised', [Msg]);
  if not ContainsText(FCapture.ExceptionMessage, Msg) then
    raise TExpect.Fail('Expected exception message to contain "%s" but got "%s"',
      [Msg, FCapture.ExceptionMessage]);
end;

procedure TExpectException.ToMatchMessage(const Pattern: string);
begin
  if not FCapture.WasRaised then
    raise TExpect.Fail('Expected exception with message matching "%s" but none was raised', [Pattern]);
  if not TRegEx.IsMatch(FCapture.ExceptionMessage, Pattern) then
    raise TExpect.Fail('Expected exception message to match "%s" but got "%s"',
      [Pattern, FCapture.ExceptionMessage]);
end;

procedure TExpectException.ToBeNone;
begin
  if FCapture.WasRaised then
    raise TExpect.Fail('Expected no exception but got %s: %s',
      [FCapture.ExceptionClass.ClassName, FCapture.ExceptionMessage]);
end;

end.
