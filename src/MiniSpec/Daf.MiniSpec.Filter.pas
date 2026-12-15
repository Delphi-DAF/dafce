unit Daf.MiniSpec.Filter;

interface

uses
  System.SysUtils,
  System.StrUtils,
  Daf.MiniSpec.Types;

type
  /// <summary>
  /// Contexto para evaluar filtros de specs.
  /// Contiene toda la información necesaria para matching.
  /// </summary>
  TSpecFilterContext = record
    Tags: TSpecTags;
    FeatureTitle: string;
    ScenarioDescription: string;
    RuleDescription: string;
    Category: string;
    class function FromScenario(const Scenario: IScenario): TSpecFilterContext; static;
  end;

  /// <summary>
  /// Parsea y evalúa expresiones de filtro de specs.
  /// Sintaxis soportada:
  ///   @tag           - tiene el tag
  ///   ~@tag          - NO tiene el tag (negación)
  ///   not @tag       - NO tiene el tag (alternativa)
  ///   Feat:texto     - Feature title contiene texto (case-insensitive)
  ///   Scen:texto     - Scenario description contiene texto
  ///   Rule:texto     - Rule description contiene texto
  ///   Cat:texto      - Category contiene texto
  ///   @a and @b      - tiene ambos
  ///   @a or @b       - tiene alguno
  ///   @a,@b          - atajo para OR
  ///   (expr) and ~@c - expresiones con paréntesis
  /// </summary>
  TSpecFilter = record
  private type
    TTokenKind = (tkTag, tkFeature, tkScenario, tkRule, tkCategory,
                  tkNot, tkAnd, tkOr, tkLParen, tkRParen, tkEOF);
    TToken = record
      Kind: TTokenKind;
      Value: string;
    end;
    TNodeKind = (nkTag, nkFeature, nkScenario, nkRule, nkCategory, nkNot, nkAnd, nkOr);
    PNode = ^TNode;
    TNode = record
      Kind: TNodeKind;
      Value: string;
      Left, Right: PNode;
    end;
  private
    FExpression: string;
    FRoot: PNode;
    FTokens: TArray<TToken>;
    FTokenIndex: Integer;
    class function Tokenize(const Expr: string): TArray<TToken>; static;
    /// El token como se escribe, para nombrarlo en un error.
    class function TokenText(const Token: TToken): string; static;
    function CurrentToken: TToken;
    procedure Advance;
    function ParseOr: PNode;
    function ParseAnd: PNode;
    function ParseUnary: PNode;
    function ParsePrimary: PNode;
    function NewNode(Kind: TNodeKind; const Value: string = ''; Left: PNode = nil; Right: PNode = nil): PNode;
    function EvalNode(Node: PNode; const Context: TSpecFilterContext): Boolean;
    class procedure FreeNode(Node: PNode); static;
  public
    class function Parse(const Expression: string): TSpecFilter; static;
    function IsEmpty: Boolean;
    function Matches(const Context: TSpecFilterContext): Boolean;
    function MatchesTags(const Tags: TSpecTags): Boolean;
    procedure Free;
  end;

implementation

{ TSpecFilterContext }

class function TSpecFilterContext.FromScenario(const Scenario: IScenario): TSpecFilterContext;
var
  Parent: ISpecItem;
  Feature: IFeature;
  Rule: IRule;
begin
  Result.Tags := Scenario.EffectiveTags;
  Result.ScenarioDescription := Scenario.Description;
  Result.RuleDescription := '';
  Result.FeatureTitle := '';
  Result.Category := '';

  // Navegar hacia arriba para obtener Rule y Feature
  Parent := Scenario.Parent;
  while Assigned(Parent) do
  begin
    if Supports(Parent, IRule, Rule) then
    begin
      if Rule.Kind = sikRule then
        Result.RuleDescription := Rule.Description;
      Parent := Rule.Feature as ISpecItem;
    end
    else if Supports(Parent, IFeature, Feature) then
    begin
      Result.FeatureTitle := Feature.Title;
      Result.Category := Feature.Category;
      Break;
    end
    else
      Parent := Parent.Parent;
  end;
end;

{ TSpecFilter }

class function TSpecFilter.Parse(const Expression: string): TSpecFilter;
begin
  Result.FExpression := Trim(Expression);
  Result.FRoot := nil;
  Result.FTokenIndex := 0;

  if Result.FExpression.IsEmpty then
    Exit;

  // Reemplazar comas por OR para sintaxis abreviada
  var NormalizedExpr := StringReplace(Result.FExpression, ',', ' or ', [rfReplaceAll]);
  Result.FTokens := Tokenize(NormalizedExpr);
  Result.FTokenIndex := 0;
  Result.FRoot := Result.ParseOr;
  // Lo que sobra tras una expresión completa no se ignora: se elegirían otros escenarios que los
  // escritos. Con -f sale antes, como un paréntesis sin cerrar, porque la ejecución envuelve el
  // filtro entre paréntesis; con --query, aquí.
  if Result.CurrentToken.Kind <> tkEOF then
  begin
    var Extra := TokenText(Result.CurrentToken);
    Result.Free;
    raise Exception.CreateFmt('Unexpected "%s" after a complete filter expression', [Extra]);
  end;
end;

function TSpecFilter.IsEmpty: Boolean;
begin
  Result := FExpression.IsEmpty;
end;

function TSpecFilter.Matches(const Context: TSpecFilterContext): Boolean;
begin
  if FRoot = nil then
    Result := True
  else
    Result := EvalNode(FRoot, Context);
end;

function TSpecFilter.MatchesTags(const Tags: TSpecTags): Boolean;
var
  Ctx: TSpecFilterContext;
begin
  Ctx := Default(TSpecFilterContext);
  Ctx.Tags := Tags;
  Result := Matches(Ctx);
end;

procedure TSpecFilter.Free;
begin
  FreeNode(FRoot);
  FRoot := nil;
  FTokens := nil;
end;

class function TSpecFilter.Tokenize(const Expr: string): TArray<TToken>;
var
  Tokens: TArray<TToken>;
  i, Len: Integer;

  procedure AddToken(Kind: TTokenKind; const Value: string = '');
  begin
    SetLength(Tokens, Length(Tokens) + 1);
    Tokens[High(Tokens)].Kind := Kind;
    Tokens[High(Tokens)].Value := Value;
  end;

  procedure SkipWhitespace;
  begin
    while (i <= Len) and (Expr[i] = ' ') do
      Inc(i);
  end;

  function ReadUntilSpace: string;
  var
    StartPos: Integer;
  begin
    StartPos := i;
    // Leer hasta espacio, paréntesis o fin
    while (i <= Len) and not CharInSet(Expr[i], [' ', '(', ')']) do
      Inc(i);
    Result := Copy(Expr, StartPos, i - StartPos);
  end;

begin
  Tokens := nil;
  i := 1;
  Len := Length(Expr);

  while i <= Len do
  begin
    SkipWhitespace;
    if i > Len then Break;

    // Paréntesis
    if Expr[i] = '(' then
    begin
      AddToken(tkLParen);
      Inc(i);
    end
    else if Expr[i] = ')' then
    begin
      AddToken(tkRParen);
      Inc(i);
    end
    // Negación con ~
    else if Expr[i] = '~' then
    begin
      AddToken(tkNot);
      Inc(i);
    end
    // Tag @xxx
    else if Expr[i] = '@' then
    begin
      Inc(i); // Saltar el @
      var StartPos := i;
      while (i <= Len) and CharInSet(Expr[i], ['a'..'z', 'A'..'Z', '0'..'9', '_', '-']) do
        Inc(i);
      AddToken(tkTag, Copy(Expr, StartPos, i - StartPos));
    end
    // Filtros Feat:, Scen:, Rule:, Cat:
    else if (i <= Len) and CharInSet(Expr[i], ['a'..'z', 'A'..'Z']) then
    begin
      var StartPos := i;
      while (i <= Len) and CharInSet(Expr[i], ['a'..'z', 'A'..'Z']) do
        Inc(i);
      var Word := LowerCase(Copy(Expr, StartPos, i - StartPos));

      // Check if it's a filter prefix (followed by :)
      if (i <= Len) and (Expr[i] = ':') then
      begin
        Inc(i); // Skip :
        var FilterValue := ReadUntilSpace;
        if Word = 'feat' then
          AddToken(tkFeature, FilterValue)
        else if Word = 'scen' then
          AddToken(tkScenario, FilterValue)
        else if Word = 'rule' then
          AddToken(tkRule, FilterValue)
        else if Word = 'cat' then
          AddToken(tkCategory, FilterValue)
        else
          raise Exception.CreateFmt('Filtro desconocido: %s:', [Word]);
      end
      // Keywords: and, or, not
      else if Word = 'and' then
        AddToken(tkAnd)
      else if Word = 'or' then
        AddToken(tkOr)
      else if Word = 'not' then
        AddToken(tkNot)
      else
        raise Exception.CreateFmt('Unexpected token in filter expression: %s', [Word]);
    end
    else
      raise Exception.CreateFmt('Unexpected character in filter expression: %s', [Expr[i]]);
  end;

  AddToken(tkEOF);
  Result := Tokens;
end;

class function TSpecFilter.TokenText(const Token: TToken): string;
begin
  case Token.Kind of
    tkTag: Result := '@' + Token.Value;
    tkFeature: Result := 'Feat:' + Token.Value;
    tkScenario: Result := 'Scen:' + Token.Value;
    tkRule: Result := 'Rule:' + Token.Value;
    tkCategory: Result := 'Cat:' + Token.Value;
    tkNot: Result := 'not';
    tkAnd: Result := 'and';
    tkOr: Result := 'or';
    tkLParen: Result := '(';
    tkRParen: Result := ')';
  else
    Result := '';
  end;
end;

function TSpecFilter.CurrentToken: TToken;
begin
  if FTokenIndex < Length(FTokens) then
    Result := FTokens[FTokenIndex]
  else
  begin
    Result.Kind := tkEOF;
    Result.Value := '';
  end;
end;

procedure TSpecFilter.Advance;
begin
  if FTokenIndex < Length(FTokens) then
    Inc(FTokenIndex);
end;

function TSpecFilter.NewNode(Kind: TNodeKind; const Value: string; Left, Right: PNode): PNode;
begin
  New(Result);
  Result.Kind := Kind;
  Result.Value := Value;
  Result.Left := Left;
  Result.Right := Right;
end;

// Un error a mitad de la expresión sale por excepción, y lo ya construido solo lo tiene la función
// que lo construyó: cada una libera lo suyo antes de dejarla pasar.

function TSpecFilter.ParseOr: PNode;
var
  Right: PNode;
begin
  Result := ParseAnd;
  while CurrentToken.Kind = tkOr do
  begin
    Advance;
    try
      Right := ParseAnd;
    except
      FreeNode(Result);
      raise;
    end;
    Result := NewNode(nkOr, '', Result, Right);
  end;
end;

function TSpecFilter.ParseAnd: PNode;
var
  Right: PNode;
begin
  Result := ParseUnary;
  while CurrentToken.Kind = tkAnd do
  begin
    Advance;
    try
      Right := ParseUnary;
    except
      FreeNode(Result);
      raise;
    end;
    Result := NewNode(nkAnd, '', Result, Right);
  end;
end;

function TSpecFilter.ParseUnary: PNode;
begin
  if CurrentToken.Kind = tkNot then
  begin
    Advance;
    Result := NewNode(nkNot, '', ParseUnary, nil);
  end
  else
    Result := ParsePrimary;
end;

function TSpecFilter.ParsePrimary: PNode;
begin
  case CurrentToken.Kind of
    tkTag:
      begin
        Result := NewNode(nkTag, CurrentToken.Value);
        Advance;
      end;
    tkFeature:
      begin
        Result := NewNode(nkFeature, CurrentToken.Value);
        Advance;
      end;
    tkScenario:
      begin
        Result := NewNode(nkScenario, CurrentToken.Value);
        Advance;
      end;
    tkRule:
      begin
        Result := NewNode(nkRule, CurrentToken.Value);
        Advance;
      end;
    tkCategory:
      begin
        Result := NewNode(nkCategory, CurrentToken.Value);
        Advance;
      end;
    tkLParen:
      begin
        Advance;
        Result := ParseOr;
        if CurrentToken.Kind <> tkRParen then
        begin
          FreeNode(Result);
          raise Exception.Create('Expected ) in filter expression');
        end;
        Advance;
      end;
    tkEOF:
      raise Exception.Create('Unexpected end of the filter expression');
  else
    raise Exception.CreateFmt('Unexpected "%s" in filter expression', [TokenText(CurrentToken)]);
  end;
end;

function TSpecFilter.EvalNode(Node: PNode; const Context: TSpecFilterContext): Boolean;
begin
  if Node = nil then
    Exit(True);

  case Node.Kind of
    nkTag:
      Result := Context.Tags.Contains(Node.Value);
    nkFeature:
      Result := ContainsText(Context.FeatureTitle, Node.Value);
    nkScenario:
      Result := ContainsText(Context.ScenarioDescription, Node.Value);
    nkRule:
      Result := ContainsText(Context.RuleDescription, Node.Value);
    nkCategory:
      Result := ContainsText(Context.Category, Node.Value);
    nkNot:
      Result := not EvalNode(Node.Left, Context);
    nkAnd:
      Result := EvalNode(Node.Left, Context) and EvalNode(Node.Right, Context);
    nkOr:
      Result := EvalNode(Node.Left, Context) or EvalNode(Node.Right, Context);
  else
    Result := False;
  end;
end;

class procedure TSpecFilter.FreeNode(Node: PNode);
begin
  if Node = nil then Exit;
  FreeNode(Node.Left);
  FreeNode(Node.Right);
  Dispose(Node);
end;

end.
