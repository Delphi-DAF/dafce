unit GherkinComments.Feat;

// El .feature que exporta el reporter gherkin tiene que decir lo mismo que el que se escribio: cada
// comentario delante del elemento al que acompana, y cada step con la palabra con la que se escribio.
// Las features son anidadas para exportarlas sin tocar la suite de fuera.

interface

implementation

uses
  System.SysUtils,
  System.IOUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.Gherkin;

type
  TPlainWorld = class end;

  TGherkinCommentsWorld = class
  strict private
    FRun: TSpecRun;
    FDir: string;
    // La mantiene viva la ejecucion, que guarda su interfaz: esta referencia es para leerla.
    FGherkin: TGherkinReporter;
    FLines: TArray<string>;
  public
    /// Las columnas de los Scenario Outline.
    Element: string;
    Before: string;
    Step: string;
    Line: string;
    constructor Create;
    destructor Destroy; override;
    procedure DeclareCommented;
    procedure DeclareKeywords;
    procedure ExecuteAndExport;
    /// La linea anterior a la primera que es Element, sin sangria.
    function LineBefore(const AElement: string): string;
    function LastLine: string;
    /// La primera linea que acaba en el texto del step, sin sangria.
    function LineOf(const AStep: string): string;
  end;

constructor TGherkinCommentsWorld.Create;
begin
  inherited;
  FDir := TPath.Combine(TPath.GetTempPath, 'minispec-gherkin-comments-' + TGUID.NewGuid.ToString);
  TDirectory.CreateDirectory(FDir);
  FRun := TSpecRun.Create('Nested');
  FGherkin := TGherkinReporter.Create(False);
  var Options := TRunnerOptions.Create;
  try
    Options.Add('output', FDir);
    FGherkin.Configure(Options);
  finally
    Options.Free;
  end;
  FRun.AddListener(FGherkin);
end;

destructor TGherkinCommentsWorld.Destroy;
begin
  FRun.Free;
  TDirectory.Delete(FDir, True);
  inherited;
end;

procedure TGherkinCommentsWorld.DeclareCommented;
begin
  Comment('about the feature').Comment('a second line').Feature('''
  Saving a game

    As a player
    I want to save my game
  ''', FRun.Suite)
    .UseWorld<TPlainWorld>
    .c('before the rule')
    .Rule('A saved game can be resumed')
      ._('before the background')
      .Background
        .Given('a board', procedure(W: TPlainWorld) begin end)
      .Comment('before the scenario')
      .Scenario('Resume')
        ._('before the given')
        .Given('a saved game', procedure(W: TPlainWorld) begin end)
        .When('the player opens the application', procedure(W: TPlainWorld) begin end)
        ._('before the then')
        .&Then('the game is resumed', procedure(W: TPlainWorld) begin end)
      ._('before the outline')
      .ScenarioOutline('Resume at a move')
        .Given('a game saved at move <N>', procedure(W: TPlainWorld) begin end)
        .When('the player opens the application', procedure(W: TPlainWorld) begin end)
        .&Then('the move counter shows <N>', procedure(W: TPlainWorld) begin end)
        ._('before the examples')
        .Examples([['N'], [1], [2]])
      ._('with nothing after it');
end;

procedure TGherkinCommentsWorld.DeclareKeywords;
begin
  Feature('Keywords', FRun.Suite)
    .UseWorld<TPlainWorld>
    .Background
      .Given('a board', procedure(W: TPlainWorld) begin end)
      .&And('two players', procedure(W: TPlainWorld) begin end)
      .But('no saved game', procedure(W: TPlainWorld) begin end)
    .Scenario('Save')
      .Given('a game in progress', procedure(W: TPlainWorld) begin end)
      .&And('X has moved', procedure(W: TPlainWorld) begin end)
      .When('the player saves', procedure(W: TPlainWorld) begin end)
      .&And('closes the application', procedure(W: TPlainWorld) begin end)
      .&Then('there is a saved game', procedure(W: TPlainWorld) begin end)
      .But('nothing else changed', procedure(W: TPlainWorld) begin end)
    .ScenarioOutline('Save at move <N>')
      .Given('a game at move <N>', procedure(W: TPlainWorld) begin end)
      .&And('X to play', procedure(W: TPlainWorld) begin end)
      .When('the player saves', procedure(W: TPlainWorld) begin end)
      .&Then('the saved game is at move <N>', procedure(W: TPlainWorld) begin end)
      .But('the board is not cleared', procedure(W: TPlainWorld) begin end)
      .Examples([['N'], [1]]);
end;

procedure TGherkinCommentsWorld.ExecuteAndExport;
begin
  FRun.Execute;
  var Files := TDirectory.GetFiles(FDir, '*.feature');
  if Length(Files) <> 1 then
    raise Exception.CreateFmt('%d .feature files exported', [Length(Files)]);
  FLines := TFile.ReadAllLines(Files[0], TEncoding.UTF8);
  for var i := 0 to High(FLines) do
    FLines[i] := FLines[i].Trim;
end;

function TGherkinCommentsWorld.LineBefore(const AElement: string): string;
begin
  for var i := 0 to High(FLines) do
    if FLines[i] = AElement then
    begin
      if i = 0 then
        Exit('(nothing before it)');
      Exit(FLines[i - 1]);
    end;
  Result := '(no line is ' + AElement + ')';
end;

function TGherkinCommentsWorld.LastLine: string;
begin
  for var i := High(FLines) downto 0 do
    if FLines[i] <> '' then
      Exit(FLines[i]);
  Result := '(empty .feature)';
end;

function TGherkinCommentsWorld.LineOf(const AStep: string): string;
begin
  for var L in FLines do
    if L.EndsWith(' ' + AStep) then
      Exit(L);
  Result := '(no line ends with ' + AStep + ')';
end;

initialization

Feature('''
Comments in the exported .feature @gherkin-comments

  As whoever exports specs back to .feature files
  I want each comment to come back right before its element, and And and But as they were written
  So the exported .feature says the same as the one that was written
''')

.UseWorld<TGherkinCommentsWorld>

.Rule('A comment declared before an element is written right before it')

  .ScenarioOutline('The comment before <Element> comes back before it')
    .Given('a nested feature declared with a comment before each element', procedure(W: TGherkinCommentsWorld)
      begin
        W.DeclareCommented;
      end)
    .When('it runs and its .feature is exported', procedure(W: TGherkinCommentsWorld)
      begin
        W.ExecuteAndExport;
      end)
    .&Then('the line before <Element> is <Before>', procedure(W: TGherkinCommentsWorld)
      begin
        Expect(W.LineBefore(W.Element)).ToEqual(W.Before);
      end)
    .Examples(
      [['Element',                              'Before'],
       ['Feature: Saving a game',               '# a second line'],
       ['# a second line',                      '# about the feature'],
       ['Background:',                          '# before the background'],
       ['Rule: A saved game can be resumed',    '# before the rule'],
       ['Scenario: Resume',                     '# before the scenario'],
       ['Given a saved game',                   '# before the given'],
       ['Then the game is resumed',             '# before the then'],
       ['Scenario Outline: Resume at a move',   '# before the outline'],
       ['Examples:',                            '# before the examples']])

  .Scenario('A comment with nothing after it comes back at the end of the feature')
    .Given('a nested feature whose last comment has no element after it', procedure(W: TGherkinCommentsWorld)
      begin
        W.DeclareCommented;
      end)
    .When('it runs and its .feature is exported', procedure(W: TGherkinCommentsWorld)
      begin
        W.ExecuteAndExport;
      end)
    .&Then('the last line of the .feature is that comment', procedure(W: TGherkinCommentsWorld)
      begin
        Expect(W.LastLine).ToEqual('# with nothing after it');
      end)

.Rule('And and But are written as they were declared')

  .ScenarioOutline('The step <Step> comes back as <Line>')
    .Given('a nested feature whose steps follow others with And and But', procedure(W: TGherkinCommentsWorld)
      begin
        W.DeclareKeywords;
      end)
    .When('it runs and its .feature is exported', procedure(W: TGherkinCommentsWorld)
      begin
        W.ExecuteAndExport;
      end)
    .&Then('the line of that step is <Line>', procedure(W: TGherkinCommentsWorld)
      begin
        Expect(W.LineOf(W.Step)).ToEqual(W.Line);
      end)
    .Examples(
      [['Step',                     'Line'],
       ['two players',              'And two players'],
       ['no saved game',            'But no saved game'],
       ['X has moved',              'And X has moved'],
       ['closes the application',   'And closes the application'],
       ['nothing else changed',     'But nothing else changed'],
       ['X to play',                'And X to play'],
       ['the board is not cleared', 'But the board is not cleared']]);

end.
