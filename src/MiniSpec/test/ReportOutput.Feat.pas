unit ReportOutput.Feat;

// Un informe que se escribe en una carpeta la crea si no existe. Las ejecuciones son anidadas para
// que cada fila escriba su informe en una carpeta temporal y no en la de la suite.

interface

implementation

uses
  System.SysUtils,
  System.IOUtils,
  Daf.MiniSpec,
  Daf.MiniSpec.Types,
  Daf.MiniSpec.Runner,
  Daf.MiniSpec.Reporter.JUnit,
  Daf.MiniSpec.Reporter.Json,
  Daf.MiniSpec.Reporter.Gherkin;

type
  TWrittenWorld = class
  end;

  TReportOutputWorld = class
  strict private
    FRun: TSpecRun;
    FRoot: string;
  public
    /// La fila: que informe se pide y donde, dentro de Folder.
    Report: string;
    Output: string;
    Written: string;
    constructor Create;
    destructor Destroy; override;
    /// Una carpeta que no existe, dentro de otra que tampoco.
    function Folder: string;
    procedure AttachReporter;
    /// Los ficheros que hay en Folder, por nombre y separados por comas.
    function FilesInFolder: string;
    property Run: TSpecRun read FRun;
  end;

constructor TReportOutputWorld.Create;
begin
  inherited;
  FRoot := TPath.Combine(TPath.GetTempPath, 'minispec-report-output-' + TGUID.NewGuid.ToString);
  FRun := TSpecRun.Create('Nested');
end;

destructor TReportOutputWorld.Destroy;
begin
  FRun.Free;
  if TDirectory.Exists(FRoot) then
    TDirectory.Delete(FRoot, True);
  inherited;
end;

function TReportOutputWorld.Folder: string;
begin
  Result := TPath.Combine(TPath.Combine(FRoot, 'missing'), 'deeper');
end;

procedure TReportOutputWorld.AttachReporter;
var
  Listener: TCustomListener;
begin
  if Report = 'json' then
    Listener := TJsonReporter.Create
  else if Report = 'junit' then
    Listener := TJUnitReporter.Create
  else
    Listener := TGherkinReporter.Create(False);
  var Options := TRunnerOptions.Create;
  try
    if Output = '' then
      Options.Add('output', Folder)
    else
      Options.Add('output', TPath.Combine(Folder, Output));
    Listener.Configure(Options);
  finally
    Options.Free;
  end;
  FRun.AddListener(Listener);
end;

function TReportOutputWorld.FilesInFolder: string;
begin
  if not TDirectory.Exists(Folder) then
    Exit('no folder');
  Result := '';
  for var F in TDirectory.GetFiles(Folder) do
  begin
    if Result <> '' then
      Result := Result + ', ';
    Result := Result + ExtractFileName(F);
  end;
end;

initialization

Feature('''
Report output @report-output

  As whoever points a report at a folder in CI
  I want the report to create the folder when it is not there yet
  So the results of a run are not lost for a folder nobody created
''')

.UseWorld<TReportOutputWorld>

.ScenarioOutline('The <Report> report creates the folder it is written to')
  .Given('a run reported by <Report> into a folder that does not exist',
    procedure(W: TReportOutputWorld)
    begin
      W.AttachReporter;
      Feature('Written', W.Run.Suite)
        .UseWorld<TWrittenWorld>
        .Scenario('It passes')
          .When('it does nothing', procedure(R: TWrittenWorld) begin end);
      CheckGiven(W.FilesInFolder).ToEqual('no folder');
    end)
  .When('the run is executed', procedure(W: TReportOutputWorld)
    begin
      W.Run.Execute;
    end)
  .&Then('the folder holds <Written>', procedure(W: TReportOutputWorld)
    begin
      Expect(W.FilesInFolder).ToEqual(W.Written);
    end)
  .Examples(
    [['Report',  'Output',       'Written'],
     ['json',    'results.json', 'results.json'],
     ['junit',   'results.xml',  'results.xml'],
     ['gherkin', '',             'Written.feature']]);

end.
