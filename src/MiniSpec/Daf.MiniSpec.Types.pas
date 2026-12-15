unit Daf.MiniSpec.Types;

interface
uses
  System.Classes,
  System.Generics.Collections,
  System.Rtti,
  System.SysUtils,
  Daf.MiniSpec.DataTable,
  Daf.MiniSpec.Injection;

const
  /// <summary>
  /// Reserved tag for explicitly skipping scenarios.
  /// Scenarios tagged with @skip are always excluded from execution.
  /// </summary>
  SKIP_TAG = 'skip';

type
  TStepProc<T> = reference to procedure(World: T);
  THookProc = reference to procedure;  // For Before/After hooks (no World)
  TExamplesTable = TArray<TArray<TValue>>;
  TSpecItemKind = (sikSuite, sikFeature, sikImplicitRule, sikRule, sikBackground, sikScenario, sikScenarioOutline, sikExample, sikExampleInit, sikGiven, sikWhen, sikThen, sikAnd, sikBut, sikBefore, sikAfter);
  TLastStepKind = (lskNone, lskGiven, lskWhen, lskThen);
  TSpecRunState =  (srsPrepared, srsRunning, srsFinished);
  TSpecRunResult =  (srrNone, srrSuccess, srrFail, srrError, srrPending, srrSkipped, srrUndefined);
  /// <summary>
  ///   A Background that failed: the scenario it was preparing fails with this error instead of
  ///   running.
  /// </summary>
  // En la interface por obligacion: lo lanza un metodo de TRule<T>, y un generico no puede usar
  // un simbolo de la implementation (E2506).
  EBackgroundFailed = class(Exception);
  /// <summary>
  /// Result kind for counting scenarios by outcome.
  /// Used in TSpecRunInfo.Counts for aggregated results.
  /// </summary>
  TResultKind = (rkPass, rkFail, rkSkipped, rkPending, rkUndefined);
  TSpecTags = record
  strict private
    FTags: TArray<string>;
  public
    procedure AddFrom(const Text: string);
    procedure Merge(const Other: TSpecTags);
    function Contains(const Tag: string): Boolean;overload;
    function ContainsAll(const Tags: TArray<string>): Boolean;overload;
    function ContainsAny(const Tags: TArray<string>): Boolean;
    function ToArray: TArray<string>;
  end;

  TTagMatcher = reference to function(const Tags: TSpecTags): Boolean;

  // Forward declaration
  IScenario = interface;

  /// <summary>
  /// Matcher function for filtering scenarios based on full context.
  /// Used by Feat:, Scen:, Rule:, Cat: filters in addition to @tag filters.
  /// </summary>
  TSpecMatcher = reference to function(const Scenario: IScenario): Boolean;

  /// <summary>
  /// Metadata para scenarios Example (hijos de ScenarioOutline).
  /// Solo contiene los valores de la fila; los Headers están en el padre.
  /// </summary>
  /// <remarks>
  /// Los valores en Example.Description usan el formato #{valor} intencionalmente
  /// (ej: "Outline: N=#{1}" en vez de "Outline: N=1").
  /// Esto permite a los Listeners/Reporters distinguir valores de Examples
  /// y formatearlos según su necesidad (ej: convertir a &lt;1&gt; para Gherkin).
  /// Los valores reales están disponibles en ExampleMeta.Values.
  /// </remarks>
  TExampleMeta = record
    Values: TArray<TValue>;        // Valores de la fila
    RowIndex: Integer;             // Índice de la fila (1-based)
  end;

  /// <summary>
  /// Captures exception info from When step without keeping the Exception object.
  /// This avoids memory leaks from AcquireExceptionObject.
  /// </summary>
  TCapturedRaise = record
    WasRaised: Boolean;
    ExceptionClass: ExceptClass;
    ExceptionMessage: string;
    class function Empty: TCapturedRaise; static;
    class function From(E: Exception): TCapturedRaise; static;
  end;

  TSpecRunInfo = record
  public
    State: TSpecRunState;
    Result: TSpecRunResult;
    ExecTimeMs: Int64;
    /// <summary>
    /// When it started to run. The suite and each feature note it, and the reports date the run and
    /// each block with it; in other items it stays at zero.
    /// </summary>
    StartedAt: TDateTime;
    Error: Exception;
    /// <summary>
    /// Aggregated counts of child Examples by result kind.
    /// Propagated from children via ISpecItem.IncCount.
    /// </summary>
    Counts: array[TResultKind] of Cardinal;
    procedure Clear;
    /// <summary>
    /// Sets the error, acquiring ownership via AcquireExceptionObject.
    /// Frees any previous error before assigning the new one.
    /// Must be called from within an except block.
    /// </summary>
    procedure SetError; overload;
    /// <summary>
    /// Sets the error to a provided exception instance.
    /// Takes ownership of the exception (will be freed in Clear or destructor).
    /// Frees any previous error before assigning the new one.
    /// </summary>
    procedure SetError(E: Exception); overload;
    function ErrMsg: string;
    function IsSuccess: Boolean;
    function PassCount: Cardinal;
    function FailCount: Cardinal;
    function SkipCount: Cardinal;
    function PendingCount: Cardinal;
    function UndefinedCount: Cardinal;
    function TotalCount: Cardinal;
  end;

  IScenarioBuilder<T: class, constructor> = interface;
  IScenarioOutlineBuilder<T: class, constructor> = interface;
  IRuleBuilder<T: class, constructor> = interface;

  IBackgroundBuilder<T: class, constructor> = interface
    /// <summary>
    /// Declares a comment (# text) for the next element: the gherkin reporter writes it before
    /// that element. ._() and .c() are short forms of .Comment().
    /// </summary>
    function _(const Text: string): IBackgroundBuilder<T>;
    function c(const Text: string): IBackgroundBuilder<T>;
    function Comment(const Text: string): IBackgroundBuilder<T>;
    function Given(const Desc: string): IBackgroundBuilder<T>; overload;
    function Given(const Desc: string; Step: TStepProc<T>): IBackgroundBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable): IBackgroundBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IBackgroundBuilder<T>; overload;
    function &And(const Desc: string): IBackgroundBuilder<T>; overload;
    function &And(const Desc: string; Step: TStepProc<T>): IBackgroundBuilder<T>; overload;
    function But(const Desc: string): IBackgroundBuilder<T>; overload;
    function But(const Desc: string; Step: TStepProc<T>): IBackgroundBuilder<T>; overload;
    /// <summary>Marks the last added step as pending.</summary>
    function Pending: IBackgroundBuilder<T>;
    /// <summary>
    /// Marks the last step as a no-operation (descriptive only).
    /// The step passes without executing code, but appears in reports.
    /// Only valid after Given steps.
    /// </summary>
    function NoAction: IBackgroundBuilder<T>;
    function Scenario(const Description: string): IScenarioBuilder<T>;overload;
    function ScenarioOutline(const Description: string): IScenarioOutlineBuilder<T>;
    function Rule(const Description: string): IRuleBuilder<T>;
  end;

  IFeatureBuilder<T: class, constructor> = interface
    /// <summary>
    /// Declares a comment (# text) for the next element: the gherkin reporter writes it before
    /// that element. ._() and .c() are short forms of .Comment().
    /// </summary>
    function _(const Text: string): IFeatureBuilder<T>;
    function c(const Text: string): IFeatureBuilder<T>;
    function Comment(const Text: string): IFeatureBuilder<T>;
    /// <summary>
    /// Sets the category name for filtering with C:.
    /// </summary>
    function Category(const Name: string): IFeatureBuilder<T>; overload;
    /// <summary>
    /// Sets the category extracting the name from QualifiedClassName.
    /// Convention: declare TCategory = class end; in each feature unit.
    /// </summary>
    function Category(AClass: TClass): IFeatureBuilder<T>; overload;
    /// <summary>
    /// Adds a Before hook that runs once before all scenarios in the feature.
    /// </summary>
    function Before(const Description: string; Hook: THookProc): IFeatureBuilder<T>;
    /// <summary>
    /// Adds an After hook that runs once after all scenarios in the feature.
    /// </summary>
    function After(const Description: string; Hook: THookProc): IFeatureBuilder<T>;
    function Background: IBackgroundBuilder<T>;
    function Scenario(const Description: string): IScenarioBuilder<T>;overload;
    function ScenarioOutline(const Description: string): IScenarioOutlineBuilder<T>;
    function Rule(const Description: string): IRuleBuilder<T>;
  end;

  /// <summary>
  /// Builder para construir Rules dentro de una Feature.
  /// Las Rules agrupan escenarios relacionados.
  /// </summary>
  /// <remarks>
  /// Nota: Tras Examples() el fluent API permanece en la Rule actual.
  /// Para añadir scenarios sin Rule después de una Rule, usar EndRule
  /// para volver a Feature, o escribir los scenarios sin Rule al principio.
  /// </remarks>
  IRuleBuilder<T: class, constructor> = interface
    /// <summary>
    /// Declares a comment (# text) for the next element: the gherkin reporter writes it before
    /// that element. ._() and .c() are short forms of .Comment().
    /// </summary>
    function _(const Text: string): IRuleBuilder<T>;
    function c(const Text: string): IRuleBuilder<T>;
    function Comment(const Text: string): IRuleBuilder<T>;
    function Background: IBackgroundBuilder<T>;
    function Scenario(const Description: string): IScenarioBuilder<T>;
    function ScenarioOutline(const Description: string): IScenarioOutlineBuilder<T>;
    /// <summary>
    /// Inicia una nueva Rule hermana en la misma Feature.
    /// </summary>
    function Rule(const Description: string): IRuleBuilder<T>;
    /// <summary>
    /// Cierra la Rule actual y vuelve a Feature para añadir
    /// scenarios en ImplicitRule o iniciar nuevas Rules.
    /// </summary>
    function EndRule: IFeatureBuilder<T>;
  end;

  IScenarioBuilder<T: class, constructor> = interface
    /// <summary>
    /// Declares a comment (# text) for the next element: the gherkin reporter writes it before
    /// that element. ._() and .c() are short forms of .Comment().
    /// </summary>
    function _(const Text: string): IScenarioBuilder<T>;
    function c(const Text: string): IScenarioBuilder<T>;
    function Comment(const Text: string): IScenarioBuilder<T>;
    function Given(const Desc: string): IScenarioBuilder<T>; overload;
    function Given(const Desc: string; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable): IScenarioBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function When(const Desc: string): IScenarioBuilder<T>; overload;
    function When(const Desc: string; Step: TStepProc<T>) : IScenarioBuilder<T>; overload;
    function When(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function &Then(const Desc: string): IScenarioBuilder<T>; overload;
    function &Then(const Desc: string; Step: TStepProc<T>) : IScenarioBuilder<T>; overload;
    function &Then(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function &And(const Desc: string): IScenarioBuilder<T>; overload;
    function &And(const Desc: string; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function &And(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function But(const Desc: string): IScenarioBuilder<T>; overload;
    function But(const Desc: string; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    function But(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioBuilder<T>; overload;
    /// <summary>Marks the last added step as pending.</summary>
    function Pending: IScenarioBuilder<T>;
    /// <summary>
    /// Marks the last step as a no-operation (descriptive only).
    /// The step passes without executing code, but appears in reports.
    /// Only valid after Given or When steps. Raises exception if used after Then.
    /// </summary>
    function NoAction: IScenarioBuilder<T>;

    function Scenario(const Description: string): IScenarioBuilder<T>;overload;
    function ScenarioOutline(const Description: string): IScenarioOutlineBuilder<T>;
    function Rule(const Description: string): IRuleBuilder<T>;
  end;

  IScenarioOutlineBuilder<T: class, constructor> = interface
    /// <summary>
    /// Declares a comment (# text) for the next element: the gherkin reporter writes it before
    /// that element. ._() and .c() are short forms of .Comment().
    /// </summary>
    function _(const Text: string): IScenarioOutlineBuilder<T>;
    function c(const Text: string): IScenarioOutlineBuilder<T>;
    function Comment(const Text: string): IScenarioOutlineBuilder<T>;
    function Given(const Desc: string): IScenarioOutlineBuilder<T>; overload;
    function Given(const Desc: string; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable): IScenarioOutlineBuilder<T>; overload;
    function Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function When(const Desc: string): IScenarioOutlineBuilder<T>; overload;
    function When(const Desc: string; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function When(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function &Then(const Desc: string): IScenarioOutlineBuilder<T>; overload;
    function &Then(const Desc: string; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function &Then(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function &And(const Desc: string): IScenarioOutlineBuilder<T>; overload;
    function &And(const Desc: string; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function &And(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function But(const Desc: string): IScenarioOutlineBuilder<T>; overload;
    function But(const Desc: string; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    function But(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): IScenarioOutlineBuilder<T>; overload;
    /// <summary>Marks the last added step as pending.</summary>
    function Pending: IScenarioOutlineBuilder<T>;
    /// <summary>
    /// Marks the last step as a no-operation (descriptive only).
    /// The step passes without executing code, but appears in reports.
    /// Only valid after Given or When steps. Raises exception if used after Then.
    /// </summary>
    function NoAction: IScenarioOutlineBuilder<T>;
    /// <summary>
    /// Define los ejemplos para el ScenarioOutline.
    /// Devuelve IRuleBuilder para continuar en la Rule actual
    /// o usar EndRule para volver a Feature.
    /// </summary>
    function Examples(const Table: TExamplesTable): IRuleBuilder<T>;

    // Continuar dentro de la misma Rule
    function Scenario(const Description: string): IScenarioBuilder<T>;
    function ScenarioOutline(const Description: string): IScenarioOutlineBuilder<T>;
    function Rule(const Description: string): IRuleBuilder<T>;
  end;

  ISpecItem = interface
    ['{122463BA-E861-4B68-8B4B-D6E76A8B3CA0}']
    function GetTags: TSpecTags;
    function GetEffectiveTags: TSpecTags;
    function GetDescription: string;
    function GetKind: TSpecItemKind;
    function GetRunInfo: TSpecRunInfo;
    function GetParent: ISpecItem;
    function GetKeyWord: string;
    function GetLevel: Byte;

    procedure Run(World: TObject);
    /// <summary>
    /// Marks this item as Pending (step not yet implemented, intentional).
    /// Sets RunInfo.Result to srrPending.
    /// </summary>
    procedure MarkAsPending;
    /// <summary>
    /// Marks this item as Skipped (not executed because a previous step failed).
    /// Sets RunInfo.Result to srrSkipped.
    /// </summary>
    procedure MarkAsSkipped;
    /// <summary>
    /// Marks this item as Undefined (no step definition found).
    /// Sets RunInfo.Result to srrUndefined.
    /// </summary>
    procedure MarkAsUndefined;
    /// <summary>
    /// Marks this item as Error, taking ownership of the exception being handled: call it
    /// from inside an except block. Unlike the three above it also counts the item as a
    /// failure, because it replaces the run instead of preceding it — nobody counts after.
    /// </summary>
    procedure MarkAsError;
    /// <summary>
    /// Increments the count for the given result kind and propagates to parent.
    /// Called by Scenario/Example when execution completes.
    /// </summary>
    procedure IncCount(Kind: TResultKind);
    /// <summary>
    /// The comments written before this item in its .feature, one per line and without the #.
    /// </summary>
    function GetComments: TArray<string>;
    procedure AddComments(const Lines: TArray<string>);
    property Kind: TSpecItemKind read GetKind;
    property Parent: ISpecItem read GetParent;
    property Description: string read GetDescription;
    property Tags: TSpecTags read GetTags;
    property EffectiveTags: TSpecTags read GetEffectiveTags;
    property RunInfo: TSpecRunInfo read GetRunInfo;
    /// <summary>
    /// Returns the Gherkin keyword for this item (Feature, Scenario, Given, etc.)
    /// Centralized for consistency and future i18n support.
    /// </summary>
    property KeyWord: string read GetKeyWord;
    /// <summary>
    /// Returns the nesting level of this item (Feature=0, Rule/Scenario=1, Step=2, etc.)
    /// Calculated as Parent.Level + 1, with Feature being level 0.
    /// </summary>
    property Level: Byte read GetLevel;
    property Comments: TArray<string> read GetComments;
  end;

  IScenarioStep = interface(ISpecItem)
    ['{3F16A9FA-0F64-4B4C-985F-D09087DD7404}']
    function GetDataTable: TDataTableObj;
    function GetWrittenAs: TSpecItemKind;
    procedure SetWrittenAs(const Value: TSpecItemKind);
    property DataTable: TDataTableObj read GetDataTable;
    /// <summary>
    /// The keyword the step was written with: sikAnd or sikBut when it followed another step,
    /// and its Kind otherwise. Kind says what the step is; this, how to write it back.
    /// </summary>
    property WrittenAs: TSpecItemKind read GetWrittenAs write SetWrittenAs;
  end;

  /// <summary>
  /// Hook for Before/After feature execution.
  /// Unlike steps, hooks don't receive a World parameter.
  /// </summary>
  IHook = interface(ISpecItem)
    ['{8B7C6D5E-4F3A-2B1C-0D9E-8F7A6B5C4D3E}']
    procedure Execute;
  end;

  IBackground = interface(ISpecItem)
    function GetStepsGiven: TList<IScenarioStep>;
    property StepsGiven: TList<IScenarioStep> read GetStepsGiven;
  end;

  IScenario = interface(IBackground)
    ['{45DA94A6-DE59-4EB7-B528-6E5157DC9169}']
    function GetStepsWhen: TList<IScenarioStep>;
    function GetStepsThen: TList<IScenarioStep>;
    function GetExampleMeta: TExampleMeta;
    function GetCapturedRaise: TCapturedRaise;
    procedure SetCapturedRaise(const Value: TCapturedRaise);
    procedure ClearCapturedRaise;
    function ConsumeCapturedRaise: TCapturedRaise;
    function GetFailedStep: IScenarioStep;
    /// <summary>
    ///   Ends this scenario without running it, as Pending or Undefined --what a step of its
    ///   Background with that result decides-- or as Skipped, in a dry run. Its steps are left
    ///   Skipped and it counts with that result, so, like MarkAsError, it replaces the run.
    /// </summary>
    procedure SkipWith(const Outcome: TSpecRunResult);
    property StepsWhen: TList<IScenarioStep> read GetStepsWhen;
    property StepsThen: TList<IScenarioStep> read GetStepsThen;
    property ExampleMeta: TExampleMeta read GetExampleMeta;
    property CapturedRaise: TCapturedRaise read GetCapturedRaise write SetCapturedRaise;
    /// <summary>
    ///   The step whose failure ended the last run of this scenario, or nil. What fails the
    ///   scenario itself -- a World that cannot be built, a raise nobody consumed -- is in its own
    ///   RunInfo instead.
    /// </summary>
    property FailedStep: IScenarioStep read GetFailedStep;
  end;

  /// <summary>
  /// ScenarioOutline agrupa Examples generados desde una tabla.
  /// Contiene los headers de la tabla y los steps template.
  /// </summary>
  IScenarioOutline = interface(IScenario)
    ['{7A8E3F21-B4C5-4D89-9E6A-1F2C3D4E5A6B}']
    function GetHeaders: TArray<string>;
    function GetExamples: TList<IScenario>;
    /// <summary>The comments written before its Examples.</summary>
    function GetExamplesComments: TArray<string>;
    procedure AddExamplesComments(const Lines: TArray<string>);
    property Headers: TArray<string> read GetHeaders;
    property Examples: TList<IScenario> read GetExamples;
  end;

  IRule = interface;  // forward declaration

  IFeature = interface(ISpecItem)
    ['{025FBE2B-E0B2-47D2-B50A-65A381F119AC}']
    /// <summary>
    /// A comment declared with no element after it yet: the next element declared takes it, and
    /// the ones left over are written at the end of the feature.
    /// </summary>
    procedure AddPendingComment(const Text: string);
    function TakePendingComments: TArray<string>;
    function GetPendingComments: TArray<string>;
    function GetTitle: string;
    function GetNarrative: string;
    function GetCategory: string;
    procedure SetCategory(const Value: string);
    function GetBackGround: IBackground;
    procedure SetBackGround(const Value: IBackground);
    function GetScenarios: TList<IScenario>;
    function GetRules: TList<IRule>;
    function GetBeforeHooks: TList<IHook>;
    function GetAfterHooks: TList<IHook>;
    function HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
    /// DryRun viaja con la ejecucion, por donde ya viaja el Matcher: leerlo de la global haria que
    /// una ejecucion anidada heredase el modo de la de fuera.
    procedure Run(const Matcher: TSpecMatcher = nil; const DryRun: Boolean = False);
    property Title: string read GetTitle;
    property Narrative: string read GetNarrative;
    /// <summary>
    /// Category for grouping/filtering features.
    /// Set automatically or manually with .Category('name').
    /// </summary>
    property Category: string read GetCategory write SetCategory;
    property BackGround: IBackground read GetBackground write SetBackground;
    property Scenarios: TList<IScenario> read GetScenarios;
    property Rules: TList<IRule> read GetRules;
    /// <summary>
    /// Hooks that run once before all scenarios in the feature.
    /// </summary>
    property BeforeHooks: TList<IHook> read GetBeforeHooks;
    /// <summary>
    /// Hooks that run once after all scenarios in the feature.
    /// </summary>
    property AfterHooks: TList<IHook> read GetAfterHooks;
  end;

  /// <summary>
  /// Suite is the root node containing all Features.
  /// Provides global setup/teardown and aggregated counters.
  /// </summary>
  ISpecSuite = interface(ISpecItem)
    ['{A1B2C3D4-E5F6-7A8B-9C0D-1E2F3A4B5C6D}']
    function GetTitle: string;
    procedure SetTitle(const Value: string);
    function GetFeatures: TList<IFeature>;
    function GetBeforeHooks: TList<IHook>;
    function GetAfterHooks: TList<IHook>;
    procedure AddFeature(const Feature: IFeature);
    procedure AddBeforeHook(const Description: string; const Hook: THookProc);
    procedure AddAfterHook(const Description: string; const Hook: THookProc);
    /// <summary>
    ///   Runs every Before hook, also after one fails, and notes each failure in the suite. False
    ///   when one failed: then no feature runs.
    /// </summary>
    function RunBeforeHooks: Boolean;
    /// <summary>Runs every After hook, and notes each failure in the suite.</summary>
    procedure RunAfterHooks;
    /// <summary>
    /// Title of the test suite (set via MiniSpec.Category).
    /// </summary>
    property Title: string read GetTitle write SetTitle;
    /// <summary>
    /// All features registered in this suite.
    /// </summary>
    property Features: TList<IFeature> read GetFeatures;
    /// <summary>
    /// Hooks that run once before all features in the suite.
    /// </summary>
    property BeforeHooks: TList<IHook> read GetBeforeHooks;
    /// <summary>
    /// Hooks that run once after all features in the suite.
    /// </summary>
    property AfterHooks: TList<IHook> read GetAfterHooks;
  end;

  /// <summary>
  /// Rule agrupa escenarios relacionados dentro de una Feature.
  /// En Gherkin: Feature > Rule > Scenario
  /// </summary>
  IRule = interface(ISpecItem)
    ['{7A8B9C0D-1E2F-3A4B-5C6D-7E8F9A0B1C2D}']
    function GetBackGround: IBackground;
    procedure SetBackGround(const Value: IBackground);
    function GetScenarios: TList<IScenario>;
    function GetFeature: IFeature;
    function HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
    procedure Run(const Matcher: TSpecMatcher = nil; const DryRun: Boolean = False);
    property Feature: IFeature read GetFeature;
    property BackGround: IBackground read GetBackground write SetBackground;
    property Scenarios: TList<IScenario> read GetScenarios;
  end;

  /// <summary>
  /// Interfaz global para acceder al contexto de ejecución.
  /// Accesible desde cualquier lugar via función SpecContext.
  /// </summary>
  ISpecContext = interface
    ['{B8C9D0E1-F2A3-4B5C-6D7E-8F9A0B1C2D3E}']
    // Metadatos de ejecución
    function Suite: ISpecSuite;
    function Feature: IFeature;
    function Rule: IRule;
    function Scenario: IScenario;
    function Step: IScenarioStep;
    function DataTable: TDataTableObj;
    /// El inyector de esta ejecucion, que es quien lo posee. Apilar un contexto cambia tambien
    /// que contextos hay registrados: una ejecucion anidada no ve los de la que la lanzo.
    function Injector: TInjectorService;
    // Contexts del usuario (para UseWorld/UseFeatureContext/UseSuiteContext)
    function SuiteContext: TObject;
    function FeatureContext: TObject;
    function ScenarioContext: TObject;
    // Setters internos
    procedure SetStep(const Value: IScenarioStep);
    procedure SetDataTable(const Value: TDataTableObj);
    procedure SetScenario(const Value: IScenario);
    procedure SetSuiteContext(const Value: TObject);
    procedure SetFeatureContext(const Value: TObject);
    procedure SetScenarioContext(const Value: TObject);
  end;

  /// <summary>
  /// Implementación del contexto de ejecución global.
  /// </summary>
  TSpecContextImpl = class(TInterfacedObject, ISpecContext)
  strict private
    [weak] FSuite: ISpecSuite;
    [weak] FFeature: IFeature;
    [weak] FRule: IRule;
    [weak] FScenario: IScenario;
    [weak] FStep: IScenarioStep;
    FDataTable: TDataTableObj;
    FSuiteContext: TObject;
    FFeatureContext: TObject;
    FScenarioContext: TObject;
    FInjector: TInjectorService;
  public
    constructor Create;
    destructor Destroy; override;
    function Suite: ISpecSuite;
    function Feature: IFeature;
    function Rule: IRule;
    function Scenario: IScenario;
    function Step: IScenarioStep;
    function DataTable: TDataTableObj;
    function Injector: TInjectorService;
    function SuiteContext: TObject;
    function FeatureContext: TObject;
    function ScenarioContext: TObject;
    procedure SetStep(const Value: IScenarioStep);
    procedure SetDataTable(const Value: TDataTableObj);
    procedure SetScenario(const Value: IScenario);
    procedure SetSuite(const Value: ISpecSuite);
    procedure SetFeature(const Value: IFeature);
    procedure SetRule(const Value: IRule);
    procedure SetSuiteContext(const Value: TObject);
    procedure SetFeatureContext(const Value: TObject);
    procedure SetScenarioContext(const Value: TObject);
  end;

  TSpecItem = class(TInterfacedObject, ISpecItem)
  strict private
    FTags: TSpecTags;
    FComments: TArray<string>;
    FDescription: string;
    function PlaceHolder(Template, PHName, PHValue: string): string;
    procedure ExpandPlaceholders(const World: TObject);
  protected
    [weak]
    FParent: ISpecItem;
    FKind: TSpecItemKind;
    FRunInfo: TSpecRunInfo;
    function GetKind: TSpecItemKind;
    function GetParent: ISpecItem;
    function GetDescription: string;
    function GetTags: TSpecTags;
    function GetEffectiveTags: TSpecTags;
    function GetRunInfo: TSpecRunInfo;
    function GetKeyWord: string;virtual;
    function GetLevel: Byte;virtual;
    procedure SetParent(const Value: ISpecItem);
  public
    constructor Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string);
    function GetComments: TArray<string>;
    procedure AddComments(const Lines: TArray<string>);
    destructor Destroy;override;
    procedure Run(World: TObject);virtual;
    procedure MarkAsPending;
    procedure MarkAsSkipped;
    procedure MarkAsUndefined;
    procedure MarkAsError;
    procedure IncCount(Kind: TResultKind);virtual;
    property Parent: ISpecItem read FParent write SetParent;
    property Description: string read GetDescription;
    property Tags: TSpecTags read GetTags;
    property EffectiveTags: TSpecTags read GetEffectiveTags;
    property KeyWord: string read GetKeyWord;
    property Level: Byte read GetLevel;
  end;

  TScenarioStep<T: class> = class(TSpecItem, IScenarioStep)
  strict private
    FProc: TStepProc<T>;
    FDataTable: TDataTableObj;
    FDeclaredPending: Boolean;
    FWrittenAs: TSpecItemKind;
    function GetDataTable: TDataTableObj;
    function GetWrittenAs: TSpecItemKind;
    procedure SetWrittenAs(const Value: TSpecItemKind);
  protected
  public
    constructor Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: TStepProc<T>); overload;
    constructor Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: TStepProc<T>; const ADataTable: TDataTable); overload;
    destructor Destroy;override;
    procedure Run(World: TObject);override;
    /// <summary>
    /// Replaces the step procedure. Used by NoAction to replace a pending step with an empty one.
    /// </summary>
    procedure SetProc(const AProc: TStepProc<T>);
    /// <summary>
    ///   Declares the step Pending, as <c>.Pending</c> does: every run of it ends Pending without
    ///   executing it.
    /// </summary>
    procedure DeclarePending;
    property Proc: TStepProc<T> read FProc;
    property DeclaredPending: Boolean read FDeclaredPending;
    property DataTable: TDataTableObj read GetDataTable;
  end;

  /// <summary>
  /// Hook for Before/After feature execution.
  /// Wraps a THookProc (no World parameter) in the standard TSpecItem infrastructure.
  /// </summary>
  THook = class(TSpecItem, IHook)
  strict private
    FProc: THookProc;
  public
    constructor Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: THookProc);
    procedure Execute;
  end;

  TBackground<T: class, constructor> = class(TSpecItem, IBackground)
  strict private
    FStepsGiven: TList<IScenarioStep>;
    function GetStepsGiven: TList<IScenarioStep>;
  private
    function GetFeature: IFeature;
    procedure RunSteps(Steps: TList<IScenarioStep>; World: TObject);
  public
    constructor Create(const Feature: IFeature);
    destructor Destroy;override;
    function Given(const Desc: string; Step: TStepProc<T>): TBackground<T>; overload;
    function Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TBackground<T>; overload;
    procedure Run(World: TObject);override;
    property Feature: IFeature read GetFeature;
    property StepsGiven: TList<IScenarioStep> read GetStepsGiven;
  end;

  TScenario<T: class, constructor> = class(TSpecItem, IScenario)
  strict private
    FInitExample: IScenarioStep;
    FExampleMeta: TExampleMeta;
    FStepsGiven: TList<IScenarioStep>;
    FStepsWhen: TList<IScenarioStep>;
    FStepsThen: TList<IScenarioStep>;
    FCapturedRaise: TCapturedRaise;
    FFailedStep: IScenarioStep;
    function GetStepsGiven: TList<IScenarioStep>;
    function GetStepsWhen: TList<IScenarioStep>;
    function GetStepsThen: TList<IScenarioStep>;
    function GetExampleMeta: TExampleMeta;
    function GetCapturedRaise: TCapturedRaise;
    procedure SetCapturedRaise(const Value: TCapturedRaise);
    function GetFailedStep: IScenarioStep;
  private
    function GetFeature: IFeature;
    procedure RunSteps(Steps: TList<IScenarioStep>; World: TObject);
    procedure ClearCapturedRaise;
    function ConsumeCapturedRaise: TCapturedRaise;
  public
    constructor Create(const Feature: IFeature; const Description: string);overload;
    constructor Create(const Feature: IFeature; const Description: string; AddToFeatureScenarios: Boolean);overload;
    constructor Create(const ARule: IRule; const Description: string);overload;
    constructor CreateExample(const Outline: IScenarioOutline; const Description: string);
    destructor Destroy;override;
    function ExampleInit(Step: TStepProc<T>): TScenario<T>;
    procedure SetExampleMeta(const Meta: TExampleMeta);
    function Given(const Desc: string; Step: TStepProc<T>): TScenario<T>; overload;
    function Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>; overload;
    function When(const Desc: string; Step: TStepProc<T>) : TScenario<T>; overload;
    function When(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>; overload;
    function &Then(const Desc: string; Step: TStepProc<T>) : TScenario<T>; overload;
    function &Then(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>; overload;
    procedure Run(World: TObject);override;
    procedure SkipWith(const Outcome: TSpecRunResult); virtual;
    property Feature: IFeature read GetFeature;
    property ExampleMeta: TExampleMeta read GetExampleMeta;
    property StepsGiven: TList<IScenarioStep> read GetStepsGiven;
    property StepsWhen: TList<IScenarioStep> read GetStepsWhen;
    property StepsThen: TList<IScenarioStep> read GetStepsThen;
  end;

  /// <summary>
  /// ScenarioOutline contiene los steps template y genera Examples.
  /// Los Examples son escenarios hijos con valores específicos de la tabla.
  /// </summary>
  TScenarioOutline<T: class, constructor> = class(TScenario<T>, IScenarioOutline)
  strict private
    FHeaders: TArray<string>;
    FExamples: TList<IScenario>;
    FExamplesComments: TArray<string>;
    function GetHeaders: TArray<string>;
    function GetExamples: TList<IScenario>;
    function GetExamplesComments: TArray<string>;
  public
    procedure AddExamplesComments(const Lines: TArray<string>);
  public
    constructor Create(const ARule: IRule; const Description: string; const Headers: TArray<string>);
    destructor Destroy; override;
    procedure AddExample(const Example: IScenario);
    procedure SetHeaders(const Headers: TArray<string>);
    /// <summary>
    ///   Runs each row with its own World. Without rows it runs once as a scenario, with the World
    ///   and the Background that the rule prepares for it.
    /// </summary>
    procedure Run(World: TObject); override;
    /// <summary>
    ///   Ends each row with Outcome, so each counts, as when they run. Without rows it ends as a
    ///   scenario.
    /// </summary>
    procedure SkipWith(const Outcome: TSpecRunResult); override;
    property Headers: TArray<string> read GetHeaders;
    property Examples: TList<IScenario> read GetExamples;
  end;

  TFeature<T: class,constructor> = class(TSpecItem, IFeature)
  strict private
    FRules: TList<IRule>;
    FImplicitRule: IRule;  // Rule implícita para escenarios/background sin Rule explícita
    FTitle: string;
    FNarrative: string;
    FCategory: string;
    FBeforeHooks: TList<IHook>;
    FAfterHooks: TList<IHook>;
    FContextCreator: TFunc<TObject>;  // Creador del FeatureContext (si se usa UseFeatureContext)
    FFeatureContext: TObject;  // Instancia del FeatureContext
    FPendingComments: TArray<string>;
    function GetTitle: string;
    function GetNarrative: string;
    function GetCategory: string;
    procedure SetCategory(const Value: string);
    function GetBackGround: IBackground;
    procedure SetBackGround(const Value: IBackground);
    function GetScenarios: TList<IScenario>;
    function GetRules: TList<IRule>;
    function GetBeforeHooks: TList<IHook>;
    function GetAfterHooks: TList<IHook>;
    procedure ParseDescription(const Description: string);
  public
    constructor Create(const Description: string);overload;
    /// Registra la feature en la suite indicada. La sobrecarga sin suite delega en esta con la del
    /// proceso, de modo que hay un unico sitio por el que una feature entra en una suite.
    constructor Create(const Description: string; const Suite: ISpecSuite);overload;
    destructor Destroy; override;
    function HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
    procedure Run(const Matcher: TSpecMatcher = nil; const DryRun: Boolean = False);reintroduce;
    property Title: string read GetTitle;
    property Narrative: string read GetNarrative;
    property Category: string read GetCategory write SetCategory;
    property Background: IBackground read GetBackGround write SetBackGround;
    property Rules: TList<IRule> read GetRules;
    property BeforeHooks: TList<IHook> read GetBeforeHooks;
    property AfterHooks: TList<IHook> read GetAfterHooks;
    procedure AddPendingComment(const Text: string);
    function TakePendingComments: TArray<string>;
    function GetPendingComments: TArray<string>;
    property ImplicitRule: IRule read FImplicitRule;  // Solo para builders
    procedure SetContextCreator(const Creator: TFunc<TObject>);  // Para builders
  end;

  /// <summary>
  /// Suite is the root node containing all Features.
  /// Provides global setup/teardown for the entire test run.
  /// </summary>
  TSpecSuite = class(TSpecItem, ISpecSuite)
  strict private
    FTitle: string;
    FFeatures: TList<IFeature>;
    FBeforeHooks: TList<IHook>;
    FAfterHooks: TList<IHook>;
    FSuiteContext: TObject;
    FContextCreator: TFunc<TObject>;
    function GetTitle: string;
    procedure SetTitle(const Value: string);
    function GetFeatures: TList<IFeature>;
    function GetBeforeHooks: TList<IHook>;
    function GetAfterHooks: TList<IHook>;
    procedure NoteHookFailure(const Hook: IHook);
  public
    constructor Create(const ATitle: string = '');
    destructor Destroy; override;
    procedure AddFeature(const Feature: IFeature);
    procedure AddBeforeHook(const Description: string; const Hook: THookProc);
    procedure AddAfterHook(const Description: string; const Hook: THookProc);
    /// <summary>
    ///   Runs every Before hook, also after one fails, and notes each failure in the suite. False
    ///   when one failed: then no feature runs.
    /// </summary>
    function RunBeforeHooks: Boolean;
    /// <summary>Runs every After hook, and notes each failure in the suite.</summary>
    procedure RunAfterHooks;
    /// Fija como se construye el contexto de suite. La invoca SetUpSuiteContext una sola vez;
    /// sin creator no hay contexto y SuiteContext queda nil.
    procedure SetContextCreator(const Creator: TFunc<TObject>);
    /// Crea el contexto de suite y lo publica en SpecContext. Lo llama quien ejecuta la suite,
    /// antes de la primera feature; sin esa llamada, UseSuiteContext<T> no construye nada.
    procedure SetUpSuiteContext;
    /// Lo retira de SpecContext y lo destruye. Va en un finally: es lo unico que lo libera.
    procedure TearDownSuiteContext;
    /// Lo que tardó la suite entera. Lo apunta quien la ejecuta, que es quien sabe dónde empieza y
    /// acaba: su contexto, sus hooks y sus features.
    procedure NoteExecTime(const Ms: Int64);
    /// Cuándo empezó la suite. Lo apunta quien la ejecuta, como NoteExecTime.
    procedure NoteStartedAt(const At: TDateTime);
    property Title: string read GetTitle write SetTitle;
    property Features: TList<IFeature> read GetFeatures;
    property BeforeHooks: TList<IHook> read GetBeforeHooks;
    property AfterHooks: TList<IHook> read GetAfterHooks;
  end;

  /// <summary>
  /// Rule agrupa escenarios relacionados dentro de una Feature.
  /// Puede tener su propio Background que se ejecuta después del Background de Feature.
  /// </summary>
  TRule<T: class, constructor> = class(TSpecItem, IRule)
  strict private
    [weak]
    FFeature: IFeature;
    FBackground: IBackground;
    FScenarios: TList<IScenario>;
    function GetBackGround: IBackground;
    procedure SetBackGround(const Value: IBackground);
    function GetFeature: IFeature;
  private
    function RunBackground(World: T): TSpecRunResult;
    function RunCheckedBackground(const Background: IBackground; World: T): TSpecRunResult;
    /// Deja Skipped los steps de los Background que prepararían sus escenarios: los de la feature y
    /// los suyos, los mismos que RunBackground ejecuta.
    procedure SkipBackground;
    function GetScenarios: TList<IScenario>;
    function CreateWorld: T;
  public
    constructor Create(const Feature: IFeature; const Description: string);overload;
    constructor Create(const Feature: IFeature; const Description: string; const Kind: TSpecItemKind);overload;
    destructor Destroy; override;
    function HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
    procedure Run(const Matcher: TSpecMatcher = nil; const DryRun: Boolean = False);reintroduce;
    property Feature: IFeature read GetFeature;
    property Background: IBackground read GetBackGround write SetBackGround;
    property Scenarios: TList<IScenario> read GetScenarios;
  end;

/// <summary>
/// Converts a TValue to string, with proper array formatting.
/// </summary>
function Val2Str(const V: TValue): string;

/// <summary>
/// Global execution context. Returns current ISpecContext.
/// </summary>
function SpecContext: ISpecContext;

/// <summary>
/// Hace activo el contexto dado y guarda el que lo estaba. Lo llama quien entra en una ejecucion.
/// </summary>
/// <remarks>
/// Sin la pila, una ejecucion anidada pisaria el Step y el Scenario de la que la lanzo, y los steps
/// siguientes de fuera leerian los de dentro. El desapilado va SIEMPRE en un finally: una excepcion
/// que escape dejaria la pila torcida y el runner mintiendo en silencio.
/// La pila es por hilo y no admite dos ejecuciones a la vez: la concurrencia esta fuera de alcance.
/// </remarks>
procedure PushSpecContext(const Context: ISpecContext);

/// <summary>
/// Restituye el contexto que estaba activo antes del Push correspondiente.
/// </summary>
procedure PopSpecContext;

/// <summary>
/// Returns the currently executing scenario. Used by Raised to access pending exceptions.
/// </summary>
function GetCurrentScenario: IScenario;

/// <summary>
/// Sets the currently executing scenario. Used internally by TScenario.Run.
/// </summary>
procedure SetCurrentScenario(const Value: IScenario);

implementation
uses
  System.RegularExpressions,
  System.Diagnostics,
  Daf.MiniSpec.Expects,
  Daf.MiniSpec;

threadvar
  /// <summary>
  /// Global execution context. Access via SpecContext function.
  /// </summary>
  GSpecContext: ISpecContext;
  /// Los contextos suspendidos por un Push, el mas reciente al final.
  GContextStack: TArray<ISpecContext>;

{ TCapturedRaise }

class function TCapturedRaise.Empty: TCapturedRaise;
begin
  Result.WasRaised := False;
  Result.ExceptionClass := nil;
  Result.ExceptionMessage := '';
end;

class function TCapturedRaise.From(E: Exception): TCapturedRaise;
begin
  Result.WasRaised := Assigned(E);
  if Result.WasRaised then
  begin
    Result.ExceptionClass := ExceptClass(E.ClassType);
    Result.ExceptionMessage := E.Message;
  end
  else
  begin
    Result.ExceptionClass := nil;
    Result.ExceptionMessage := '';
  end;
end;

function Val2Str(const V: TValue): string;
begin
  if V.IsArray then
  begin
    var StrAry: TArray<string>;
    SetLength(StrAry, V.GetArrayLength);
    for var idx := 0 to V.GetArrayLength - 1 do
    begin
      StrAry[idx] := Val2Str(V.GetArrayElement(idx));
    end;
    Result := '[' + string.Join(', ', StrAry) + ']';
  end
  else
    Result := V.ToString;
end;

{ TSpecTags }

procedure TSpecTags.AddFrom(const Text: string);
begin
  var RegEx := TRegEx.Create('@([a-zA-Z0-9_\-:]+)');
  var Matches := RegEx.Matches(Text);
  for var Match in Matches do
  begin
    var NewTag := Match.Groups[1].Value;
    if not Contains(NewTag) then
      FTags := FTags + [NewTag];
  end;
end;

procedure TSpecTags.Merge(const Other: TSpecTags);
begin
  for var Tag in Other.FTags do
    if not Contains(Tag) then
      FTags := FTags + [Tag];
end;

function TSpecTags.Contains(const Tag: string): Boolean;
begin
  for var MyTag in FTags do
    if SameText(MyTag, Tag) then
      Exit(True);
  Result := False;
end;

function TSpecTags.ContainsAll(const Tags: TArray<string>): Boolean;
begin
  for var Tag in Tags do
    if not Contains(Tag) then
      Exit(False);
  Result := True;
end;

function TSpecTags.ContainsAny(const Tags: TArray<string>): Boolean;
begin
  for var Tag in Tags do
    if Contains(Tag) then
      Exit(True);
  Result := False;
end;

function TSpecTags.ToArray: TArray<string>;
begin
  Result := FTags;
end;

{ TSpecRunInfo }

procedure TSpecRunInfo.Clear;
begin
  State := TSpecRunState.srsPrepared;
  Result := TSpecRunResult.srrNone;
  ExecTimeMs := 0;
  StartedAt := 0;
  FreeAndNil(Error);
  for var K := Low(TResultKind) to High(TResultKind) do
    Counts[K] := 0;
end;

procedure TSpecRunInfo.SetError;
begin
  // Free any previous error to avoid memory leaks
  FreeAndNil(Error);
  // Acquire ownership of the current exception
  Error := Exception(AcquireExceptionObject);
end;

procedure TSpecRunInfo.SetError(E: Exception);
begin
  // Free any previous error to avoid memory leaks
  FreeAndNil(Error);
  // Take ownership of the provided exception
  Error := E;
end;

function TSpecRunInfo.ErrMsg: string;
begin
  if Assigned(Error) then
    Result := Error.Message
  else
    Result := '';
end;

function TSpecRunInfo.IsSuccess: Boolean;
begin
  Result := (not (Self.Result in [srrFail, srrError, srrUndefined])) and (Counts[rkFail] = 0) and (Counts[rkUndefined] = 0);
end;

function TSpecRunInfo.PassCount: Cardinal;
begin
  Result := Counts[rkPass];
end;

function TSpecRunInfo.FailCount: Cardinal;
begin
  Result := Counts[rkFail];
end;

function TSpecRunInfo.SkipCount: Cardinal;
begin
  Result := Counts[rkSkipped];
end;

function TSpecRunInfo.PendingCount: Cardinal;
begin
  Result := Counts[rkPending];
end;

function TSpecRunInfo.UndefinedCount: Cardinal;
begin
  Result := Counts[rkUndefined];
end;

function TSpecRunInfo.TotalCount: Cardinal;
begin
  Result := Counts[rkPass] + Counts[rkFail] + Counts[rkSkipped] + Counts[rkPending] + Counts[rkUndefined];
end;

{ TSpecItem }

constructor TSpecItem.Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string);
begin
  inherited Create;
  FKind := Kind;
  FParent := Parent;
  FDescription := Description;
  if FKind in [sikFeature, sikRule, sikScenario, sikScenarioOutline, sikExample] then
    FTags.AddFrom(Description);
end;

function TSpecItem.GetComments: TArray<string>;
begin
  Result := FComments;
end;

procedure TSpecItem.AddComments(const Lines: TArray<string>);
begin
  FComments := FComments + Lines;
end;

function TSpecItem.GetKind: TSpecItemKind;
begin
  Result := FKind;
end;

function TSpecItem.PlaceHolder(Template, PHName, PHValue: string): string;
begin
  Result := StringReplace(Template, '<' + PHName + '>', '#{' + PHValue + '}', [rfReplaceAll]);
end;

destructor TSpecItem.Destroy;
begin
  FreeAndNil(FRunInfo.Error);
  inherited;
end;

procedure TSpecItem.ExpandPlaceholders(const World: TObject);
const
  // A placeholder never continues a word: it opens at the start of the description
  // or after a separator. The lookbehind is what tells `<Expected>` apart from the
  // `<T>` of a generic type — `AsType<T>`, `TList<T>`, `IQueryable<T>` — which is
  // ordinary prose in a suite that tests generic code and must be left alone.
  //
  // The boundary is asserted only BEFORE the placeholder, on purpose. A generic
  // always carries its identifier glued to the `<`, so that side does the whole
  // job; requiring one AFTER the `>` would cost legitimate steps like
  // 'the <n>th attempt' or 'the <name>Model is loaded' their substitution, and
  // silently. Nested generics (`TList<TList<T>>`) are caught here too: the inner
  // `<T>` follows a letter.
  PlaceholderPattern = '(?<![A-Za-z0-9_])<(\w+)>';
begin
  var RttiCtx: TRttiContext;
  var Regex := TRegEx.Create(PlaceholderPattern);
  var RTTType := RttiCtx.GetType(World.ClassInfo) as TRttiInstanceType;

  for var Match in Regex.Matches(FDescription) do
  begin
    var PHName := Match.Groups[1].Value;
    var Field := RTTType.GetField(PHName);
    // Still loud: a misspelled placeholder in an Outline would otherwise print
    // garbage and pass.
    if not Assigned(Field) then
      raise Exception.CreateFmt(
        '%s: placeholder <%s> has no matching field in World %s. If it was meant ' +
        'as a generic type, write it without the angle brackets — a placeholder is ' +
        'recognised only when it does not continue a word.',
        [FDescription, PHName, World.ClassName]);
    var ValueStr := Val2Str(Field.GetValue(World));
    FDescription := PlaceHolder(FDescription, PHName, ValueStr);
  end;
end;

procedure TSpecItem.Run(World: TObject);
begin
  ExpandPlaceholders(World);
  FRunInfo.Clear;
end;

procedure TSpecItem.MarkAsPending;
begin
  FRunInfo.Result := srrPending;
  FRunInfo.State := srsFinished;
end;

procedure TSpecItem.MarkAsSkipped;
begin
  FRunInfo.Result := srrSkipped;
  FRunInfo.State := srsFinished;
end;

procedure TSpecItem.MarkAsUndefined;
begin
  FRunInfo.Result := srrUndefined;
  FRunInfo.State := srsFinished;
end;

procedure TSpecItem.MarkAsError;
begin
  FRunInfo.Result := srrError;
  FRunInfo.SetError;
  FRunInfo.State := srsFinished;
  IncCount(rkFail);
end;

procedure TSpecItem.IncCount(Kind: TResultKind);
begin
  Inc(FRunInfo.Counts[Kind]);
  if Assigned(FParent) then
    FParent.IncCount(Kind);
end;

function TSpecItem.GetDescription: string;
begin
  Result := FDescription;
end;

function TSpecItem.GetParent: ISpecItem;
begin
  Result := FParent;
end;

procedure TSpecItem.SetParent(const Value: ISpecItem);
begin
  FParent := Value;
end;

function TSpecItem.GetRunInfo: TSpecRunInfo;
begin
  Result := FRunInfo;
end;

function TSpecItem.GetTags: TSpecTags;
begin
  Result := FTags;
end;

function TSpecItem.GetEffectiveTags: TSpecTags;
begin
  // EffectiveTags = DeclaredTags + Parent.EffectiveTags
  Result := FTags;
  if Assigned(FParent) then
    Result.Merge(FParent.EffectiveTags);
end;

function TSpecItem.GetKeyWord: string;
begin
  case FKind of
    sikFeature: Result := 'Feature';
    sikImplicitRule: Result := '';
    sikRule: Result := 'Rule';
    sikBackground: Result := 'Background';
    sikScenario: Result := 'Scenario';
    sikScenarioOutline: Result := 'Scenario Outline';
    sikExample: Result := 'Example';
    sikExampleInit: Result := '';
    sikGiven: Result := 'Given';
    sikWhen: Result := 'When';
    sikThen: Result := 'Then';
    sikAnd: Result := 'And';
    sikBut: Result := 'But';
    else
      Result := '';
  end;
end;

function TSpecItem.GetLevel: Byte;
begin
  if FKind = sikFeature then
    Result := 0
  else if Assigned(FParent) then
    Result := FParent.Level + 1
  else
    Result := 0;
end;

{ TScenarioStep<T> }

constructor TScenarioStep<T>.Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: TStepProc<T>);
begin
  inherited Create(Kind, Parent, Description);
  FProc := Proc;
  FDataTable := nil;
  FWrittenAs := Kind;
end;

constructor TScenarioStep<T>.Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: TStepProc<T>; const ADataTable: TDataTable);
begin
  inherited Create(Kind, Parent, Description);
  FProc := Proc;
  if Length(ADataTable) > 0 then
    FDataTable := TDataTableObj.Create(ADataTable)
  else
    FDataTable := nil;
  FWrittenAs := Kind;
end;

function TScenarioStep<T>.GetWrittenAs: TSpecItemKind;
begin
  Result := FWrittenAs;
end;

procedure TScenarioStep<T>.SetWrittenAs(const Value: TSpecItemKind);
begin
  FWrittenAs := Value;
end;

destructor TScenarioStep<T>.Destroy;
begin
  FProc := nil;
  FDataTable.Free;
  inherited;
end;

procedure TScenarioStep<T>.SetProc(const AProc: TStepProc<T>);
begin
  FProc := AProc;
end;

procedure TScenarioStep<T>.DeclarePending;
begin
  FDeclaredPending := True;
end;

function TScenarioStep<T>.GetDataTable: TDataTableObj;
begin
  Result := FDataTable;
end;

procedure TScenarioStep<T>.Run(World: TObject);
var
  Ctx: TSpecContextImpl;
begin
  // Every run starts from what the builder declared, not from the result of the previous one: the
  // steps of a Background are the same objects for every scenario it prepares.
  if FDeclaredPending then
  begin
    FRunInfo.Clear;
    MarkAsPending;
    Exit;
  end;

  var SW := TStopwatch.StartNew;
  try
    inherited Run(World);
    FRunInfo.State := srsRunning;
    FRunInfo.Result := srrSuccess;
    if Assigned(FProc) then
    begin
      // Usar contexto global
      Ctx := TSpecContextImpl(SpecContext);
      Ctx.SetStep(Self);
      Ctx.SetDataTable(FDataTable);
      FProc(World as T);
      // Clear DataTable after step execution
      Ctx.SetDataTable(nil);
    end;
  except
    on E: ExpectFail do
    begin
      FRunInfo.Result := srrFail;
      FRunInfo.SetError;
    end;
    on E: Exception do
    begin
      // For When steps, capture exception info instead of marking as error
      // The Then step will verify it with ExpectException(Raised)
      var Scenario := GetCurrentScenario;
      if (FKind = sikWhen) and Assigned(Scenario) then
      begin
        Scenario.CapturedRaise := TCapturedRaise.From(E);
        FRunInfo.Result := srrSuccess;  // Don't fail yet, wait for Then to verify
      end
      else
      begin
        FRunInfo.Result := srrError;
        FRunInfo.SetError;
      end;
    end;
  end;
  FRunInfo.State := srsFinished;
  FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
end;

{ THook }

constructor THook.Create(const Kind: TSpecItemKind; const Parent: ISpecItem; const Description: string; const Proc: THookProc);
begin
  inherited Create(Kind, Parent, Description);
  FProc := Proc;
end;

procedure THook.Execute;
begin
  var SW := TStopwatch.StartNew;
  FRunInfo.State := srsRunning;
  FRunInfo.Result := srrSuccess;
  try
    if Assigned(FProc) then
      FProc();
  except
    on E: Exception do
    begin
      FRunInfo.Result := srrError;
      FRunInfo.SetError;
      // Note: Don't re-raise. Feature.Run will check RunInfo.Result
    end;
  end;
  FRunInfo.State := srsFinished;
  FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
end;

{ TBackground<T> }

constructor TBackground<T>.Create(const Feature: IFeature);
begin
  inherited Create(sikBackground, Feature, Description);
  FStepsGiven := TList<IScenarioStep>.Create;
end;

destructor TBackground<T>.Destroy;
begin
  FStepsGiven.Free;
  inherited;
end;

function TBackground<T>.GetFeature: IFeature;
begin
  Result := (Parent as IFeature);
end;

function TBackground<T>.GetStepsGiven: TList<IScenarioStep>;
begin
  Result := FStepsGiven;
end;

function TBackground<T>.Given(const Desc: string; Step: TStepProc<T>): TBackground<T>;
begin
  Result := Self;
  FStepsGiven.Add(TScenarioStep<T>.Create(sikGiven, Self, Desc, Step));
end;

function TBackground<T>.Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TBackground<T>;
begin
  Result := Self;
  FStepsGiven.Add(TScenarioStep<T>.Create(sikGiven, Self, Desc, Step, Table));
end;

procedure TBackground<T>.Run(World: TObject);
begin
  var SW := TStopwatch.StartNew;
  try
    inherited;
    FRunInfo.State := srsRunning;
    FRunInfo.Result := srrSuccess;
    if FRunInfo.Result = srrSuccess then RunSteps(GetStepsGiven, World);
  except
    on E: Exception do
    begin
      FRunInfo.Result := srrError;
      FRunInfo.SetError;
    end;
  end;
  FRunInfo.State := srsFinished;
  FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
end;

procedure TBackground<T>.RunSteps(Steps: TList<IScenarioStep>; World: TObject);
begin
  // A step that fails, is Pending or is Undefined leaves the rest unrun and gives its result to the
  // Background, as it would to a scenario if the step were its own.
  for var Step in Steps do
  begin
    if FRunInfo.Result <> srrSuccess then
    begin
      Step.MarkAsSkipped;
      Continue;
    end;
    Step.Run(World);
    case Step.RunInfo.Result of
      srrFail, srrError: FRunInfo.Result := srrFail;
      srrPending: FRunInfo.Result := srrPending;
      srrUndefined: FRunInfo.Result := srrUndefined;
    end;
  end;
end;

{ TScenario<T> }

constructor TScenario<T>.Create(const Feature: IFeature; const Description: string);
begin
  Create(Feature, Description, True);  // Por defecto añade a Feature.Scenarios
end;

constructor TScenario<T>.Create(const Feature: IFeature; const Description: string; AddToFeatureScenarios: Boolean);
begin
  inherited Create(sikScenario, Feature, Description);
  FStepsGiven := TList<IScenarioStep>.Create;
  FStepsWhen := TList<IScenarioStep>.Create;
  FStepsThen := TList<IScenarioStep>.Create;

  if AddToFeatureScenarios then
    Feature.Scenarios.Add(Self);
end;

constructor TScenario<T>.Create(const ARule: IRule; const Description: string);
begin
  // Crear escenario con Rule como parent para correcta navegación del contexto
  inherited Create(sikScenario, ARule, Description);
  FStepsGiven := TList<IScenarioStep>.Create;
  FStepsWhen := TList<IScenarioStep>.Create;
  FStepsThen := TList<IScenarioStep>.Create;
  // El Builder es responsable de añadirlo a Rule.Scenarios
end;

constructor TScenario<T>.CreateExample(const Outline: IScenarioOutline; const Description: string);
begin
  // Crear un Example con el ScenarioOutline como parent
  inherited Create(sikExample, Outline, Description);
  FStepsGiven := TList<IScenarioStep>.Create;
  FStepsWhen := TList<IScenarioStep>.Create;
  FStepsThen := TList<IScenarioStep>.Create;
  // No añadir a Feature.Scenarios aquí; el Builder lo hace después
end;

destructor TScenario<T>.Destroy;
begin
  FFailedStep := nil;
  FStepsThen.Free;
  FStepsWhen.Free;
  FStepsGiven.Free;
  inherited;
end;

function TScenario<T>.ExampleInit(Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  Self.FKind := sikExample;
  FInitExample := TScenarioStep<T>.Create(sikExampleInit, Self, '', Step);
end;

function TScenario<T>.GetFeature: IFeature;
begin
  Result := (Parent as IFeature);
end;

function TScenario<T>.GetStepsGiven: TList<IScenarioStep>;
begin
  Result := FStepsGiven
end;

function TScenario<T>.GetStepsThen: TList<IScenarioStep>;
begin
  Result := FStepsThen
end;

function TScenario<T>.GetStepsWhen: TList<IScenarioStep>;
begin
  Result := FStepsWhen
end;

function TScenario<T>.GetExampleMeta: TExampleMeta;
begin
  Result := FExampleMeta;
end;

function TScenario<T>.GetFailedStep: IScenarioStep;
begin
  Result := FFailedStep;
end;

function TScenario<T>.GetCapturedRaise: TCapturedRaise;
begin
  Result := FCapturedRaise;
end;

procedure TScenario<T>.SetCapturedRaise(const Value: TCapturedRaise);
begin
  FCapturedRaise := Value;
end;

procedure TScenario<T>.ClearCapturedRaise;
begin
  FCapturedRaise := TCapturedRaise.Empty;
end;

function TScenario<T>.ConsumeCapturedRaise: TCapturedRaise;
begin
  Result := FCapturedRaise;
  FCapturedRaise := TCapturedRaise.Empty;
end;

procedure TScenario<T>.SetExampleMeta(const Meta: TExampleMeta);
begin
  FExampleMeta := Meta;
end;

function TScenario<T>.Given(const Desc: string; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsGiven.Add(TScenarioStep<T>.Create(sikGiven, Self, Desc, Step));
end;

function TScenario<T>.Given(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsGiven.Add(TScenarioStep<T>.Create(sikGiven, Self, Desc, Step, Table));
end;

procedure TScenario<T>.RunSteps(Steps: TList<IScenarioStep>; World: TObject);
var
  i: Integer;
  Aborted: Boolean;
begin
  Aborted := False;
  for i := 0 to Steps.Count - 1 do
  begin
    if Aborted then
    begin
      Steps[i].MarkAsSkipped;
      Continue;
    end;
    Steps[i].Run(World);
    case Steps[i].RunInfo.Result of
      srrFail, srrError:
        begin
          FRunInfo.Result := srrFail;
          FFailedStep := Steps[i];
          Aborted := True;
        end;
      srrPending:
        begin
          FRunInfo.Result := srrPending;
          Aborted := True;
        end;
      srrUndefined:
        begin
          FRunInfo.Result := srrUndefined;
          Aborted := True;
        end;
    end;
  end;
end;

procedure TScenario<T>.Run(World: TObject);
var
  OldScenario: IScenario;
begin
  var SW := TStopwatch.StartNew;
  OldScenario := GetCurrentScenario;
  SetCurrentScenario(Self);
  try
    FCapturedRaise := TCapturedRaise.Empty;  // Clear any captured raise from previous run
    FFailedStep := nil;
    if Assigned(FInitExample) then
      FInitExample.Run(World);
    inherited;
    FRunInfo.State := srsRunning;
    FRunInfo.Result := srrSuccess;
    RunSteps(GetStepsGiven, World);
    if FRunInfo.Result = srrSuccess then
      RunSteps(GetStepsWhen, World)
    else
      for var Step in GetStepsWhen do Step.MarkAsSkipped;
    // Run Then steps only if scenario still passing (When exception is captured → still srrSuccess)
    if FRunInfo.Result = srrSuccess then
      RunSteps(GetStepsThen, World)
    else
      for var Step in GetStepsThen do Step.MarkAsSkipped;
    // After Then: check if there's an unconsumed captured raise
    if (FRunInfo.Result = srrSuccess) and FCapturedRaise.WasRaised then
    begin
      FRunInfo.Result := srrError;
      // Create a new exception to report the unconsumed raise
      FRunInfo.SetError(FCapturedRaise.ExceptionClass.Create(
        'Unhandled exception from When step: ' + FCapturedRaise.ExceptionMessage));
      FCapturedRaise := TCapturedRaise.Empty;
    end;
  except
    on E: Exception do
    begin
      FRunInfo.Result := srrError;
      FRunInfo.SetError;
    end;
  end;
  SetCurrentScenario(OldScenario);
  FRunInfo.State := srsFinished;
  FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
  // Propagate count to parent (Feature/Rule/Outline)
  case FRunInfo.Result of
    srrSuccess: IncCount(rkPass);
    srrFail, srrError: IncCount(rkFail);
    srrPending: IncCount(rkPending);
    srrUndefined: IncCount(rkUndefined);
  end;
end;

procedure TScenario<T>.SkipWith(const Outcome: TSpecRunResult);
begin
  Assert(Outcome in [srrPending, srrUndefined, srrSkipped]);
  for var Step in FStepsGiven do
    Step.MarkAsSkipped;
  for var Step in FStepsWhen do
    Step.MarkAsSkipped;
  for var Step in FStepsThen do
    Step.MarkAsSkipped;
  FRunInfo.Clear;
  FRunInfo.Result := Outcome;
  FRunInfo.State := srsFinished;
  case Outcome of
    srrPending: IncCount(rkPending);
    srrUndefined: IncCount(rkUndefined);
    srrSkipped: IncCount(rkSkipped);
  end;
end;

function TScenario<T>.When(const Desc: string; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsWhen.Add(TScenarioStep<T>.Create(sikWhen, Self, Desc, Step));
end;

function TScenario<T>.When(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsWhen.Add(TScenarioStep<T>.Create(sikWhen, Self, Desc, Step, Table));
end;

function TScenario<T>.&Then(const Desc: string; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsThen.Add(TScenarioStep<T>.Create(sikThen, Self, Desc, Step));
end;

function TScenario<T>.&Then(const Desc: string; const Table: TDataTable; Step: TStepProc<T>): TScenario<T>;
begin
  Result := Self;
  FStepsThen.Add(TScenarioStep<T>.Create(sikThen, Self, Desc, Step, Table));
end;

{ TScenarioOutline<T> }

constructor TScenarioOutline<T>.Create(const ARule: IRule; const Description: string; const Headers: TArray<string>);
begin
  // Crear como sikScenarioOutline y añadir a la Rule (polimorfismo)
  inherited Create(ARule.Feature, Description, False);
  FKind := sikScenarioOutline;
  FParent := ARule;
  FHeaders := Headers;
  FExamples := TList<IScenario>.Create;
  // El Outline se añade a Rule.Scenarios como cualquier otro Scenario
  (ARule as TRule<T>).Scenarios.Add(Self);
end;

destructor TScenarioOutline<T>.Destroy;
begin
  FExamples.Free;
  inherited;
end;

function TScenarioOutline<T>.GetHeaders: TArray<string>;
begin
  Result := FHeaders;
end;

function TScenarioOutline<T>.GetExamples: TList<IScenario>;
begin
  Result := FExamples;
end;

function TScenarioOutline<T>.GetExamplesComments: TArray<string>;
begin
  Result := FExamplesComments;
end;

procedure TScenarioOutline<T>.AddExamplesComments(const Lines: TArray<string>);
begin
  FExamplesComments := FExamplesComments + Lines;
end;

procedure TScenarioOutline<T>.AddExample(const Example: IScenario);
begin
  FExamples.Add(Example);
end;

procedure TScenarioOutline<T>.SetHeaders(const Headers: TArray<string>);
begin
  FHeaders := Headers;
end;

procedure TScenarioOutline<T>.Run(World: TObject);
var
  Rule: TRule<T>;
  ExampleWorld: T;
begin
  if FExamples.Count = 0 then
  begin
    inherited Run(World);
    Exit;
  end;
  // El Outline ejecuta cada Example con su propio World
  Rule := FParent as TRule<T>;
  FRunInfo.State := srsRunning;
  FRunInfo.Result := srrSuccess;

  for var Example in FExamples do
  begin
    ExampleWorld := Rule.CreateWorld;
    try
      SpecContext.Injector.Register(csScenario, ExampleWorld);
      SpecContext.SetScenarioContext(ExampleWorld);
      try
        SpecContext.Injector.InjectInto(ExampleWorld);
        // Lo que falla preparando una fila es un fallo de esa fila, no del Outline entero.
        var Prepared := srrSuccess;
        try
          Prepared := Rule.RunBackground(ExampleWorld);
        except
          Example.MarkAsError;
          Prepared := srrError;
        end;
        if Prepared = srrSuccess then
          Example.Run(ExampleWorld)
        else if Prepared in [srrPending, srrUndefined] then
          Example.SkipWith(Prepared);
        if not Example.RunInfo.IsSuccess then
          FRunInfo.Result := srrFail;
      finally
        SpecContext.SetScenarioContext(nil);
        SpecContext.Injector.Unregister(csScenario);
      end;
    finally
      ExampleWorld.Free;
    end;
  end;

  FRunInfo.State := srsFinished;
end;

procedure TScenarioOutline<T>.SkipWith(const Outcome: TSpecRunResult);
begin
  if FExamples.Count = 0 then
  begin
    inherited;
    Exit;
  end;
  for var Example in FExamples do
    Example.SkipWith(Outcome);
  FRunInfo.Result := Outcome;
  FRunInfo.State := srsFinished;
end;

{ TFeature<T>}

procedure TFeature<T>.ParseDescription(const Description: string);
var
  Lines: TArray<string>;
  I, TitleIndex, BlankAfterTitle: Integer;
  FoundTitle, FoundBlank: Boolean;
  NarrativeLines: TStringList;
begin
  // Parsear descripción: título es primera línea no vacía,
  // narrativa empieza tras al menos una línea en blanco después del título
  Lines := Description.Split([#13, #10]);
  FTitle := '';
  FNarrative := '';
  TitleIndex := -1;
  FoundTitle := False;
  FoundBlank := False;

  // Encontrar título (primera línea no vacía)
  for I := 0 to High(Lines) do
  begin
    if Lines[I].Trim <> '' then
    begin
      FTitle := Lines[I].Trim;
      TitleIndex := I;
      FoundTitle := True;
      Break;
    end;
  end;

  if not FoundTitle then Exit;

  // Buscar línea en blanco después del título
  BlankAfterTitle := -1;
  for I := TitleIndex + 1 to High(Lines) do
  begin
    if Lines[I].Trim = '' then
    begin
      BlankAfterTitle := I;
      FoundBlank := True;
      Break;
    end;
  end;

  if not FoundBlank then Exit;

  // Narrativa: desde primera línea no vacía después de la línea en blanco
  NarrativeLines := TStringList.Create;
  try
    for I := BlankAfterTitle + 1 to High(Lines) do
      NarrativeLines.Add(Lines[I]);
    FNarrative := NarrativeLines.Text.Trim;
  finally
    NarrativeLines.Free;
  end;
end;

function TFeature<T>.GetTitle: string;
begin
  Result := FTitle;
end;

function TFeature<T>.GetNarrative: string;
begin
  Result := FNarrative;
end;

function TFeature<T>.GetCategory: string;
begin
  Result := FCategory;
end;

procedure TFeature<T>.SetCategory(const Value: string);
begin
  FCategory := Value;
end;

procedure TFeature<T>.AddPendingComment(const Text: string);
begin
  FPendingComments := FPendingComments + [Text];
end;

function TFeature<T>.TakePendingComments: TArray<string>;
begin
  Result := FPendingComments;
  FPendingComments := nil;
end;

function TFeature<T>.GetPendingComments: TArray<string>;
begin
  Result := FPendingComments;
end;

constructor TFeature<T>.Create(const Description: string);
begin
  Create(Description, MiniSpec.Suite);
end;

constructor TFeature<T>.Create(const Description: string; const Suite: ISpecSuite);
begin
  inherited Create(sikFeature, nil, Description);
  ParseDescription(Description);
  FRules := TList<IRule>.Create;
  FBeforeHooks := TList<IHook>.Create;
  FAfterHooks := TList<IHook>.Create;
  // Crear Rule implícita como contenedor por defecto
  FImplicitRule := TRule<T>.Create(Self, '', sikImplicitRule);
  FRules.Add(FImplicitRule);
  Suite.AddFeature(Self as IFeature);
end;

destructor TFeature<T>.Destroy;
begin
  FFeatureContext.Free;
  FAfterHooks.Free;
  FBeforeHooks.Free;
  FRules.Free;
  inherited;
end;

function TFeature<T>.GetBackGround: IBackground;
begin
  Result := FImplicitRule.BackGround;
end;

function TFeature<T>.GetScenarios: TList<IScenario>;
begin
  // Para compatibilidad: devuelve escenarios de la Rule implícita
  Result := FImplicitRule.Scenarios;
end;

function TFeature<T>.GetRules: TList<IRule>;
begin
  Result := FRules;
end;

function TFeature<T>.GetBeforeHooks: TList<IHook>;
begin
  Result := FBeforeHooks;
end;

function TFeature<T>.GetAfterHooks: TList<IHook>;
begin
  Result := FAfterHooks;
end;

function TFeature<T>.HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
begin
  if not Assigned(Matcher) then
    Exit(True);

  // Verificar escenarios en todas las Rules (incluyendo ImplicitRule)
  for var Rule in FRules do
    if Rule.HasMatchingScenarios(Matcher) then
      Exit(True);

  Result := False;
end;

procedure TFeature<T>.Run(const Matcher: TSpecMatcher; const DryRun: Boolean);
var
  Ctx: TSpecContextImpl;
begin
  var StartedAt := Now;
  var SW := TStopwatch.StartNew;
  FRunInfo.State := srsRunning;
  FRunInfo.Result := srrSuccess;

  // El contexto y los hooks preparan y recogen lo que comparten SUS escenarios: si el filtro no deja
  // ninguno, o es un dry-run, no hay nada que preparar, y un hook que falla teñiría de rojo una
  // ejecución que no pidió esta feature. Sus reglas se recorren igual, para el recuento.
  var Prepares := not DryRun and HasMatchingScenarios(Matcher);

  // Crear FeatureContext si se configuró uno
  if Prepares and Assigned(FContextCreator) then
  begin
    FFeatureContext := FContextCreator();
    SpecContext.Injector.Register(csFeature, FFeatureContext);
    Ctx := SpecContext as TSpecContextImpl;
    Ctx.SetFeatureContext(FFeatureContext);
  end;

  try
    // Execute Before hooks (once before all scenarios)
    if Prepares then
      for var Hook in FBeforeHooks do
      begin
        Hook.Execute;
        if Hook.RunInfo.Result in [srrFail, srrError] then
        begin
          FRunInfo.Result := srrError;
          FRunInfo.SetError(Exception.Create(Hook.RunInfo.ErrMsg));
          IncCount(rkFail);
          Break;  // Stop on first hook failure
        end;
      end;

    // Only run scenarios if Before hooks succeeded
    if FRunInfo.Result = srrSuccess then
    begin
      // Ejecutar todas las Rules (incluyendo ImplicitRule)
      // Cada Rule decide internamente qué escenarios ejecutar o marcar como Skip
      for var Rule in FRules do
      begin
        Rule.Run(Matcher, DryRun);
        if Rule.RunInfo.Result in [srrFail, srrError] then
          FRunInfo.Result := srrFail;
      end;
    end;
  except
    on E: Exception do
      MarkAsError;
  end;

  // Execute After hooks (once after all scenarios, even if there were errors)
  if Prepares then
    for var Hook in FAfterHooks do
    begin
      Hook.Execute;
      if Hook.RunInfo.Result in [srrFail, srrError] then
      begin
        FRunInfo.Result := srrError;
        FRunInfo.SetError(Exception.Create(Hook.RunInfo.ErrMsg));
        IncCount(rkFail);
        // Continue executing remaining After hooks for cleanup
      end;
    end;

  // Destruir FeatureContext
  if Assigned(FFeatureContext) then
  begin
    SpecContext.Injector.Unregister(csFeature);
    Ctx := SpecContext as TSpecContextImpl;
    Ctx.SetFeatureContext(nil);
    FreeAndNil(FFeatureContext);
  end;

  FRunInfo.State := srsFinished;
  FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
  FRunInfo.StartedAt := StartedAt;
end;

procedure TFeature<T>.SetBackGround(const Value: IBackground);
begin
  FImplicitRule.BackGround := Value;
end;

procedure TFeature<T>.SetContextCreator(const Creator: TFunc<TObject>);
begin
  FContextCreator := Creator;
end;

{ TSpecSuite }

constructor TSpecSuite.Create(const ATitle: string = '');
begin
  inherited Create(sikSuite, nil, ATitle);
  FTitle := ATitle;
  FFeatures := TList<IFeature>.Create;
  FBeforeHooks := TList<IHook>.Create;
  FAfterHooks := TList<IHook>.Create;
end;

destructor TSpecSuite.Destroy;
begin
  FSuiteContext.Free;
  FAfterHooks.Free;
  FBeforeHooks.Free;
  FFeatures.Free;
  inherited;
end;

function TSpecSuite.GetTitle: string;
begin
  Result := FTitle;
end;

procedure TSpecSuite.SetTitle(const Value: string);
begin
  FTitle := Value;
end;

function TSpecSuite.GetFeatures: TList<IFeature>;
begin
  Result := FFeatures;
end;

procedure TSpecSuite.NoteHookFailure(const Hook: IHook);
begin
  // Cada fallo se suma al mensaje de la suite y a su recuento.
  var Msg := Format('%s: %s', [Hook.Description, Hook.RunInfo.ErrMsg]);
  if Assigned(FRunInfo.Error) then
    Msg := FRunInfo.ErrMsg + sLineBreak + Msg;
  FRunInfo.Result := srrError;
  FRunInfo.SetError(Exception.Create(Msg));
  IncCount(rkFail);
end;

function TSpecSuite.GetBeforeHooks: TList<IHook>;
begin
  Result := FBeforeHooks;
end;

function TSpecSuite.GetAfterHooks: TList<IHook>;
begin
  Result := FAfterHooks;
end;

procedure TSpecSuite.AddFeature(const Feature: IFeature);
begin
  FFeatures.Add(Feature);
  // Set Suite as parent so counters propagate correctly
  (Feature as TSpecItem).Parent := Self;
end;

procedure TSpecSuite.AddBeforeHook(const Description: string; const Hook: THookProc);
begin
  FBeforeHooks.Add(THook.Create(sikBefore, Self, Description, Hook));
end;

procedure TSpecSuite.AddAfterHook(const Description: string; const Hook: THookProc);
begin
  FAfterHooks.Add(THook.Create(sikAfter, Self, Description, Hook));
end;

function TSpecSuite.RunBeforeHooks: Boolean;
begin
  Result := True;
  for var Hook in FBeforeHooks do
  begin
    Hook.Execute;
    if Hook.RunInfo.Result in [srrFail, srrError] then
    begin
      NoteHookFailure(Hook);
      Result := False;
    end;
  end;
end;

procedure TSpecSuite.RunAfterHooks;
begin
  for var Hook in FAfterHooks do
  begin
    Hook.Execute;
    if Hook.RunInfo.Result in [srrFail, srrError] then
      NoteHookFailure(Hook);
  end;
end;

procedure TSpecSuite.SetContextCreator(const Creator: TFunc<TObject>);
begin
  FContextCreator := Creator;
end;

procedure TSpecSuite.SetUpSuiteContext;
begin
  if Assigned(FContextCreator) then
    FSuiteContext := FContextCreator();
  SpecContext.SetSuiteContext(FSuiteContext);
  // Publicado tambien en el injector, que es la via por la que un World lo pide con [MiniInject], igual
  // que TFeature<T>.Run hace con el suyo. Register ignora un nil, asi que una suite sin contexto no
  // registra nada.
  SpecContext.Injector.Register(csSuite, FSuiteContext);
end;

procedure TSpecSuite.TearDownSuiteContext;
begin
  SpecContext.Injector.Unregister(csSuite);
  SpecContext.SetSuiteContext(nil);
  FreeAndNil(FSuiteContext);
end;

procedure TSpecSuite.NoteExecTime(const Ms: Int64);
begin
  FRunInfo.ExecTimeMs := Ms;
end;

procedure TSpecSuite.NoteStartedAt(const At: TDateTime);
begin
  FRunInfo.StartedAt := At;
end;

{ TRule<T> }

constructor TRule<T>.Create(const Feature: IFeature; const Description: string);
begin
  Create(Feature, Description, sikRule);
end;

constructor TRule<T>.Create(const Feature: IFeature; const Description: string; const Kind: TSpecItemKind);
begin
  inherited Create(Kind, Feature, Description);
  FFeature := Feature;
  FScenarios := TList<IScenario>.Create;
end;

destructor TRule<T>.Destroy;
begin
  FScenarios.Free;
  inherited;
end;

function TRule<T>.GetFeature: IFeature;
begin
  Result := FFeature;
end;

function TRule<T>.GetBackGround: IBackground;
begin
  Result := FBackground;
end;

procedure TRule<T>.SetBackGround(const Value: IBackground);
begin
  FBackGround := Value;
end;

function TRule<T>.GetScenarios: TList<IScenario>;
begin
  Result := FScenarios;
end;

function TRule<T>.CreateWorld: T;
begin
  Result := T.Create;
end;

function TRule<T>.RunBackground(World: T): TSpecRunResult;
begin
  // Primero ejecutar Background de Feature, luego el de Rule. Uno Pending o Undefined deja sin
  // ejecutar los steps del otro, y su resultado es el del escenario. La feature guarda su Background
  // en la regla implicita, asi que para esa los dos son el mismo y se ejecuta una vez.
  Result := srrSuccess;
  if Assigned(FFeature) and Assigned(FFeature.BackGround) and (FFeature.BackGround <> FBackground) then
    Result := RunCheckedBackground(FFeature.BackGround, World);
  if Assigned(FBackground) then
    if Result = srrSuccess then
      Result := RunCheckedBackground(FBackground, World)
    else
      for var Step in FBackground.StepsGiven do
        Step.MarkAsSkipped;
end;

procedure TRule<T>.SkipBackground;
begin
  if Assigned(FFeature) and Assigned(FFeature.BackGround) then
    for var Step in FFeature.BackGround.StepsGiven do
      Step.MarkAsSkipped;
  if Assigned(FBackground) then
    for var Step in FBackground.StepsGiven do
      Step.MarkAsSkipped;
end;

function TRule<T>.RunCheckedBackground(const Background: IBackground; World: T): TSpecRunResult;
begin
  // Un Background que falla deja sin sentido el escenario que prepara: se corta aqui, como
  // cualquier otro fallo al preparar un escenario, con el step que fallo y su mensaje.
  Background.Run(World);
  Result := Background.RunInfo.Result;
  if Result in [srrPending, srrUndefined] then
    Exit;
  Result := srrSuccess;
  if not (Background.RunInfo.Result in [srrFail, srrError]) then
    Exit;
  for var Step in Background.StepsGiven do
    if Step.RunInfo.Result in [srrFail, srrError] then
      raise EBackgroundFailed.CreateFmt('%s: %s %s: %s',
        [Background.KeyWord, Step.KeyWord, Step.Description, Step.RunInfo.ErrMsg]);
  raise EBackgroundFailed.CreateFmt('%s: %s', [Background.KeyWord, Background.RunInfo.ErrMsg]);
end;

function TRule<T>.HasMatchingScenarios(const Matcher: TSpecMatcher): Boolean;
begin
  if not Assigned(Matcher) then
    Exit(True);

  for var Scenario in FScenarios do
  begin
    if Matcher(Scenario) then
      Exit(True);
  end;
  Result := False;
end;

procedure TRule<T>.Run(const Matcher: TSpecMatcher; const DryRun: Boolean);
var
  ShouldExecute: Boolean;
begin
  var SW := TStopwatch.StartNew;
  FRunInfo.State := srsRunning;
  FRunInfo.Result := srrSuccess;
  try
    for var Scenario in FScenarios do
    begin
      // Decidir si ejecutar basándose en Matcher y DryRun
      ShouldExecute := True;

      // Verificar filtro usando el Matcher completo
      if Assigned(Matcher) then
        ShouldExecute := Matcher(Scenario);

      if not ShouldExecute then
        Continue;

      // Un dry-run termina sin ejecutarlos los escenarios que el filtro deja, y lo que los
      // prepararía: así los informes listan lo que la ejecución cubriría, y el resumen lo cuenta.
      if DryRun then
      begin
        SkipBackground;
        Scenario.SkipWith(srrSkipped);
        Continue;
      end;

      // Lo que falle preparando un escenario --construir su World, inyectarlo, el Background--
      // es un fallo de ese escenario: se marca y se cuenta como cualquier otro suyo, y los que
      // vienen detrás se ejecutan igual.
      try
        // ScenarioOutline maneja sus propios Worlds (uno por Example)
        // No crear World aquí para evitar Worlds fantasma. Sin filas es un escenario como otro.
        var Outline: IScenarioOutline;
        if Supports(Scenario, IScenarioOutline, Outline) and (Outline.Examples.Count > 0) then
          Scenario.Run(nil)
        else
        begin
          var World := CreateWorld;
          try
            // El World ES el contexto de escenario, y por eso se publica antes de inyectarlo: es
            // el tercero de los tres que un [MiniInject] puede pedir, y el mas cercano al step.
            SpecContext.Injector.Register(csScenario, World);
            SpecContext.SetScenarioContext(World);
            try
              SpecContext.Injector.InjectInto(World);
              var Prepared := RunBackground(World);
              if Prepared = srrSuccess then
                Scenario.Run(World)
              else
                Scenario.SkipWith(Prepared);
            finally
              SpecContext.SetScenarioContext(nil);
              SpecContext.Injector.Unregister(csScenario);
            end;
          finally
            World.Free;
          end;
        end;
      except
        on E: Exception do
          Scenario.MarkAsError;
      end;

      if Scenario.RunInfo.Result in [srrFail, srrError] then
        FRunInfo.Result := srrFail;
    end;
  finally
    FRunInfo.State := srsFinished;
    FRunInfo.ExecTimeMs := SW.ElapsedMilliseconds;
  end;
end;

{ TSpecContextImpl }

constructor TSpecContextImpl.Create;
begin
  inherited;
  FInjector := TInjectorService.Create;
end;

destructor TSpecContextImpl.Destroy;
begin
  FInjector.Free;
  inherited;
end;

function TSpecContextImpl.Injector: TInjectorService;
begin
  Result := FInjector;
end;

function TSpecContextImpl.Suite: ISpecSuite;
begin
  Result := FSuite;
end;

function TSpecContextImpl.Feature: IFeature;
begin
  Result := FFeature;
end;

function TSpecContextImpl.Rule: IRule;
begin
  Result := FRule;
end;

function TSpecContextImpl.Scenario: IScenario;
begin
  Result := FScenario;
end;

function TSpecContextImpl.Step: IScenarioStep;
begin
  Result := FStep;
end;

function TSpecContextImpl.DataTable: TDataTableObj;
begin
  Result := FDataTable;
end;

function TSpecContextImpl.SuiteContext: TObject;
begin
  Result := FSuiteContext;
end;

function TSpecContextImpl.FeatureContext: TObject;
begin
  Result := FFeatureContext;
end;

function TSpecContextImpl.ScenarioContext: TObject;
begin
  Result := FScenarioContext;
end;

procedure TSpecContextImpl.SetStep(const Value: IScenarioStep);
begin
  FStep := Value;
end;

procedure TSpecContextImpl.SetDataTable(const Value: TDataTableObj);
begin
  FDataTable := Value;
end;

procedure TSpecContextImpl.SetScenario(const Value: IScenario);
begin
  FScenario := Value;
end;

procedure TSpecContextImpl.SetSuite(const Value: ISpecSuite);
begin
  FSuite := Value;
end;

procedure TSpecContextImpl.SetFeature(const Value: IFeature);
begin
  FFeature := Value;
end;

procedure TSpecContextImpl.SetRule(const Value: IRule);
begin
  FRule := Value;
end;

procedure TSpecContextImpl.SetSuiteContext(const Value: TObject);
begin
  FSuiteContext := Value;
end;

procedure TSpecContextImpl.SetFeatureContext(const Value: TObject);
begin
  FFeatureContext := Value;
end;

procedure TSpecContextImpl.SetScenarioContext(const Value: TObject);
begin
  FScenarioContext := Value;
end;

{ Global SpecContext }

function SpecContext: ISpecContext;
begin
  if GSpecContext = nil then
    GSpecContext := TSpecContextImpl.Create;
  Result := GSpecContext;
end;

procedure PushSpecContext(const Context: ISpecContext);
begin
  SetLength(GContextStack, Length(GContextStack) + 1);
  // Se guarda GSpecContext en crudo y no SpecContext: si nadie lo habia pedido todavia, lo que
  // toca restituir es el nil, no un contexto vacio recien construido para guardarlo.
  GContextStack[High(GContextStack)] := GSpecContext;
  GSpecContext := Context;
end;

procedure PopSpecContext;
begin
  if Length(GContextStack) = 0 then
    raise Exception.Create('PopSpecContext without Push: the stack of execution contexts is empty');
  GSpecContext := GContextStack[High(GContextStack)];
  SetLength(GContextStack, Length(GContextStack) - 1);
end;

function GetCurrentScenario: IScenario;
begin
  Result := SpecContext.Scenario;
end;

procedure SetCurrentScenario(const Value: IScenario);
var
  Ctx: TSpecContextImpl;
  Parent: ISpecItem;
begin
  Ctx := TSpecContextImpl(SpecContext);
  Ctx.SetScenario(Value);

  // Derivar Feature y Rule del Scenario navegando por parents usando Kind
  if Assigned(Value) then
  begin
    Parent := Value.Parent;
    while Assigned(Parent) do
    begin
      case Parent.Kind of
        sikRule, sikImplicitRule:
          if Ctx.Rule = nil then
            Ctx.SetRule(Parent as IRule);
        sikFeature:
          begin
            Ctx.SetFeature(Parent as IFeature);
            Break;  // Feature es el nivel más alto
          end;
      end;
      Parent := Parent.Parent;
    end;
  end
  else
  begin
    // Limpiar cuando se setea nil
    Ctx.SetRule(nil);
    Ctx.SetFeature(nil);
  end;
end;

initialization
  // Nada que inicializar

finalization
  // Liberar singleton del thread principal para evitar memory leak
  GSpecContext := nil;
  GContextStack := nil;

end.
