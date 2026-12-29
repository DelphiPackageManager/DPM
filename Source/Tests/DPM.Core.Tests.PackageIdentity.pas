unit DPM.Core.Tests.PackageIdentity;

interface

uses
  DPM.Core.Types,
  DPM.Core.Logging,
  DUnitX.TestFramework;

type
  TPackageIdentityTestFixtue = class
  private
    FLogger : ILogger;
  public

    [SetupFixture]
    procedure FixtureSetup;

    //same thing failed randomly at runtime with a regex error
    //makes no sense.
    [Test]
    [NamedTestCase('Spring4D.Core', 'Spring4D.Core-12.0-Win32-2.0.1')]
    procedure TestCreateFromString(const filename : string);

    //the IDE reads specs on several threads at once, and each checks the package's id.
    [Test]
    procedure Ids_Can_Be_Validated_On_Several_Threads;
  end;

implementation

uses
  System.SysUtils,
  System.Classes,
  TestLogger,
  DPM.Core.Packaging.IdValidator,
  DPM.Core.Package.Interfaces,
  DPM.Core.Package.Classes;

type
  //validates a good id and a bad one over and over.
  TIdValidatorThread = class(TThread)
  private
    FGoodId : string;
    FBadId : string;
    FError : string;
  protected
    procedure Execute; override;
  public
    constructor Create(const number : integer);
    property Error : string read FError;
  end;

constructor TIdValidatorThread.Create(const number : integer);
begin
  inherited Create(true);
  FGoodId := 'Company.Package' + IntToStr(number);
  FBadId := '1Company.Package' + IntToStr(number);
end;

procedure TIdValidatorThread.Execute;
var
  i : integer;
  goodId : string;
  badId : string;
begin
  try
    for i := 1 to 5000 do
    begin
      //strings of their own each time, as when they are read from a spec.
      goodId := FGoodId + IntToStr(i);
      badId := FBadId + IntToStr(i);
      if not TPackageIdValidator.IsValidPackageId(goodId) then
      begin
        FError := goodId + ' is valid';
        exit;
      end;
      if TPackageIdValidator.IsValidPackageId(badId) then
      begin
        FError := badId + ' is not valid';
        exit;
      end;
    end;
  except
    on e : Exception do
      FError := e.ClassName + ' : ' + e.Message;
  end;
end;


{ TPackageIdentityTestFixtue }

procedure TPackageIdentityTestFixtue.FixtureSetup;
begin
  FLogger := TTestLogger.Create;
end;

procedure TPackageIdentityTestFixtue.TestCreateFromString(const filename: string);
var
  identity : IPackageIdentity;
begin

  Assert.IsTrue(TPackageIdentity.TryCreateFromString(FLogger, fileName, 'test', identity));

end;

procedure TPackageIdentityTestFixtue.Ids_Can_Be_Validated_On_Several_Threads;
var
  threads : array[0..3] of TIdValidatorThread;
  errors : string;
  i : integer;
begin
  errors := '';
  for i := 0 to High(threads) do
    threads[i] := TIdValidatorThread.Create(i);
  for i := 0 to High(threads) do
    threads[i].Start;
  for i := 0 to High(threads) do
  begin
    threads[i].WaitFor;
    if threads[i].Error <> '' then
      errors := errors + threads[i].Error + sLineBreak;
    threads[i].Free;
  end;
  Assert.AreEqual('', errors);
end;



initialization
  TDUnitX.RegisterTestFixture(TPackageIdentityTestFixtue);
end.
