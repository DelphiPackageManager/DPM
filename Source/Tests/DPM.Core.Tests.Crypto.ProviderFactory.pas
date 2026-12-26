unit DPM.Core.Tests.Crypto.ProviderFactory;

interface

uses
  DUnitX.TestFramework;

type
  //TSigningProviderFactory.CheckOptions - the settings check the CLI and DSpecCreator run before signing.
  [TestFixture]
  TSigningProviderFactoryTests = class
  public
    [Test] procedure Local_Without_Thumbprint_Or_Pfx_Is_Rejected;
    [Test] procedure Local_With_Missing_Pfx_File_Is_Rejected;
    [Test] procedure Local_With_Thumbprint_Is_Accepted;
    [Test] procedure Signotaur_Without_Endpoint_Is_Rejected;
    [Test] procedure Signotaur_Without_Api_Key_Is_Rejected;
    [Test] procedure Signotaur_Without_Certificate_Is_Rejected;
    [Test] procedure Signotaur_Complete_Is_Accepted;
    [Test] procedure KeyVault_Without_Vault_Url_Is_Rejected;
    [Test] procedure KeyVault_Without_Client_Secret_Is_Rejected;
    [Test] procedure KeyVault_Complete_Is_Accepted;
  end;

implementation

uses
  System.SysUtils,
  System.IOUtils,
  DPM.Core.Options.Sign,
  DPM.Core.Crypto.Provider.Factory;

function NewSignotaurOptions : TSignOptions;
begin
  result := TSignOptions.Create;
  result.Provider := spSignotaur;
  result.SignotaurEndpoint := 'https://signotaur.example.com';
  result.SignotaurApiKey := 'key';
  result.Thumbprint := 'ABCDEF';
end;

function NewKeyVaultOptions : TSignOptions;
begin
  result := TSignOptions.Create;
  result.Provider := spKeyVault;
  result.VaultUrl := 'https://vault.example.com';
  result.CertName := 'cert';
  result.TenantId := 'tenant';
  result.ClientId := 'client';
  result.ClientSecret := 'secret';
end;

{ TSigningProviderFactoryTests }

procedure TSigningProviderFactoryTests.Local_Without_Thumbprint_Or_Pfx_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := TSignOptions.Create;
  try
    options.Provider := spLocal;
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'No signing certificate was given');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Local_With_Missing_Pfx_File_Is_Rejected;
var
  options : TSignOptions;
  error : string;
  pfxFile : string;
begin
  pfxFile := TPath.Combine(TPath.GetTempPath, TGUID.NewGuid.ToString + '.pfx');
  options := TSignOptions.Create;
  try
    options.Provider := spLocal;
    options.PfxFile := pfxFile;
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'does not exist');
    Assert.Contains(error, pfxFile);
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Local_With_Thumbprint_Is_Accepted;
var
  options : TSignOptions;
  error : string;
begin
  options := TSignOptions.Create;
  try
    options.Provider := spLocal;
    options.Thumbprint := 'ABCDEF';
    Assert.IsTrue(TSigningProviderFactory.CheckOptions(options, error), error);
    Assert.AreEqual('', error);
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Signotaur_Without_Endpoint_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := NewSignotaurOptions;
  try
    options.SignotaurEndpoint := '';
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'Signotaur server URL');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Signotaur_Without_Api_Key_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := NewSignotaurOptions;
  try
    options.SignotaurApiKey := '';
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'Signotaur api key');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Signotaur_Without_Certificate_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := NewSignotaurOptions;
  try
    options.Thumbprint := '';
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'No Signotaur certificate');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.Signotaur_Complete_Is_Accepted;
var
  options : TSignOptions;
  error : string;
begin
  options := NewSignotaurOptions;
  try
    Assert.IsTrue(TSigningProviderFactory.CheckOptions(options, error), error);
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.KeyVault_Without_Vault_Url_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := NewKeyVaultOptions;
  try
    options.VaultUrl := '';
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'Key Vault URL');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.KeyVault_Without_Client_Secret_Is_Rejected;
var
  options : TSignOptions;
  error : string;
begin
  options := NewKeyVaultOptions;
  try
    options.ClientSecret := '';
    Assert.IsFalse(TSigningProviderFactory.CheckOptions(options, error));
    Assert.Contains(error, 'client secret');
  finally
    options.Free;
  end;
end;

procedure TSigningProviderFactoryTests.KeyVault_Complete_Is_Accepted;
var
  options : TSignOptions;
  error : string;
begin
  options := NewKeyVaultOptions;
  try
    Assert.IsTrue(TSigningProviderFactory.CheckOptions(options, error), error);
  finally
    options.Free;
  end;
end;

initialization
  TDUnitX.RegisterTestFixture(TSigningProviderFactoryTests);

end.
