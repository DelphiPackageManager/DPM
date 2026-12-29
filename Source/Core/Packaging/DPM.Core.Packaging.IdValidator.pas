unit DPM.Core.Packaging.IdValidator;

interface

uses
  System.RegularExpressions,
  DPM.Core.Constants;

// Valid Id is : Org.PackageName
// must start with a letter.

type
  TPackageIdValidator = class
  public
    class procedure ValidatePackageId(const Id : string);
    class function IsValidPackageId(const Id : string) : boolean;
  end;

implementation

uses
  System.SysUtils;

const
  //prefix must start with A-Z and must be at least 3 chars.
  cPackageIdPattern = '^[A-Z](?:\w+){2,}(?:\.\w+)+$';

{ TPackageIdValidator }

class function TPackageIdValidator.IsValidPackageId(const Id : string) : boolean;
begin
  if Id = '' then
    result := false
  else
    //a TRegEx keeps the text it is matching, so one can't be shared - specs are read on several threads at once.
    result := TRegEx.IsMatch(Id, cPackageIdPattern, [roIgnoreCase]);
end;

class procedure TPackageIdValidator.ValidatePackageId(const Id : string);
begin
  if Id = '' then
    raise EArgumentNilException.Create('Id is empty');

  if Length(Id) > cMaxPackageIdLength then
    raise EArgumentException.Create('Length of Id [' + Id + '] exceeds max Id length [' + IntToStr(cMaxPackageIdLength) + ']');

  if not IsValidPackageId(Id) then
    raise EArgumentException.Create('Invalid Package Id [' + Id + ']');

end;

end.

