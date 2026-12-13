(******************************************************************************)
(*                                 libPasCURL                                 *)
(*            delphi and object pascal wrapper around cURL library            *)
(*                        https://github.com/curl/curl                        *)
(*                                                                            *)
(* Copyright (c) 2020                                       Ivan Semenkov     *)
(* https://github.com/isemenkov/libpascurl                  ivan@semenkov.pro *)
(*                                                          Ukraine           *)
(******************************************************************************)
(*                                                                            *)
(* This source  is free software;  you can redistribute  it and/or modify  it *)
(* under the terms of the GNU General Public License as published by the Free *)
(* Software Foundation; either version 3 of the License.                      *)
(*                                                                            *)
(* This code is distributed in the  hope that it will  be useful, but WITHOUT *)
(* ANY  WARRANTY;  without even  the implied  warranty of MERCHANTABILITY  or *)
(* FITNESS FOR A PARTICULAR PURPOSE.  See the  GNU General Public License for *)
(* more details.                                                              *)
(*                                                                            *)
(* A copy  of the  GNU General Public License is available  on the World Wide *)
(* Web at <http://www.gnu.org/copyleft/gpl.html>. You  can also obtain  it by *)
(* writing to the Free Software Foundation, Inc., 51  Franklin Street - Fifth *)
(* Floor, Boston, MA 02110-1335, USA.                                         *)
(*                                                                            *)
(******************************************************************************)

unit curl.utils.cookies_list;

{$IFDEF FPC}
  {$mode objfpc}{$H+}
{$ENDIF}
{$IFOPT D+}
  {$DEFINE DEBUG}
{$ENDIF}

interface

uses
  SysUtils, libpascurl, container.arraylist, utils.functor, utils.pair;

type
  TCookiesList = class
  public
    type
      TCookieKeyValue = {$IFDEF FPC}type specialize{$ENDIF} TPair<String,
        String>;
  public
    constructor Create;
    destructor Destroy; override;

    { Append a cookie to the list. }
    procedure Append (ACookie : String); overload;

    { Append a curl library cookies list. }
    procedure Append (ACookies : pcurl_slist); overload;

    { Remove all cookies from list. }
    procedure Clear;

    { Return TRUE if cookie contains in list. }
    function Has (ACookieKey : String) : Boolean;

    { Return cookie value. }
    function Value (ACookieKey : String) : String;

    { Return formatted cookie string. }
    function FormatCookie : String;
  protected
    type
      TCookies = {$IFDEF FPC}specialize{$ENDIF} TArrayList<String,
        TCompareFunctorString>;
  protected
    function Search (ACookieKey : String; out AValue : String) : Boolean;
    procedure Split (ACookie : String; out AKey : String; out AValue : String);
    function Parse (ACookie : String) : TCookieKeyValue; 
  protected
    FCookies : TCookies;
  public
    { Return enumerator for in operator. }
    function GetEnumerator : TCookies.TIterator;
  end;

implementation

constructor TCookiesList.Create;
begin
  FCookies := TCookies.Create;
end;

destructor TCookiesList.Destroy;
begin
  FreeAndNil(FCookies);
  inherited Destroy;
end;

function TCookiesList.GetEnumerator : TCookies.TIterator;
begin
  Result := FCookies.GetEnumerator;
end;

function TCookiesList.Parse (ACookie : String) : TCookieKeyValue;
var
  itemKey, itemValue : String;
begin
  Split(ACookie, itemKey, itemValue);
  Result := TCookieKeyValue.Create(itemKey, itemValue);
end;

function CookieKeyRange (const ACookie : String; out AFirst : Integer;
  out ALast : Integer; out AValueStart : Integer; out ATrimValue : Boolean) :
  Boolean;
var
  i, tabs : Integer;
begin
  tabs := 0;
  AFirst := 1;
  for i := 1 to Length(ACookie) do
    if ACookie[i] = #9 then
    begin
      Inc(tabs);
      if tabs = 5 then
        AFirst := i + 1
      else if tabs = 6 then
        AValueStart := i + 1;
    end;

  if tabs = 6 then
  begin
    ALast := AValueStart - 2;
    ATrimValue := False;
  end else
  begin
    AFirst := 1;
    AValueStart := Pos('=', ACookie) + 1;
    if AValueStart = 1 then
      Exit(False);
    ALast := AValueStart - 2;
    ATrimValue := True;
  end;

  while (AFirst <= ALast) and (ACookie[AFirst] <= ' ') do
    Inc(AFirst);
  while (ALast >= AFirst) and (ACookie[ALast] <= ' ') do
    Dec(ALast);
  Result := ALast >= AFirst;
end;

function CookieValue (const ACookie : String; AValueStart : Integer;
  ATrimValue : Boolean) : String;
begin
  Result := Copy(ACookie, AValueStart, Length(ACookie) - AValueStart + 1);
  if ATrimValue then
    Result := Trim(Result);
end;

procedure TCookiesList.Split (ACookie : String; out AKey : String;
  out AValue : String);
var
  first, last, valueStart : Integer;
  trimValue : Boolean;
begin
  if not CookieKeyRange(ACookie, first, last, valueStart, trimValue) then
  begin
    AKey := '';
    AValue := '';
    Exit;
  end;

  AKey := Copy(ACookie, first, last - first + 1);
  AValue := CookieValue(ACookie, valueStart, trimValue);
end;

function TCookiesList.Search (ACookieKey : String; out AValue : String) :
  Boolean;
var
  StrValue : String;
  first, last, valueStart, i : Integer;
  trimValue, match : Boolean;
begin
  for StrValue in FCookies do
  begin
    if not CookieKeyRange(StrValue, first, last, valueStart, trimValue) or
      (last - first + 1 <> Length(ACookieKey)) then
      Continue;

    match := True;
    for i := 0 to Length(ACookieKey) - 1 do
      if LowerCase(StrValue[first + i]) <> LowerCase(ACookieKey[i + 1]) then
      begin
        match := False;
        Break;
      end;

    if match then
    begin
      AValue := CookieValue(StrValue, valueStart, trimValue);
      Exit(True);
    end;
  end;

  AValue := '';
  Result := False;
end;

procedure TCookiesList.Append (ACookie : String);
begin
  FCookies.Append(ACookie);
end;

procedure TCookiesList.Append (ACookies : pcurl_slist);
var
  head : pcurl_slist;
begin
  head := ACookies;

  while ACookies <> nil do
  begin
    Append(ACookies^.data);    
    ACookies := ACookies^.next;
  end;

  curl_slist_free_all(head);
end;

procedure TCookiesList.Clear;
begin
  FCookies.Clear;
end;

function TCookiesList.Has (ACookieKey : String) : Boolean;
var
  itemValue : String;
begin
  Result := Search(ACookieKey, itemValue);
end;

function TCookiesList.Value (ACookieKey : String) : String;
begin
  Search(ACookieKey, Result);
end;

function TCookiesList.FormatCookie : String;
var
  CookieStr, itemKey, itemValue : String;
begin
  Result := '';

  for CookieStr in FCookies do
  begin
    Split(CookieStr, itemKey, itemValue);
    if itemKey <> '' then
      Result := Result + itemKey + '=' + itemValue + ';';
  end;  
end;

end.
