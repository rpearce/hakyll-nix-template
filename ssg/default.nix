{ mkDerivation
, base
, bytestring
, containers
, directory
, filepath
, hakyll
, lib
, pandoc
, slugger
, tagsoup
, text
, time
}:
mkDerivation {
  pname = "ssg";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    base
    bytestring
    containers
    directory
    filepath
    hakyll
    pandoc
    slugger
    tagsoup
    text
    time
  ];
  license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
  mainProgram = "hakyll-site";
}
