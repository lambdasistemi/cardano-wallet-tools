# The Linux release artifacts of one artifact version: the AppImage, the DEB and the RPM of cwt, and the checksum file
# that lists them. The checksum file carries the system in its name, so that the files of two platforms attached to one
# release do not collide.
{
  pkgs,
  system,
  bundlers,
  dev-assets,
  version,
  artifactVersion,
  package,
}:
dev-assets.lib.mkLinuxArtifacts {
  inherit
    pkgs
    system
    bundlers
    version
    artifactVersion
    ;
  executableName = "cwt";
  glibcPackage = package;
}
