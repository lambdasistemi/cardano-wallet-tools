# The Linux release artifacts of one artifact version: the AppImage, the DEB and the RPM of cwt, the static (musl)
# tarball when a static build is given, and the checksum file that lists them. The checksum file carries the system in
# its name, so that the files of two platforms attached to one release do not collide.
{
  pkgs,
  system,
  bundlers,
  dev-assets,
  version,
  artifactVersion,
  package,
  # the static build of cwt, on the systems that ship a tarball of it
  muslPackage ? null,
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
  # The DEB and the RPM published up to 0.14.0 carry the version 1.0, taken from
  # a store name with no version, which apt and rpm sort above the releases.
  versionEpoch = 1;
  glibcPackage = package;
  inherit muslPackage;
}
