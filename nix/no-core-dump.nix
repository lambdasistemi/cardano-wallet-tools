# A program that has opened a vault leaves no core dump.
#
# The programs are crashed here and nowhere else: a program holding a key
# is never crashed on the machine that builds this, whose kernel would keep
# the dump. In the virtual machine the kernel writes a dump to a folder of
# the machine, the dump is searched there, and the machine is discarded
# with the test. Only made-up keys are used, and only counts are printed.
{
  pkgs,
  # cwt and the example host of the wallet commands, as they are built
  cwt,
  hostExample,
  # test/fixtures/vault: made-up keys, vaults and their passphrase
  vault,
}:
let
  cores = "/var/lib/cores";
  inputs = "/var/lib/subjects";
  held = "/run/never-answers/held";
  passphrase = "${vault}/golden/passphrase";

  search = pkgs.writeShellScriptBin "search-dump" ''
    exec ${pkgs.python3}/bin/python3 ${./no-core-dump-search.py} "$@"
  '';

  # a program that opens a vault and then waits for a chain that does not
  # answer, its key in memory; the argument is the address it pays
  sending =
    name: program: vaultFile:
    pkgs.writeShellScript name ''
      exec 3<${passphrase}
      exec ${program} send --signing-key-vault ${vaultFile} --passphrase-fd 3 \
        --to "$1 2 ada" --yes --network-magic 42 \
        --koios-url http://127.0.0.1:9000/api/v1
    '';

  # a program that opens no vault and holds a marker the test made: its
  # dump shows that dumps are written here and that the search finds what
  # is in one
  holdsAMarker = pkgs.writeScript "holds-a-marker" ''
    #!${pkgs.python3}/bin/python3
    import time

    marker = open("${inputs}/marker", "rb").read()
    open("${inputs}/marker-held", "w").close()
    time.sleep(3600)
  '';

  test = pkgs.testers.runNixOSTest {
    name = "no-core-dump";

    nodes.machine = {
      virtualisation.memorySize = 2048;
      virtualisation.diskSize = 8192;
      virtualisation.cores = 2;

      # the kernel writes a dump as a file, not to a collector
      systemd.coredump.enable = false;
      boot.kernel.sysctl."kernel.core_pattern" = "${cores}/%e.%p";

      users.users.tester.isNormalUser = true;
      systemd.tmpfiles.rules = [
        "d ${cores} 1777 root root -"
        "d ${inputs} 0755 tester users -"
      ];

      systemd.services.never-answers = {
        wantedBy = [ "multi-user.target" ];
        serviceConfig = {
          ExecStart = "${pkgs.python3}/bin/python3 ${./no-core-dump-chain.py} 9000 ${held}";
          RuntimeDirectory = "never-answers";
        };
      };

      environment.systemPackages = [
        cwt
        search
      ];
    };

    testScript = ''
      import json

      machine.wait_for_unit("multi-user.target")
      machine.wait_for_open_port(9000)
      machine.succeed("sysctl -n kernel.core_pattern | grep -qxF '${cores}/%e.%p'")

      machine.succeed("head -c 24 /dev/urandom | od -An -tx1 | tr -d ' \\n' > ${inputs}/marker")
      machine.succeed("test $(stat -c %s ${inputs}/marker) = 48")
      address = machine.succeed(
          "su tester -c 'cwt address --signing-key ${vault}/golden/payment.skey"
          " --network-magic 42'"
      ).strip()
      # a vault of cwt's own format, of the made-up key
      machine.succeed(
          "su tester -c 'cwt seal --signing-key ${vault}/golden/payment.skey"
          " --out ${inputs}/cwt.age --passphrase-fd 3 3<${passphrase}'"
      )

      PLAIN = "plain {} ${vault}/golden/payment.skey ${passphrase}"
      EXTENDED = "extended {} ${vault}/golden/payment.addr_xsk ${passphrase}"
      MARKER = "marker {} ${inputs}/marker"


      def crash(name: str, command: str, ready: str, program: str) -> "tuple[list[str], str]":
          """Run the command, wait until it holds what it holds, kill it with
          SIGABRT and give the dumps it left and how the unit ended."""
          machine.succeed("rm -f ${cores}/*; : > ${held}")
          machine.succeed(
              f"systemd-run --unit={name} --uid=tester -p LimitCORE=infinity"
              f" -E LANG=C.UTF-8 {command}"
          )
          machine.wait_until_succeeds(ready, timeout=120)
          pid = machine.succeed(f"systemctl show -p MainPID --value {name}").strip()
          executable = machine.succeed(f"readlink /proc/{pid}/exe").strip()
          assert program in executable, f"{name}: the process is {executable}"
          machine.succeed(f"kill -ABRT {pid}")
          machine.wait_until_fails(f"test -e /proc/{pid}", timeout=300)
          status = machine.succeed(f"systemctl show -p ExecMainStatus --value {name}").strip()
          assert status == "6", f"{name}: ended with status {status}, not by SIGABRT"
          result = machine.succeed(f"systemctl show -p Result --value {name}").strip()
          dumps = machine.succeed("find ${cores} -type f").split()
          for dump in dumps:
              size = machine.succeed(f"stat -c '%s bytes, %b blocks' {dump}").strip()
              print(f"{name}: dump of {size}")
          return dumps, result


      def found(name: str, what: str, dumps: "list[str]") -> "dict[str, int]":
          totals: "dict[str, int]" = {}
          for dump in dumps:
              counts = json.loads(machine.succeed("search-dump " + what.format(dump), timeout=600))
              for form, count in counts.items():
                  totals[form] = totals.get(form, 0) + count
          report = " ".join(f"{form}={count}" for form, count in totals.items())
          print(f"{name}: {len(dumps)} dump(s); found: {report or 'nothing searched'}")
          return totals


      failures = []

      # the control: dumps are written, the search finds what a process holds,
      # and finds no key in a process that never had one
      dumps, result = crash(
          "marker", "${holdsAMarker}", "test -e ${inputs}/marker-held", "python3"
      )
      assert len(dumps) == 1, f"marker: {len(dumps)} dumps, result {result}"
      assert found("marker", MARKER, dumps)["marker"] > 0, "the search misses the marker"
      for what in (PLAIN, EXTENDED):
          counts = found("marker", what, dumps)
          assert not any(counts.values()), f"a key is found in the marker's dump: {counts}"

      opened = [
          (
              "cwt-send",
              "${sending "cwt-send" "${cwt}/bin/cwt" "${inputs}/cwt.age"} " + address,
              "bin/cwt",
              PLAIN,
          ),
          (
              "host-send",
              "${sending "host-send" "${hostExample}/bin/wallet-host-example wallet" "${vault}/golden/xsk.vault.age"} " + address,
              "wallet-host-example",
              EXTENDED,
          ),
      ]
      for name, command, program, what in opened:
          # opened the vault, as the program says, and waiting for the chain
          ready = (
              "grep -q address_utxos ${held}"
              f" && journalctl -u {name} | grep -q 'signing with'"
          )
          dumps, result = crash(name, command, ready, program)
          counts = found(name, what, dumps)
          if dumps:
              failures.append(
                  f"{name} opened a vault and left a core dump (unit result {result}),"
                  f" holding: {counts}"
              )
          elif result != "signal":
              failures.append(f"{name}: no dump file, but the unit result is {result}")

      assert not failures, "; ".join(failures)
    '';
  };
in
# qemu falls back to emulation where there is no /dev/kvm, so a builder
# without virtualisation runs the test too, slower
test.overrideTestDerivation (_: {
  requiredSystemFeatures = [ "nixos-test" ];
})
