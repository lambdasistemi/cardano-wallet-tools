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
  terminal = "${inputs}/terminal";
  held = "/run/never-answers/held";
  passphrase = "${vault}/golden/passphrase";

  search = pkgs.writeShellScriptBin "search-dump" ''
    exec ${pkgs.python3}/bin/python3 ${./no-core-dump-search.py} "$@"
  '';

  # what every `send` here is asked: the address it pays is the argument,
  # and the chain it asks is one that stops answering
  toChain = ''--to "$1 2 ada" --yes --network-magic 42 --koios-url http://127.0.0.1:9000/api/v1'';

  # a program that opens a vault and then waits for the chain, its key in
  # memory; the passphrase comes on a descriptor
  sending =
    name: program: vaultFile:
    pkgs.writeShellScript name ''
      exec 3<${passphrase}
      exec ${program} send --signing-key-vault ${vaultFile} --passphrase-fd 3 ${toChain}
    '';

  # the same, the passphrase typed at the prompt of a terminal; standard
  # error is kept apart, so that what is written there is told from what
  # the terminal shows
  typing = pkgs.writeShellScript "cwt-typed" ''
    exec ${pkgs.python3}/bin/python3 ${./no-core-dump-terminal.py} \
      ${passphrase} ${terminal} \
      ${pkgs.bash}/bin/bash -c 'exec "$@" 2>${terminal}/stderr' bash \
      ${cwt}/bin/cwt send --signing-key-vault ${inputs}/cwt.age ${toChain}
  '';

  # a command that opens no vault and waits for the chain too: it writes a
  # bundle for a key held elsewhere
  bundling = pkgs.writeShellScript "cwt-bundle" ''
    exec ${cwt}/bin/cwt send --bundle ${inputs}/bundle.json --from "$1" ${toChain}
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

  # a collector of dumps that reads them from a pipe, as systemd-coredump
  # does; the kernel does not apply a core limit of zero to one
  collector = pkgs.writeShellScript "collect-core" ''
    exec ${pkgs.coreutils}/bin/cat > ${cores}/piped.$1
  '';

  test = pkgs.testers.runNixOSTest {
    name = "no-core-dump";

    nodes.machine = {
      virtualisation.memorySize = 2048;
      virtualisation.diskSize = 8192;
      virtualisation.cores = 2;

      # the kernel writes a dump as a file; the test gives it a collector
      # for the parts that need one, and waits for it to have read
      systemd.coredump.enable = false;
      boot.kernel.sysctl."kernel.core_pattern" = "${cores}/%e.%p";
      boot.kernel.sysctl."kernel.core_pipe_limit" = 4;

      users.users.tester.isNormalUser = true;
      systemd.tmpfiles.rules = [
        "d ${cores} 1777 root root -"
        "d ${inputs} 0755 tester users -"
        "d ${terminal} 0755 tester users -"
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

      AS_FILES = "${cores}/%e.%p"
      TO_A_COLLECTOR = "|${collector} %e"
      machine.succeed(f"sysctl -n kernel.core_pattern | grep -qxF '{AS_FILES}'")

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

      # the core limit of a process and whether it is dumpable, both read by
      # root: the files of a process that is not dumpable are root's
      FORBIDDEN = ("0", False)
      UNTOUCHED = ("unlimited", True)

      CWT_SEND = "${sending "cwt-send" "${cwt}/bin/cwt" "${inputs}/cwt.age"} " + address
      HOST_SEND = "${sending "host-send" "${hostExample}/bin/wallet-host-example wallet" "${vault}/golden/xsk.vault.age"} " + address
      BUNDLE = "${bundling} " + address

      CHAIN_ASKED = "grep -q address_utxos ${held}"

      failures: "list[str]" = []


      def expect(what: str, wanted: object, got: object) -> None:
          print(f"{what}: {got}")
          if got != wanted:
              failures.append(f"{what}: {got}, not {wanted}")


      def clear() -> None:
          machine.succeed(
              "rm -rf ${cores}/* ${terminal}/* ${inputs}/bundle.json; : > ${held}"
          )


      def start(name: str, command: str, properties: str = "") -> None:
          clear()
          machine.succeed(
              f"systemd-run --unit={name} --uid=tester -p LimitCORE=infinity"
              f" -E LANG=C.UTF-8 {properties} {command}"
          )


      def settings(pid: str) -> "tuple[str, bool]":
          limit = machine.succeed(f"grep '^Max core file size' /proc/{pid}/limits").split()[4]
          owner = machine.succeed(f"stat -c %U /proc/{pid}/environ").strip()
          return limit, owner == "tester"


      def dumps_left() -> "list[str]":
          dumps = machine.succeed("find ${cores} -type f").split()
          for dump in dumps:
              size = machine.succeed(f"stat -c '%s bytes, %b blocks' {dump}").strip()
              print(f"{dump}: {size}")
          return dumps


      def found(name: str, what: str, dumps: "list[str]") -> "dict[str, int]":
          totals: "dict[str, int]" = {}
          for dump in dumps:
              counts = json.loads(machine.succeed("search-dump " + what.format(dump), timeout=600))
              for form, count in counts.items():
                  totals[form] = totals.get(form, 0) + count
          report = " ".join(f"{form}={count}" for form, count in totals.items())
          print(f"{name}: {len(dumps)} dump(s); found: {report or 'nothing searched'}")
          return totals


      def abort(name: str, pid: str) -> None:
          machine.succeed(f"kill -ABRT {pid}")
          machine.wait_until_fails(f"test -e /proc/{pid}", timeout=300)


      def crash(
          name: str,
          command: str,
          ready: str,
          program: str,
          properties: str = "",
      ) -> "tuple[tuple[str, bool], list[str], str]":
          """Run the command, wait until it holds what it holds, read its two
          settings, kill it with SIGABRT and give the dumps it left and how
          the unit ended."""
          start(name, command, properties)
          machine.wait_until_succeeds(ready.format(name=name), timeout=120)
          pid = machine.succeed(f"systemctl show -p MainPID --value {name}").strip()
          executable = machine.succeed(f"readlink /proc/{pid}/exe").strip()
          assert program in executable, f"{name}: the process is {executable}"
          in_force = settings(pid)
          abort(name, pid)
          status = machine.succeed(f"systemctl show -p ExecMainStatus --value {name}").strip()
          assert status == "6", f"{name}: ended with status {status}, not by SIGABRT"
          result = machine.succeed(f"systemctl show -p Result --value {name}").strip()
          print(machine.succeed(f"journalctl -u {name} -o cat | grep 'Main process exited'").strip())
          return in_force, dumps_left(), result


      def no_dump(name: str, what: str, dumps: "list[str]", result: str) -> None:
          """A program that opened a vault left nothing."""
          if dumps:
              counts = found(name, what, dumps)
              failures.append(
                  f"{name} opened a vault and left a core dump (unit result {result}),"
                  f" holding: {counts}"
              )
          else:
              expect(f"{name}: unit result, no dump", "signal", result)


      # the program says that it opened the vault, and waits for the chain
      OPENED = CHAIN_ASKED + " && journalctl -u {name} | grep -q 'signing with'"

      with subtest("the control: dumps are written and the search finds what is in one"):
          in_force, dumps, result = crash(
              "marker", "${holdsAMarker}", "test -e ${inputs}/marker-held", "python3"
          )
          expect("marker: core limit and dumpable", UNTOUCHED, in_force)
          assert len(dumps) == 1, f"marker: {len(dumps)} dumps, result {result}"
          assert found("marker", MARKER, dumps)["marker"] > 0, "the search misses the marker"
          for what in (PLAIN, EXTENDED):
              counts = found("marker", what, dumps)
              assert not any(counts.values()), f"a key is found in the marker's dump: {counts}"

      with subtest("a command that opens no vault is as it was"):
          in_force, dumps, result = crash("bundle", BUNDLE, CHAIN_ASKED, "bin/cwt")
          expect("bundle: core limit and dumpable", UNTOUCHED, in_force)
          expect("bundle: dumps", 1, len(dumps))

      with subtest("cwt, the passphrase on a descriptor, waiting for the chain"):
          in_force, dumps, result = crash("cwt-send", CWT_SEND, OPENED, "bin/cwt")
          expect("cwt-send: core limit and dumpable", FORBIDDEN, in_force)
          no_dump("cwt-send", PLAIN, dumps, result)

      with subtest("a host of the library, waiting for the chain"):
          in_force, dumps, result = crash(
              "host-send", HOST_SEND, OPENED, "wallet-host-example"
          )
          expect("host-send: core limit and dumpable", FORBIDDEN, in_force)
          no_dump("host-send", EXTENDED, dumps, result)

      with subtest("cwt at a terminal: both settings before a key is pressed"):
          start("cwt-typed", "${typing} " + address)
          machine.wait_until_succeeds("test -e ${terminal}/prompted", timeout=120)
          pid = machine.succeed("cat ${terminal}/pid").strip()
          expect("cwt-typed at the prompt: core limit and dumpable", FORBIDDEN, settings(pid))
          machine.succeed("touch ${terminal}/go")
          machine.wait_until_succeeds(
              CHAIN_ASKED + " && grep -q 'signing with' ${terminal}/stderr", timeout=120
          )
          abort("cwt-typed", pid)
          machine.wait_until_succeeds("test -e ${terminal}/status", timeout=60)
          expect("cwt-typed: ended by signal", "6", machine.succeed("cat ${terminal}/status").strip())
          no_dump("cwt-typed", PLAIN, dumps_left(), "signal")

      with subtest("a collector behind a pipe, where the limit of zero does not count"):
          machine.succeed(f"sysctl -w 'kernel.core_pattern={TO_A_COLLECTOR}'")
          dumps = crash("bundle-piped", BUNDLE, CHAIN_ASKED, "bin/cwt")[1]
          expect("bundle-piped: dumps the collector received", 1, len(dumps))
          in_force, dumps, result = crash("cwt-send-piped", CWT_SEND, OPENED, "bin/cwt")
          no_dump("cwt-send-piped", PLAIN, dumps, result)
          machine.succeed(f"sysctl -w 'kernel.core_pattern={AS_FILES}'")

      # the system refuses prctl: the process stays dumpable
      REFUSING = "-p 'SystemCallFilter=~prctl' -p SystemCallErrorNumber=EPERM"


      def warned(lines: "list[str]") -> "list[int]":
          return [i for i, line in enumerate(lines) if "core dump" in line and "warning" in line]


      def said(name: str) -> None:
          """One line, before the vault is opened, and no stack trace."""
          lines = machine.succeed(f"journalctl -u {name} -o cat").splitlines()
          warnings = warned(lines)
          signing = [i for i, line in enumerate(lines) if "signing with" in line]
          expect(f"{name}: warning lines", 1, len(warnings))
          expect(
              f"{name}: the warning comes before the signing",
              True,
              bool(warnings and signing and warnings[0] < signing[0]),
          )
          traces = [line for line in lines if "CallStack" in line or "ncaught exception" in line]
          expect(f"{name}: stack trace lines", 0, len(traces))


      with subtest("a setting the system refuses: said once, and the program goes on"):
          in_force, dumps, result = crash("refused", CWT_SEND, OPENED, "bin/cwt", REFUSING)
          said("refused")
          expect("refused: core limit and dumpable", ("0", True), in_force)
          no_dump("refused", PLAIN, dumps, result)
          # what the warning is about: the limit alone does not stop a pipe
          machine.succeed(f"sysctl -w 'kernel.core_pattern={TO_A_COLLECTOR}'")
          dumps = crash("refused-piped", CWT_SEND, OPENED, "bin/cwt", REFUSING)[1]
          expect("refused-piped: dumps the collector received", 1, len(dumps))
          machine.succeed(f"sysctl -w 'kernel.core_pattern={AS_FILES}'")

      with subtest("a setting the system refuses, at a terminal: standard error, before the prompt"):
          start("refused-typed", "${typing} " + address, REFUSING)
          machine.wait_until_succeeds("test -e ${terminal}/prompted", timeout=120)
          pid = machine.succeed("cat ${terminal}/pid").strip()
          expect("refused-typed at the prompt: core limit and dumpable", ("0", True), settings(pid))
          # nothing has been typed yet
          errors = machine.succeed("cat ${terminal}/stderr").splitlines()
          expect("refused-typed at the prompt: warning lines on standard error", 1, len(warned(errors)))
          shown = machine.succeed("cat ${terminal}/screen")
          expect("refused-typed at the prompt: warning on the terminal", False, "core dump" in shown)
          machine.succeed("touch ${terminal}/go")
          machine.wait_until_succeeds(
              CHAIN_ASKED + " && grep -q 'signing with' ${terminal}/stderr", timeout=120
          )
          errors = machine.succeed("cat ${terminal}/stderr").splitlines()
          expect("refused-typed: warning lines on standard error, once the key is open", 1, len(warned(errors)))
          traces = [line for line in errors if "CallStack" in line or "ncaught exception" in line]
          expect("refused-typed: stack trace lines", 0, len(traces))
          abort("refused-typed", pid)
          machine.wait_until_succeeds("test -e ${terminal}/status", timeout=60)
          no_dump("refused-typed", PLAIN, dumps_left(), "signal")

      assert not failures, "; ".join(failures)
    '';
  };
in
# qemu falls back to emulation where there is no /dev/kvm, so a builder
# without virtualisation runs the test too, slower
test.overrideTestDerivation (_: {
  requiredSystemFeatures = [ "nixos-test" ];
})
