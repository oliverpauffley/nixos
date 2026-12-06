{
  flake.modules.homeManager.accounting = { pkgs, inputs, ... }: {
    home.packages = with pkgs; [
      # installed manually to get latest versions
      # hledger
      # hledger-ui
      # hledger-web
      # hledger-fmt
      asciinema
    ];
    programs.nushell = {
      environmentVariables = {
        LEDGER_FILE = "~/org/accounting/hledger.journal";
      };
    };
  };
}
