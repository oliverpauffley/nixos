{
  flake.modules.homeManager.base = { pkgs, config, ... }: {
    home.packages = with pkgs; [
    ];
    programs.jujutsu = {
      enable = true;
      settings = {
        user = {
          email = "mrpauffley@gmail.com";
          name = "oliverhain";
        };
        signing = {
          behaviour = "own";
          backend = "gpg";
          key = "898E9AF3BA558BBD27CCEC76776333D265A54BED";
        };
        revsets = {
          "log" =
            "ancestors(trunk(), 5) | heads(::coalesce(trunk(), root()) & ::present(@))::present(@) | @:: | recently_touched_unbookmarked() | relevant_bookmarks_log()";
        };

        revset-aliases = {
          "stashed_bookmarks()" = "bookmarks(glob:'stashed/*')";
          "stashed_bookmarks_log()" = "trunk()..stashed_bookmarks()";
          "relevant_bookmarks()" = "my_bookmarks() ~ stashed_bookmarks()";
          "relevant_bookmarks_log()" = "trunk()..relevant_bookmarks()";
          "my_bookmarks()" = "bookmarks() & mine()";
          "my_bookmarks_log()" = "trunk()..my_bookmarks()";
          "private()" = "description(glob:'private:*')";
          "closest_pushable(to)" =
            "heads(::to & mutable() & ~description(exact:\"\") & (~empty() | merges()))";
          "recently_touched_unbookmarked()" =
            "(mine() & committer_date(after:\"14 days ago\")) ~ my_bookmarks_log()";
        };
      };
    };

    programs.mergiraf.enableJujutsuIntegration = true;
  };
}
