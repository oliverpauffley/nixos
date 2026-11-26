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
        git = {
          private-commits = "blacklist()";
        };
        signing = {
          behaviour = "own";
          backend = "gpg";
          key = "898E9AF3BA558BBD27CCEC76776333D265A54BED";
        };
        "[[--scope]]" = [
          {
            "--when"."repositories" = [ "~/code/work/" ];
            git = {
              push-bookmark-prefix = "ohain-";
            };
          }
        ];

        ui = {
          "graph.style" = "square";
          log-synthetic-elided-nodes = true;
          diff-editor = ":builtin";
          editor = "emacsclient";
        };
        revsets = {
          "log" = "stack(mine() | @) | trunk() | @";
        };

        revset-aliases = {
          # Private and WIP commits that should never be pushed anywhere. Often part of
          # work-in-progress merge stacks.
          "wip()" = "description(\"wip:*\")";
          "private()" = "description(\"private:*\")";
          "blacklist()" = "wip() | private()";

          # By default, show the repo trunk, the remote bookmarks, and all remote tags. We
          # don't want to change these in most cases, but in some repos it's useful.
          "immutable_heads()" = "present(trunk()) | untracked_remote_bookmarks() | tags()";

          # stack(x, n) is the set of mutable commits reachable from 'x', with 'n'
          # parents. 'n' is often useful to customize the display and return set for
          # certain operations. 'x' can be used to target the set of 'roots' to traverse,
          # e.g. @ is the current stack.
          "stack()" = "stack(@)";
          "stack(x)" = "stack(x, 2)";
          "stack(x, n)" = "ancestors(reachable(x, mutable()), n)";

          # The current set of "open" works. It is defined as: all stacks that are
          # reachable from my working copy, or any other commit I wrote.
          # n = 1, meaning that nothing from `trunk()` is included, so all resulting
          # commits are mutable by definition.
          "open()" = "stack(mine() | @, 1)";

          # the set of 'ready()' commits. defined as the set of open commits, but nothing
          # that is blacklisted or any of their children.
          #
          # often used with gerrit, which you can use to submit whole stacks at once:
          #
          # - jj gerrit send -r 'ready()' --dry-run
          "ready()" = "open() ~ descendants(blacklist())";
        };
        template-aliases = {
          "format_short_signature(signature)" =
            "\"<\" ++ if(signature.email(), signature.email(), label(\"text warning\", \"NO EMAIL\")) ++ \">\"";
          "format_timestamp(ts)" = "\"[\" ++ ts.ago() ++ \"]\"";
          "render_bookmarks(commit)" = ''
            commit.bookmarks().map(|b|
              if(b.remote(),
                b,
                hyperlink(gh_pr_base() ++ "/tree/" ++ b.name(), b),
              )
            )
          '';

          # Commit header. This includes code to automatically link to Gerrit code reviews
          # for matching commits in a very basic way.
          "format_short_commit_header(commit)" = ''
            separate(" ",
            format_short_change_id_with_change_offset(commit),
            format_short_signature(commit.author()),
            format_timestamp(commit_timestamp(commit)),
            render_bookmarks(commit),
            commit.tags(),
            commit.working_copies(),
            format_short_commit_id(commit.commit_id()),
            if(has_ghpr_url(commit.description()),
              "[" ++
              hyperlink(
                get_ghpr_url(commit.description()),
                "GH: #1234"
              ) ++ "]"
            ),
            if(has_change_id(commit.description()),
              "[" ++
              hyperlink(
                config("gerrit.url").as_string() ++ "/q/" ++ gerrit_id(change_id),
                "CR: " ++ gerrit_id(change_id, 10)
              ) ++ "]"
            ),
            if(commit.conflict(), label("conflict", "conflict")),
            )'';
          "has_ghpr_url(s)" = "s.contains(\"GH-PR: \")";
          "get_ghpr_url(s)" = ''
            s.lines().filter(|l| l.starts_with("GH-PR: ")).map(|l| l.remove_prefix("GH-PR: ")).join("")
          '';

          # 6a6a636c is hex("jjcl").
          "has_change_id(s)" = "s.contains(\"Change-Id: I\")";
          "gerrit_id(c, n)" =
            "\"I\" ++ raw_escape_sequence(c.normal_hex().substr(0, n)) ++ if(n > 31, \"6a6a636c\")";
          "gerrit_id(c)" = "gerrit_id(c, 31)";

          "gh_pr_base()" = "\"undefined\"";
        };
        templates = {
          log_node = ''
            label("node",
              coalesce(
                if(!self, label("elided", "⇋")),
                if(current_working_copy, label("working_copy", "◉")),
                if(conflict, label("conflict", "x")),
                if(immutable, label("immutable", "◆")),
                if(description.starts_with("wip: "), label("wip", "!")),
                label("normal", "○")
              )
            )
          '';
        };
      };
    };

    programs.mergiraf.enableJujutsuIntegration = true;
  };
}
