{-# LANGUAGE Arrows #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Niv.GitHub.Test where

import Control.Monad
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor
import qualified Data.HashMap.Strict as HMS
import Data.IORef
import Data.Maybe (mapMaybe)
import qualified Data.Text as T
import Niv.Cmd
import Niv.Git.Cmd (gitCmd)
import Niv.GitHub
import Niv.GitHub.API
import Niv.GitHub.Cmd (githubCmd)
import Niv.Local.Cmd (localCmd)
import Niv.Sources
import Niv.Update
import qualified Test.Tasty as Tasty
import Test.Tasty.HUnit ((@=?))
import qualified Test.Tasty.HUnit as Tasty

-- | Only "owner/repo" is a GitHub shortcut
test_githubShortcutParse :: Tasty.TestTree
test_githubShortcutParse =
  Tasty.testGroup "shortcut parse" $
    [ parses "nmattia/niv" "nmattia" "niv",
      parses "some-org/some_repo.nix" "some-org" "some_repo.nix",
      -- not valid on github.com, but valid on other hosts (see GITHUB_HOST)
      parses "jane.doe/my.repo" "jane.doe" "my.repo"
    ]
      <> map
        ignores
        [ "foo",
          "https://github.com/stedolan/jq",
          "https://gitlab.com/simple-nixos-mailserver/nixos-mailserver",
          "https://gitlab.com/simple-nixos-mailserver/nixos-mailserver.git",
          "ssh://git@github.com/stedolan/jq",
          "git@github.com:nmattia/niv",
          "./foo",
          "../foo",
          "/foo/bar",
          "~/path/to/repo.git",
          "foo/bar.git",
          "foo/bar/baz"
        ]
  where
    parse = parseCmdShortcut githubCmd
    parses str owner repo =
      Tasty.testCase (T.unpack str) $
        Just
          ( PackageName repo,
            PackageSpec $ KM.fromList ["owner" .= Aeson.String owner, "repo" .= Aeson.String repo]
          )
          @=? parse str
    ignores str = Tasty.testCase (T.unpack str) $ Nothing @=? parse str

-- | 'niv add' errors out if a shortcut is matched by several commands
-- (https://github.com/nmattia/niv/issues/452)
test_shortcutsUnambiguous :: Tasty.TestTree
test_shortcutsUnambiguous =
  Tasty.testGroup "shortcuts match at most one command" $
    map
      matches
      [ ("nmattia/niv", ["github"]),
        ("https://gcc.gnu.org/git/gcc.git", ["git"]),
        ("https://gitlab.com/simple-nixos-mailserver/nixos-mailserver.git", ["git"]),
        ("https://gitlab.com/simple-nixos-mailserver/nixos-mailserver", []),
        ("ssh://git@github.com/stedolan/jq", ["git"]),
        ("git@github.com:nmattia/niv", ["git"]),
        ("~/path/to/repo.git", ["git"]),
        ("./foo", ["local"]),
        ("/foo/bar", ["local"]),
        ("../foo", []),
        ("jane.doe/repo", ["github"]),
        ("foo", [])
      ]
  where
    matches (str, expected) =
      Tasty.testCase (T.unpack str) $
        expected @=? mapMaybe (\cmd -> name cmd <$ parseCmdShortcut cmd str) [gitCmd, localCmd, githubCmd]

test_githubInitsProperly :: IO ()
test_githubInitsProperly = do
  actualState <- evalUpdate initialState $ proc () ->
    githubUpdate prefetch latestRev ghRepo -< ()
  unless ((snd <$> actualState) == expectedState) $
    error $
      "State mismatch: " <> show actualState
  where
    prefetch _ _ = pure "some-sha"
    latestRev _ _ _ = pure "some-rev"
    ghRepo _ _ =
      pure
        GithubRepo
          { repoDescription = Just "some-descr",
            repoHomepage = Just "some-homepage",
            repoDefaultBranch = Just "master"
          }
    initialState =
      HMS.fromList
        [ ("owner", (Free, "nmattia")),
          ("repo", (Free, "niv"))
        ]
    expectedState =
      HMS.fromList
        [ ("owner", "nmattia"),
          ("repo", "niv"),
          ("homepage", "some-homepage"),
          ("description", "some-descr"),
          ("branch", "master"),
          ("url", "https://github.com/nmattia/niv/archive/some-rev.tar.gz"),
          ("rev", "some-rev"),
          ("sha256", "some-sha"),
          ("type", "tarball"),
          ("url_template", "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz")
        ]

test_githubUpdates :: IO ()
test_githubUpdates = do
  actualState <- evalUpdate initialState $ proc () ->
    githubUpdate prefetch latestRev ghRepo -< ()
  unless ((snd <$> actualState) == expectedState) $
    error $
      "State mismatch: " <> show actualState
  where
    prefetch _ _ = pure "new-sha"
    latestRev _ _ _ = pure "new-rev"
    ghRepo _ _ =
      pure
        GithubRepo
          { repoDescription = Just "some-descr",
            repoHomepage = Just "some-homepage",
            repoDefaultBranch = Just "master"
          }
    initialState =
      HMS.fromList
        [ ("owner", (Free, "nmattia")),
          ("repo", (Free, "niv")),
          ("homepage", (Free, "some-homepage")),
          ("description", (Free, "some-descr")),
          ("branch", (Free, "master")),
          ("url", (Free, "https://github.com/nmattia/niv/archive/some-rev.tar.gz")),
          ("rev", (Free, "some-rev")),
          ("sha256", (Free, "some-sha")),
          ("type", (Free, "tarball")),
          ("url_template", (Free, "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz"))
        ]
    expectedState =
      HMS.fromList
        [ ("owner", "nmattia"),
          ("repo", "niv"),
          ("homepage", "some-homepage"),
          ("description", "some-descr"),
          ("branch", "master"),
          ("url", "https://github.com/nmattia/niv/archive/new-rev.tar.gz"),
          ("rev", "new-rev"),
          ("sha256", "new-sha"),
          ("type", "tarball"),
          ("url_template", "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz")
        ]

test_githubDoesntOverrideRev :: IO ()
test_githubDoesntOverrideRev = do
  actualState <- evalUpdate initialState $ proc () ->
    githubUpdate prefetch latestRev ghRepo -< ()
  unless ((snd <$> actualState) == expectedState) $
    error $
      "State mismatch: " <> show actualState
  where
    prefetch _ _ = pure "new-sha"
    latestRev _ _ _ = error "shouldn't fetch rev"
    ghRepo _ _ = error "shouldn't fetch repo"
    initialState =
      HMS.fromList
        [ ("owner", (Free, "nmattia")),
          ("repo", (Free, "niv")),
          ("homepage", (Free, "some-homepage")),
          ("description", (Free, "some-descr")),
          ("branch", (Free, "master")),
          ("url", (Free, "https://github.com/nmattia/niv/archive/some-rev.tar.gz")),
          ("rev", (Locked, "custom-rev")),
          ("sha256", (Free, "some-sha")),
          ("type", (Free, "tarball")),
          ("url_template", (Free, "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz"))
        ]
    expectedState =
      HMS.fromList
        [ ("owner", "nmattia"),
          ("repo", "niv"),
          ("homepage", "some-homepage"),
          ("description", "some-descr"),
          ("branch", "master"),
          ("url", "https://github.com/nmattia/niv/archive/custom-rev.tar.gz"),
          ("rev", "custom-rev"),
          ("sha256", "new-sha"),
          ("type", "tarball"),
          ("url_template", "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz")
        ]

-- TODO: HMS diff for test output
test_githubURLFallback :: IO ()
test_githubURLFallback = do
  actualState <- evalUpdate initialState $ proc () ->
    githubUpdate prefetch latestRev ghRepo -< ()
  unless ((snd <$> actualState) == expectedState) $
    error $
      "State mismatch: " <> show actualState
  where
    prefetch _ _ = pure "some-sha"
    latestRev _ _ _ = error "shouldn't fetch rev"
    ghRepo _ _ = error "shouldn't fetch repo"
    initialState =
      HMS.fromList
        [ ("url_template", (Free, "https://foo.com/<baz>.tar.gz")),
          ("baz", (Free, "tarball"))
        ]
    expectedState =
      HMS.fromList
        [ ("url_template", "https://foo.com/<baz>.tar.gz"),
          ("baz", "tarball"),
          ("url", "https://foo.com/tarball.tar.gz"),
          ("sha256", "some-sha"),
          ("type", "tarball")
        ]

test_githubUpdatesOnce :: IO ()
test_githubUpdatesOnce = do
  ioref <- newIORef False
  tmpState <- evalUpdate initialState $ proc () ->
    githubUpdate (prefetch ioref) latestRev ghRepo -< ()
  unless ((snd <$> tmpState) == expectedState) $
    error $
      "State mismatch: " <> show tmpState
  -- Set everything free
  let tmpState' = HMS.map (first (\_ -> Free)) tmpState
  actualState <- evalUpdate tmpState' $ proc () ->
    githubUpdate (prefetch ioref) latestRev ghRepo -< ()
  unless ((snd <$> actualState) == expectedState) $
    error $
      "State mismatch: " <> show actualState
  where
    prefetch ioref _ _ = do
      readIORef ioref >>= \case
        False -> pure ()
        True -> error "Prefetch should be called once!"
      writeIORef ioref True
      pure "new-sha"
    latestRev _ _ _ = pure "new-rev"
    ghRepo _ _ =
      pure
        GithubRepo
          { repoDescription = Just "some-descr",
            repoHomepage = Just "some-homepage",
            repoDefaultBranch = Just "master"
          }
    initialState =
      HMS.fromList
        [ ("owner", (Free, "nmattia")),
          ("repo", (Free, "niv")),
          ("homepage", (Free, "some-homepage")),
          ("description", (Free, "some-descr")),
          ("branch", (Free, "master")),
          ("url", (Free, "https://github.com/nmattia/niv/archive/some-rev.tar.gz")),
          ("rev", (Free, "some-rev")),
          ("sha256", (Free, "some-sha")),
          ("type", (Free, "tarball")),
          ("url_template", (Free, "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz"))
        ]
    expectedState =
      HMS.fromList
        [ ("owner", "nmattia"),
          ("repo", "niv"),
          ("homepage", "some-homepage"),
          ("description", "some-descr"),
          ("branch", "master"),
          ("url", "https://github.com/nmattia/niv/archive/new-rev.tar.gz"),
          ("rev", "new-rev"),
          ("sha256", "new-sha"),
          ("type", "tarball"),
          ("url_template", "https://github.com/<owner>/<repo>/archive/<rev>.tar.gz")
        ]
