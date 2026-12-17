#lang scribble/doc
@(require "common.rkt"
          (for-label net/git-checkout))

@title[#:tag "git-checkout"]{Git Repository Checkout}

@defmodule[net/git-checkout]{The @racketmodname[net/git-checkout]
library provides support for extracting a directory tree from a Git
repository that is hosted by a server that implements the @tt{git://}
protocol or its layering over HTTP(S). The
@racketmodname[net/git-checkout] library does not rely on external
binaries (such as a @exec{git} client) or Git-specific native
libraries (such as @filepath{libgit}).}

When run as a program, @racketmodname[net/git-checkout] accepts command-line
arguments to drive the checkout. Use
@;
@commandline{racket -l- net/git-checkout -h}
@;
for information on command-line arguments and flags.

@defproc[(git-checkout [hostname string?]
                       [repository string?]
                       [#:dest-dir dest-dir (or/c path-string? #f)]
                       [#:ref ref (or/c string? 'head) 'head]
                       [#:initial-search-ref initial-search-ref string? "master"]
                       [#:transport transport (or/c 'git 'http 'https) 'git]
                       [#:depth depth (or/c #f exact-positive-integer?) 1]
                       [#:status-printf status-printf (string? any/c ... . -> . void?) (lambda args
                                                                                         (apply printf args)
                                                                                         (flush-output))]
                       [#:initial-error initial-error (or #f (-> any)) #f]
                       [#:tmp-dir tmp-dir (or/c #f path-string?) #f]
                       [#:clean-tmp-dir? clean-tmp-dir? any/c (not tmp-dir)]
                       [#:verify-server? verify-server? any/c #t]
                       [#:port port (or/c #f (integer-in 1 65535)) (case transport
                                                                     [(git) 9418]
                                                                     [(http) 80]
                                                                     [(https) 443])]
                       [#:strict-links? strict-links? any/c #f]
                       [#:username username (or/c string? #f) (current-git-username)]
                       [#:password password (or/c string? #f) (current-git-password)])
         string?]{

Contacts the server at @racket[hostname] and @racket[port] (where
@racket[#f] is replaced by the default) to download the repository
whose name on the server is @racket[repository] (normally ending in
@filepath{.git}). The tree within the repository that is identified by
@racket[ref] is extracted to @racket[dest-dir], and it returns a
string containing a commit ID corresponding to @racket[ref]. The
@racket[ref] argument can be a string for a branch, tag, commit ID, or
tree ID, or it can be @racket['head] to refer to the default branch as
reported by the server.

If @racket[transport] is @racket['git], then the server is contacted
using Git's native transport. If @racket[transport] is
@racket['http] or @racket['https], then the server is contacted using
HTTP(S).  In the case of @racket['https],
the server's identity is verified unless @racket[verify-server?] is
false or the @indexed-envvar{GIT_SSL_NO_VERIFY} environment variable
is set.

If @racket[dest-dir] is @racket[#f], then the result is an ID
determined for @racket[ref] from just the server's report of the
available branches and tags, or @racket[ref] itself if it does not
match a branch or tag name and looks like an ID.

A local clone of the repository is @emph{not} preserved, but is
instead discarded after the tree is extracted to @racket[dest-dir].
If @racket[dest-dir] does not exist, it is created. If
@racket[dest-dir] does exist, its existing content is left in place
except as replaced by content from the Git repository.

If @racket[ref] identifies a branch or tag by name, through @racket['head], or
by its commit ID, then the @tt{git://} protocol allows @racket[git-checkout]
to download only the commits and objects relevant to the branch or
tag. Furthermore, the default @racket[depth] argument allows
@racket[git-checkout] to obtain only the latest commit and its
objects, instead of the entire history of the branch or commit.  If
@racket[ref] is any other commit ID or tree ID, then the entire
repository may have to be downloaded, including all branches; however,
commits in the branch or tag named by @racket[initial-search-ref] will
be checked, first.

Status information is reported via @racket[status-printf]. The same
information is always logged with the name @racket['git-checkout] at
the @racket['info] level.

If @racket[initial-error] is not @racket[#f], then it is called (to
raise an exception or otherwise escape) if initial communication with
the server fails to match the expected protocol---perhaps indicating
that the server does not provide a Git repository at the given
address. If @racket[initial-error] is @racket[#f] or returns when
called, an exception is raised.

If @racket[tmp-dir] is not @racket[#f], then it is used to store a
temporary clone of the repository, and the files are preserved unless
@racket[clean-tmp-dir?] is true. The clone does not currently match
the shape that is recognized by other tools, such as @exec{git}, and
so a preserved temporary directory is useful mainly for debugging.

If @racket[strict-links?] is true, then the checkout fails with an
error if it would produce a symbolic link that refers to an absolute path
or to a relative path that contains up-directory elements.

If @racket[ref] is an abbreviated commit ID that matches the commits
of references that refer to different commits, the checkout fails with
an error.

If both @racket[username] and @racket[password] are non-@racket[#f]
@emph{and} @racket[transport] is @racket['http] or @racket['https], then
the provided credentials are passed to the remote server using HTTP Basic
Authentication.

@history[#:added "6.1.1.1"
         #:changed "6.3" @elem{Added the @racket[initial-error] argument.}
         #:changed "6.2.900.17" @elem{Added the @racket[strict-links?] argument.}
         #:changed "6.6.0.5" @elem{Added the @racket[username] and @racket[password] arguments.}
         #:changed "6.6.0.5" @elem{Changed to raise @racket[exn:fail:git] exceptions
                                   instead of @racket[exn:fail].}
         #:changed "8.0.0.8" @elem{Added support for @racket[ref] as @racket['head]
                                   and made @racket['head] the default.}
         #:changed "8.2.0.5" @elem{Added the @racket[initial-search-ref] argument.}
         #:changed "9.4.0.10" @elem{Made an abbreviated commit ID that matches
                                    multiple commits an error.}]}

@deftogether[(@defparam[current-git-username username (or/c string? #f)]
              @defparam[current-git-password password (or/c string? #f)])]{
Parameters used by @racket[git-checkout] as the default values of the
@racket[_username] and @racket[_password] arguments to control
authentication with the remote server.

@history[#:added "6.6.0.5"]}

@defstruct[(exn:fail:git exn:fail) () #:transparent]{
Raised by @racket[git-checkout] due to errors parsing or communicating with the git protocol.

@history[#:added "6.6.0.5"]}
