%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2015-2026 Marc Worrell
%% @doc Support alternative uris and hostnames for a resource
%% @enddoc

%% Copyright 2015-2026 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%% 
%%     http://www.apache.org/licenses/LICENSE-2.0
%% 
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(mod_alternative_uris).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "content_editor", "backend_developer", "module",
        "routing_and_redirects", "url"
    ]
}).
-moduledoc("
Redirect alternative paths and hostnames to a resource's current page URL. Use
this module to keep old links working when content moves or has several addresses.
Alternative URIs are fallback matches: configured site hostnames and normal
dispatch rules take precedence.

## Usage

Enable `mod_alternative_uris` for the site. In the resource editor's **Advanced**
panel, enter one address per line in **Alternative uris**, for example:

```text
/old-page
//old.example.com/old-page
//old.example.com/
```

These entries define three kinds of alias:

- `/old-page` defines a path on the current site, without restricting it to an
  alternative hostname.
- `//old.example.com/old-page` defines both a hostname and an exact path. It
  matches `/old-page` on `old.example.com`.
- `//old.example.com/` defines a hostname-wide fallback. The trailing `/` becomes
  an empty stored path, so any path on that hostname can redirect to this resource.
  The requested path is not appended to the destination URL.

The leading `//` introduces a hostname without specifying `http:` or `https:`;
this is called a protocol-relative URL. You can also write
`https://old.example.com/old-page` or `http://old.example.com/old-page`: all three
forms define the same hostname/path alias because the scheme is ignored.
Use `//` or a full HTTP(S) URL when specifying a hostname. A bare
`old.example.com` is interpreted as a path, not as a hostname.

You can mix these forms in the same field, one per line. Each entry redirects to
the resource being edited. Alternative hostnames must already resolve to the
Zotonic server; adding an alias does not configure DNS or HTTPS certificates.

Save the resource. The `alternative_uris` property is indexed during resource
pivoting, so changes can take a few minutes to affect requests. The admin field
is disabled when the resource is not editable. There are no module configuration
settings; aliases are configured per resource.

## Matching and redirects

A path-only entry matches an otherwise unmatched path on the site. A URL entry
matches an otherwise unmatched hostname and its exact path; an empty path for
that hostname is a fallback for any path. An exact host/path match is preferred
over the hostname-only fallback. Hostnames are lowercased, one leading slash is
removed from paths, and paths are truncated to 190 characters. For URL entries,
the scheme, query string and fragment do not participate in matching.

Redirects target the resource's `page_url`. New aliases default to temporary
redirects (`is_permanent = false`); the admin field does not offer a permanence
setting. Requests that do not match an alias are left to normal dispatch handling.

The module maintains an `alternative_uris` lookup table through
`m_alternative_uris`. When resources are merged, it combines their alias fields
if both fields are defined. Deleting a resource also deletes its lookup rows.

The model's direct Erlang functions do not enforce ACLs; resource changes should
use the normal resource editing APIs and their permission checks.
").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Alternate Page Uris").
-mod_description("Define alternative uris for a resource.").
-mod_prio(300).
-mod_schema(1).

-export([
    observe_pivot_update/3,
    observe_dispatch_host/2,
    observe_dispatch/2,
    observe_rsc_merge/2,
    manage_schema/2
]).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Update the lookup table for alternative uris. The props only hold the
%% changed properties, so the table is only updated when the alternative uris
%% are part of the update. Other updates keep the existing aliases.
observe_pivot_update(#pivot_update{ id = Id }, Props, Context) ->
    case maps:find(<<"alternative_uris">>, Props) of
        {ok, AltUris} ->
            m_alternative_uris:insert(Id, AltUris, Context);
        error ->
            ok
    end,
    Props.

%% @doc Called when the host didn't match any site config
observe_dispatch_host(#dispatch_host{ host = Host, path = Path }, Context) ->
    case m_alternative_uris:list_dispatch_host(Host, Path, Context) of
        [ {BestPath, _, _} = Best | Rest ] ->
            {ok, {RscId, IsPerm}} = select_best(Rest, size(BestPath), Best),
            Redirect = #dispatch_redirect{
                location = m_rsc:p(RscId, <<"page_url">>, Context),
                is_permanent = IsPerm
            },
            {ok, Redirect};
        [] ->
            undefined
    end.

%% @doc Called when the path didn't match any dispatch rule
observe_dispatch(#dispatch{ path = Path }, Context) ->
    case m_alternative_uris:get_dispatch(Path, Context) of
        {RscId, IsPermanent} ->
            Redirect = #dispatch_redirect{
                location = m_rsc:p(RscId, <<"page_url">>, Context),
                is_permanent = IsPermanent
            },
            {ok, Redirect};
        undefined ->
            undefined
    end.

%% @doc Merge the alternative uri fields when merging resources
observe_rsc_merge(#rsc_merge{ winner_id = WinnerId, loser_id = LoserId }, Context) ->
    W = m_rsc:p(WinnerId, <<"alternative_uris">>, Context),
    L = m_rsc:p(LoserId, <<"alternative_uris">>, Context),
    case {W, L} of
        {undefined, _} -> ok;
        {_, undefined} -> ok;
        _ ->
            case z_string:trim(<<W/binary, $\n, L/binary>>) of
                <<>> -> ok;
                W -> ok;
                W1 ->
                    Update = #{
                        <<"alternative_uris">> => W1
                    },
                    {ok, _} = m_rsc:update(WinnerId, Update, [ no_touch ], Context),
                    ok
            end
    end.

manage_schema(_, Context) ->
    m_alternative_uris:install(Context).

select_best([], _BestSize, {_Path, RscId, IsPerm}) ->
    {ok, {RscId, IsPerm}};
select_best([ {Path, _, _} = New | Rest ], BestSize, Best) ->
    PathSize = size(Path),
    case PathSize > BestSize of
        true -> select_best(Rest, PathSize, New);
        false -> select_best(Rest, BestSize, Best)
    end.
