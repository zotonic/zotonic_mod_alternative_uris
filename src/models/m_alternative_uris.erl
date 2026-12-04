%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2015-2022 Marc Worrell
%% @doc Model for alternative uri handling
%% @enddoc

%% Copyright 2015-2022 Marc Worrell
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

-module(m_alternative_uris).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "backend_developer", "model", "routing_and_redirects", "url"
    ]
}).
-moduledoc("
Store and look up resource aliases for `mod_alternative_uris`. This model exposes
direct Erlang functions only: it has no template, HTTP or MQTT model callbacks.
Its functions do not perform ACL checks and are intended for trusted server code.

## Lookups

```erlang
m_alternative_uris:get_dispatch(<<\"/old-page\">>, Context).
% {RscId, IsPermanent} or undefined

m_alternative_uris:list_dispatch_host(
    <<\"old.example.com\">>, <<\"/old-page\">>, Context).
% [{Path, RscId, IsPermanent}, ...]
```

`get_dispatch/2` looks up a path-only alias. `list_dispatch_host/3` returns all
rows for the lowercased hostname with either the requested path or an empty path;
it returns `[]` when none match. Results are not ordered. The dispatch observer
chooses the most specific match. Both lookups remove one leading slash and
truncate the requested path to 190 characters.

## Updating aliases

`insert(RscId, AltUris, Context)` synchronizes the resource's lookup rows with
newline-separated binary text. It HTML-unescapes and parses the input, removes
obsolete aliases and inserts new ones in a database transaction. An unchanged
set returns `ok`; otherwise the function returns the transaction result. New rows
default to `is_permanent = false`, while retained rows keep their existing value.
An empty or undefined value removes all aliases for the resource.

Normally, update the resource's `alternative_uris` property through `m_rsc:update/3`
and let the module's pivot observer call `insert/3`. Calling `insert/3` directly
does not update the resource property and does not check edit permission.

`alt_uris/1`, exported for testing, parses binary text into a sorted, deduplicated
list of `{Host, Path}` binary pairs. For example:

```erlang
m_alternative_uris:alt_uris(<<\"/old-page\">>).
% [{<<>>, <<\"old-page\">>}]
```

Input forms map to stored host/path pairs as follows:

| Input line | Host | Path |
| --- | --- | --- |
| `/old-page` | empty | `old-page` |
| `//old.example.com/old-page` | `old.example.com` | `old-page` |
| `https://old.example.com/old-page` | `old.example.com` | `old-page` |
| `//old.example.com/` | `old.example.com` | empty |

The `//` prefix introduces a hostname without a scheme. An empty host denotes
a path-only alias; an empty path with a host denotes a fallback for every path
on that host. A bare hostname without `//`, `http://` or `https://` is treated
as a path. Multiple forms can be combined as newline-separated input.

It trims lines, ignores empty entries, lowercases URL hostnames and truncates
paths to 190 characters. HTTP, HTTPS and protocol-relative URLs are parsed with
`uri_string:parse/1`; their scheme, query and fragment are ignored. Other entries
are treated as paths. A URL parse result without host and path fields is logged
and retained as a path-only entry. This helper does not HTML-unescape its input.

`install/1` creates the lookup table and indexes if absent and returns `ok`.
The module invokes it during schema management. Lookup rows reference resources
with cascading deletion.
").
-author("Marc Worrell <marc@worrell.nl>").

-export([
    list_dispatch_host/3,
    get_dispatch/2,
    insert/3,
    install/1
    ]).

% For testing
-export([
    alt_uris/1
    ]).

-define(PATHLEN, 190).

-include_lib("zotonic_core/include/zotonic.hrl").

%% @doc Lookup the rsc id for the given host and path
list_dispatch_host(Host, Path, Context) ->
    z_db:q("select path, rsc_id, is_permanent
            from alternative_uris
            where host = lower($1)
              and (path = $2 or path = '')",
           [Host, z_string:truncatechars(remove_slash(Path), ?PATHLEN, <<>>) ],
           Context).

get_dispatch(Path, Context) ->
    z_db:q_row("select rsc_id, is_permanent
                from alternative_uris
                where host = ''
                  and path = $1",
               [ z_string:truncatechars(remove_slash(Path), ?PATHLEN, <<>>) ],
               Context).

insert(RscId, AltUris, Context) ->
    Current = z_db:q("
                    select host,path
                    from alternative_uris
                    where rsc_id = $1",
                    [RscId],
                    Context),
    HPs = alt_uris(z_html:unescape(AltUris)),
    New = HPs -- Current,
    Del = Current -- HPs,
    case {New,Del} of
        {[], []} ->
            ok;
        _ ->
            z_db:transaction(
                    fun(Ctx) ->
                        lists:foreach(
                                fun({H,P}) ->
                                    z_db:q("
                                        delete from alternative_uris
                                        where rsc_id = $1
                                          and host = $2
                                          and path = $3",
                                        [RscId, H, P],
                                        Ctx)
                                end,
                                Del),
                        lists:foreach(
                                fun({H,P}) ->
                                    z_db:q("
                                        insert into alternative_uris
                                            (rsc_id, host, path, is_permanent)
                                        values
                                            ($1, $2, $3, true)",
                                        [RscId, H, P],
                                        Ctx)
                                end,
                                New)
                    end,
                    Context)
    end.

alt_uris(undefined) ->
    [];
alt_uris(<<>>) ->
    [];
alt_uris(Text) ->
    Lines = binary:split(z_string:trim(Text), <<10>>, [global, trim_all]),
    HPs = [ host_path( z_string:trim(Line) ) || Line <- Lines ],
    HPs1 = [ HP || HP <- HPs, HP =/= {<<>>,<<>>} ],
    HPs2 = [ {H, z_string:truncatechars(P, ?PATHLEN, <<>>)} || {H, P} <- HPs1 ],
    lists:usort(HPs2).

host_path(<<>>) ->
    {<<>>,<<>>};
host_path(<<$:, Rest/binary>>) ->
    host_path(Rest);
host_path(<<$/, $/, _/binary>> = HostPath) ->
    host_path_1(HostPath);
host_path(<<"http:", _/binary>> = HostPath) ->
    host_path_1(HostPath);
host_path(<<"https:", _/binary>> = HostPath) ->
    host_path_1(HostPath);
host_path(Path) ->
    {<<>>, remove_slash(Path)}.

host_path_1(HostPath) ->
    case uri_string:parse(HostPath) of
        #{ host := Host, path := Path } ->
            {z_string:to_lower(Host), remove_slash(Path)};
        _ ->
            ?LOG_WARNING(#{
                text => <<"Illegal host/path for alternative uri">>,
                result => error,
                reason => uri,
                uri => HostPath
            }),
            {<<>>, HostPath}
    end.

remove_slash(<<$/,Path/binary>>) -> Path;
remove_slash(Path) when is_binary(Path) -> Path.

install(Context) ->
    case z_db:table_exists(alternative_uris, Context) of
        false ->
            [] = z_db:q("
                    create table alternative_uris (
                        id bigserial not null,
                        rsc_id integer not null,
                        host character varying(80) not null,
                        path character varying(200) not null,
                        is_permanent bool not null default true,
                        created timestamp with time zone not null default current_timestamp,

                        primary key (id),
                        foreign key (rsc_id) references rsc(id)
                        on update cascade on delete cascade
                    )
                ", Context),
            [] = z_db:q("
                    create index fki_alternative_uris_rsc_id on alternative_uris (rsc_id)
                ", Context),
            [] = z_db:q("
                    create index alternative_uris_host_path_key on alternative_uris (host,path)
                ", Context),
            ok;
        true ->
            ok
    end.
