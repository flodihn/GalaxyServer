-module(faction_srv).
-behaviour(gen_server).

-include("faction_defs.hrl").

-define(SERVER, ?MODULE).

%% ------------------------------------------------------------------
%% API Function Exports
%% ------------------------------------------------------------------

-export([start_link/1]).

%% ------------------------------------------------------------------
%% gen_server Function Exports
%% ------------------------------------------------------------------

-export([init/1, handle_call/3, handle_cast/2, handle_info/2,
         terminate/2, code_change/3]).

-export([
    create_faction/3,
    get_factions/0,
    get_faction/1,
    remove_faction/1,
    add_claim/2,
    add_npc_group/3,
    add_player_group/6,
    add_strategy/2,
    remove_strategy/2,
    simulate_strategies/0
    ]).

-record(state, {implmod, implstate}).

%% ------------------------------------------------------------------
%% gen_server API Function Definitions
%% ------------------------------------------------------------------

start_link(ImplMod) ->
    gen_server:start_link({local, ?SERVER}, ?MODULE, [ImplMod], []).

%% ------------------------------------------------------------------
%% Faction Server API Function Definitions
%% ------------------------------------------------------------------
create_faction(Name, DisplayName, StrategyModules) ->
    gen_server:call(?SERVER, {create_faction, Name, DisplayName,
		StrategyModules}).

get_factions() ->
    gen_server:call(?SERVER, get_factions).

get_faction(FactionName) ->
    gen_server:call(?SERVER, {get_faction, FactionName}).

remove_faction(FactionName) ->
    gen_server:call(?SERVER, {remove_faction, FactionName}).

add_claim(FactionName, Claim) ->
    gen_server:call(?SERVER, {add_claim, FactionName, Claim}).

add_npc_group(Name, Faction, StrategyModules) ->
    gen_server:call(?SERVER, {add_npc_group, Name, Faction,
        StrategyModules}).

add_player_group(Name, Faction, Founder, Admins, Members, Modules) ->
    gen_server:call(?SERVER, {add_player_group, Name, Faction,
        Founder, Admins, Members, Modules}).

add_strategy(StrategyModule, FactionName) ->
    gen_server:call(?SERVER, {add_strategy, StrategyModule, FactionName}).

remove_strategy(StrategyModule, FactionName) ->
    gen_server:call(?SERVER, {remove_strategy, StrategyModule, FactionName}).

simulate_strategies() ->
    gen_server:call(?SERVER, simulate_strategies).
%% ------------------------------------------------------------------
%% gen_server Function Definitions
%% ------------------------------------------------------------------

init([ImplMod]) ->
    State = ImplMod:init(),
    {ok, #state{implmod=ImplMod, implstate=State}}.

handle_call({create_faction, Name, DisplayName, StrategyModules}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	Faction = #faction{
                 name = Name,
		         display_name = DisplayName,
                 claims = [],
                 strategy_modules = StrategyModules},
	case ImplMod:create_faction(Faction, ImplState) of
		{ok, faction_created} ->
    		{reply, {ok, faction_created}, State};
		{error, Reason} ->
    		{reply, {error, Reason}, State}
	end;

handle_call(get_factions, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:get_factions(ImplState) of
		{ok, FactionList} ->
    		{reply, {ok, FactionList}, State};
		{error, Reason} ->
            error_logger:error_report({?MODULE, {error, Reason}}),
    		{reply, {error, Reason}, State}
	end;

handle_call({get_faction, FactionName}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:get_faction(FactionName, ImplState) of
		{ok, Faction} ->
    		{reply, {ok, Faction}, State};
		{error, faction_not_found} ->
    		{reply, {error, faction_not_found}, State};
		{error, Reason} ->
            error_logger:error_report({?MODULE, {error, Reason}}),
    		{reply, {error, Reason}, State}
	end;

handle_call({remove_faction, FactionName}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:remove_faction(FactionName, ImplState) of
		{ok, faction_removed} ->
    		{reply, {ok, faction_removed}, State};
		{error, Reason} ->
    		{reply, {error, Reason}, State}
	end;

handle_call({add_claim, FactionName, Claim}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:get_faction(FactionName, ImplState) of
		{ok, #faction{claims=Claims} = Faction} ->
			case lists:member(Claim, Claims) of 
				true ->
    				{reply, {ok, already_claimed}, State};
				false ->
					UpdatedClaims = lists:merge([Claim], Claims),
					case ImplMod:update_faction(Faction#faction{
							claims=UpdatedClaims}, ImplState) of
						{ok, faction_updated} ->
    						{reply, {ok, claimed}, State};
						{error, InnerReason} ->
    						{reply, {error, InnerReason}, State}
					end
			end;
		{error, faction_not_found} ->
    		{reply, {error, faction_not_found}, State};
		{error, Reason} ->
    		{reply, {error, Reason}, State}
	end;

handle_call({add_strategy, StrategyModule, FactionName}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:get_faction(FactionName, ImplState) of
		{ok, #faction{strategy_modules=StrategyModules} = Faction} ->
			case lists:member(StrategyModule, StrategyModules) of 
				true ->
    				{reply, {ok, strategy_module_already_added}, State};
				false ->
					UpdatedModules= lists:merge([StrategyModule],
                        StrategyModules),
					case ImplMod:update_faction(Faction#faction{
							strategy_modules=UpdatedModules}, ImplState) of
						{ok, faction_updated} ->
    						{reply, {ok, strategy_module_added}, State};
						{error, InnerReason} ->
    						{reply, {error, InnerReason}, State}
					end
			end;
		{error, faction_not_found} ->
    		{reply, {error, faction_not_found}, State};
		{error, Reason} ->
    		{reply, {error, Reason}, State}
	end;

handle_call({remove_strategy, StrategyModule, FactionName}, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
	case ImplMod:get_faction(FactionName, ImplState) of
		{ok, #faction{strategy_modules=StrategyModules} = Faction} ->
			case lists:member(StrategyModule, StrategyModules) of 
				false ->
    				{reply, {ok, strategy_module_already_removed}, State};
				true ->
					UpdatedModules= lists:delete(StrategyModule,
                        StrategyModules),
					case ImplMod:update_faction(Faction#faction{
							strategy_modules=UpdatedModules}, ImplState) of
						{ok, faction_updated} ->
    						{reply, {ok, strategy_module_removed}, State};
						{error, InnerReason} ->
    						{reply, {error, InnerReason}, State}
					end
			end;
		{error, faction_not_found} ->
    		{reply, {error, faction_not_found}, State};
		{error, Reason} ->
    		{reply, {error, Reason}, State}
	end;

handle_call(simulate_strategies, _From,
		#state{implmod=ImplMod, implstate=ImplState} = State) ->
    case ImplMod:has_factions(ImplState) of
        true ->
            {ok, FactionList} = ImplMod:get_factions(ImplState),
            [faction_strategy_sup:start_strategy(Faction) ||
                Faction <- FactionList],
		    {reply, {ok, strategy_simulations_started}, State};
        false ->
		    {reply, {ok, strategy_simulations_started}, State}
	end;

handle_call(Request, _From, State) ->
    error_logger:info_report({unknown_request, Request}),
    {reply, {error, unknown_request}, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
	ok.

code_change(_OldVsn, State, _Extra) ->
    {ok, State}.