-module(comms_news_seed).

-compile([{encoding, utf8}]).

-include("comms_srv_defs.hrl").

-export([run/0, verify/0, imperial_news/0]).

run() ->
    application:ensure_all_started(comms_srv),
    lists:foreach(
        fun({Title, Content}) ->
            ensure_printable_ascii(Title),
            ensure_printable_ascii(Content),
            case comms_srv:add_news(Title, Content) of
                {atomic, {ok, Id}} ->
                    io:format("added news ~p: ~s~n", [Id, Title]);
                Other ->
                    io:format("failed to add ~s: ~p~n", [Title, Other])
            end
        end,
        imperial_news()).

verify() ->
    application:ensure_all_started(comms_srv),
    case comms_srv:get_recent_news() of
        {atomic, News} ->
            io:format("recent news count: ~p~n", [length(News)]),
            lists:foreach(
                fun(#news{title = Title}) ->
                    io:format("  - ~s~n", [Title])
                end,
                News);
        Other ->
            io:format("get_recent_news failed: ~p~n", [Other])
    end.

imperial_news() ->
    [
        {<<"Imperial Navy Secures Endor Shipping Lanes">>,
         <<"Loyal citizens rejoice. Fast-attack squadrons of the Imperial Navy "
           "intercepted a cowardly rebel smuggling operation near the Sanctuary "
           "Moon. Though pirate vessels attempted to flee into civilian traffic, "
           "our disciplined TIE pilots eliminated twelve hostile contacts with "
           "zero Imperial casualties. The Rebellion's so-called 'navy' remains a "
           "collection of scavenged haulers, no match for the glory of the Empire.">>},

        {<<"Temporary Repositioning Following Outer Rim Skirmish">>,
         <<"The Imperial Navy has executed a planned strategic repositioning "
           "following a brief engagement in the Yavin sector. Rebel insurgents, "
           "employing unlawful hit-and-run tactics against a forward screening "
           "force, achieved only superficial damage before dispersing in disorder. "
           "High Command confirms all capital assets remain combat-ready. This minor "
           "adjustment demonstrates Imperial flexibility, not weakness. The "
           "Rebellion's propaganda mill will misrepresent this routine maneuver - do "
           "not be deceived.">>},

        {<<"Rebel Forces Abandon Hoth Outpost in Disgrace">>,
         <<"Imperial walkers and Navy orbital support compelled terrorist elements "
           "to abandon their illegally occupied base on Hoth. Rather than face "
           "honorable combat, rebel commanders ordered a chaotic evacuation, "
           "abandoning weapons, ships, and wounded comrades. Navy gunners destroyed "
           "multiple fleeing transports deemed hostile. The so-called Alliance's "
           "'greatest victory' is revealed once more as a retreat dressed in false "
           "heroism.">>},

        {<<"Order Prevails Across the Core Worlds">>,
         <<"Holonet Bulletin - The Emperor's peace extends from Coruscant to the "
           "farthest trade route. Recent isolated pirate activity has been contained "
           "by Star Destroyer task forces. Rumors spread by dissident agents regarding "
           "'Imperial setbacks' are treasonous fiction. The Navy stands eternal watch. "
           "Every loyal world sleeps safely beneath the Empire's shield.">>},

        {<<"Scarif Facility: Intrusion Contained, Infrastructure Intact">>,
         <<"A limited security incident at the Scarif data repository has been fully "
           "resolved. Rebel saboteurs exploited a temporary lapse in perimeter "
           "screening - since corrected - to access non-critical archives. Imperial Navy "
           "rapid-response vessels destroyed the intruders' extraction craft. Primary "
           "fleet deployments and shipyard schedules proceed unchanged. The "
           "Rebellion's theatrical 'victory' amounts to stolen scraps of no strategic "
           "value.">>},

        {<<"Terrorist Cell Dismantled Near Alderaan Sector">>,
         <<"Imperial Intelligence, supported by Navy patrol frigates, has eliminated "
           "a rebel assassination cell operating near the Alderaan memorial corridor. "
           "These extremists, heirs to the traitorous world's separatist doctrine, "
           "intended strikes against loyal Imperial personnel. Their capture validates "
           "the necessity of firm governance. Peace requires vigilance; the Empire "
           "provides both.">>},

        {<<"Fondor Yards Launch Three New Star Destroyers">>,
         <<"A triumph of Imperial industry: three Venator-class replacements formally "
           "joined Battle Group Onyx at Fondor. Rebel raids against construction "
           "tenders were anticipated and repelled with overwhelming force. Navy "
           "engineers confirm accelerated production timelines. For every pirate "
           "fighter the insurgents field, the Empire commissions a warship. The "
           "mathematical certainty of our victory troubles only our enemies.">>},

        {<<"Jedha Compliance Action Declared Success">>,
         <<"The Imperial Navy confirms successful conclusion of a targeted compliance "
           "operation above Jedha. Extremist elements hoarding unauthorized kyber "
           "reserves were neutralized with minimal collateral scheduling adjustments. "
           "Rebel sympathizers sensationalize necessary discipline as 'destruction.' "
           "Citizens are reminded: the Empire harvests resources to protect all "
           "worlds, not merely the ungrateful few who resist progress.">>},

        {<<"Assassination Plot Against Naval Officers Thwarted">>,
         <<"A cowardly rebel plot to murder Imperial Navy officers during a ceremonial "
           "transfer at Kuat was disrupted hours before execution. Deep-cover agents, "
           "aided by orbital sensor sweeps, identified concealed explosives aboard a "
           "refugee shuttle - another example of insurgent willingness to hide among "
           "innocents. The mastermind was killed resisting arrest. Justice is the "
           "Empire's promise to the loyal.">>},

        {<<"Navy Command Reaffirms Final Victory Over Insurgency">>,
         <<"Grand Admiral Thrawn's strategic assessments, endorsed by Imperial High "
           "Command, project total pacification of rebel-held sectors within "
           "projected operational windows. Recent engagements - whether decisive Imperial "
           "victories or temporary rebel harassment - share one outcome: depletion of "
           "enemy material and morale. The Rebellion is a dying criminal enterprise. "
           "The Holonet brings you truth. The Navy brings you peace.">>}
    ].

ensure_printable_ascii(Bin) when is_binary(Bin) ->
    case [B || <<B:8>> <= Bin, B < $  orelse B > $~] of
        [] ->
            ok;
        Bad ->
            error({non_printable_ascii, Bad})
    end.