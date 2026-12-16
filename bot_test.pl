:- encoding(utf8).
:- consult('bot.pl').
:- begin_tests(arena).
test(chat) :-
    once(phrase(message(M),["chat","you","кто","здесь"])),
    remember(M),heard("you",["кто","здесь"]).
test(state) :-
    split_string("state live 1 2 you 1 3 88 fox 4 2 50 ivy 7 9 0 max 2 2 25"," ","",Ts),
    phrase(message(M),Ts),remember(M),actor("you",1,3,88),score(1,2),phase("live").
test(bad_state,[fail]) :- phrase(message(_),["state","live","1"]).
setup_maze :-
    remember(map(["#####","#.#.#","#...#","#####"])),
    remember(state("live",0,0,[p("fox",1,1,50),p("you",3,1,100)])).
test(detour,[setup(setup_maze)]) :- once(plan("fox",1,1,3,1,move("вниз"))).
test(open_lane,[setup(setup_maze)]) :- once(plan("fox",3,2,3,1,shoot)).
test(blocked,[setup(setup_maze),fail]) :-
    remember(state("live",0,0,[p("fox",1,1,50),p("you",3,1,100),p("ivy",1,2,50)])),
    plan("fox",1,1,3,1,_).
test(wall_neighbors_count,[setup(setup_maze)]) :-
    wall_neighbors(1,1,3).
test(role_assignment) :-
    role("fox",flanker),
    role("ivy",sniper),
    role("max",cover_guard).
test(role_action_shoot,[setup(setup_maze)]) :-
    once(act_by_role("fox",3,2,3,1,shoot)).
test(role_detour,[setup(setup_maze)]) :-
    forall(member(Me,["fox","ivy","max"]),
           (remember(state("live",0,0,[p(Me,1,2,50),p("you",3,1,100)])),
            once(act_by_role(Me,1,2,3,1,First)),
            assertion(First == move("вправо")),
            once(act_by_role(Me,2,2,3,1,Second)),
            assertion(Second == move("вправо")))).
:- end_tests(arena).
