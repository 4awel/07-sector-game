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
:- end_tests(arena).
