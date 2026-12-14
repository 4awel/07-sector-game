:- encoding(utf8).
:- use_module(library(socket)).
:- use_module(library(readutil)).
:- dynamic tile/2, actor/4, phase/1, heard/2, score/2.
:- initialization(main, main).

% DCG works on a list of strings split at spaces.
number_token(N) --> [S], {number_string(N, S)}.
person(p(Id,X,Y,H)) --> [Id], number_token(X), number_token(Y), number_token(H).
message(state(P,W,L,[A,B,C,D])) -->
    ["state",P], number_token(W), number_token(L),
    person(A), person(B), person(C), person(D).
message(map(Rows)) --> ["map",S], {split_string(S,"/","",Rows)}.
message(chat(Id,Words)) --> ["chat",Id], words(Words).
message(turn) --> ["turn"].
words([]) --> [].
words([X|Xs]) --> [X], words(Xs).

remember(map(Rows)) :-
    retractall(tile(_,_)),
    forall((nth0(Y,Rows,Row),string_chars(Row,Cs),nth0(X,Cs,'.')),assertz(tile(X,Y))).
remember(state(P,W,L,People)) :-
    retractall(phase(_)), assertz(phase(P)),
    retractall(score(_,_)), assertz(score(W,L)),
    retractall(actor(_,_,_,_)),
    forall(member(p(I,X,Y,H),People),assertz(actor(I,X,Y,H))).
remember(chat(I,Words)) :- retractall(heard(I,_)), assertz(heard(I,Words)).

direction("вверх",0,-1).
direction("вниз",0,1).
direction("влево",-1,0).
direction("вправо",1,0).
free(Me,X,Y) :- tile(X,Y), \+ (actor(Id,X,Y,H),H>0,Id\=Me).

role("fox", flanker).
role("ivy", sniper).
role("max", cover_guard).
role(_, flanker).

% Количество соседних клеток, не являющихся проходимым полом (стены/края карты).
wall_neighbors(X, Y, Walls) :-
    findall(1,
            (direction(_, DX, DY), NX is X + DX, NY is Y + DY, \+ tile(NX, NY)),
            Ws),
    length(Ws, Walls).

manhattan(X1, Y1, X2, Y2, D) :-
    D is abs(X1 - X2) + abs(Y1 - Y2).

% Оценка клетки (X, Y) по роли бота и положению игрока (U, V): чем меньше значение, тем лучше.
cell_penalty(Role, Me, X, Y, U, V, Penalty) :-
    manhattan(X, Y, U, V, Dist),
    wall_neighbors(X, Y, Walls),
    ( lane(Me, U, V, X, Y) -> Exposed = 1 ; Exposed = 0 ),
    ( Role == flanker ->
        Penalty is Dist * 2 + Exposed * 12 - Walls
    ; Role == sniper ->
        Penalty is abs(Dist - 7) * 2 + Exposed * 4 - Walls
    ; Role == cover_guard ->
        Penalty is Exposed * 14 - Walls * 4 + (Dist // 3)
    ).

% Выбор лучшего соседнего шага с учётом роли и наличия пути до игрока.
best_step(Me, X, Y, U, V, MoveDir) :-
    role(Me, Role),
    findall(Score-D,
            ( direction(D, DX, DY),
              NX is X + DX, NY is Y + DY,
              free(Me, NX, NY),
              once(plan(Me, NX, NY, U, V, _)),
              cell_penalty(Role, Me, NX, NY, U, V, Score)
            ),
            Candidates),
    Candidates \= [],
    sort(Candidates, [_-MoveDir|_]).

act_by_role(Me, X, Y, U, V, Action) :-
    ( lane(Me, X, Y, U, V) ->
        Action = shoot
    ; once(best_step(Me, X, Y, U, V, D)) ->
        Action = move(D)
    ; once(plan(Me, X, Y, U, V, Action))
    ).

% A valid firing cell has a clear horizontal or vertical lane.
lane(Me,X,Y,U,V) :-
    (X=:=U ; Y=:=V), (X=\=U ; Y=\=V),
    DX is sign(U-X), DY is sign(V-Y),
    A is X+DX, B is Y+DY,
    (A=:=U,B=:=V -> true ; free(Me,A,B),lane(Me,A,B,U,V)).

% Unit-cost BFS. Each node carries the first command on its shortest path.
plan(Me,X,Y,U,V,Action) :-
    bfs([node(X,Y,shoot)],[X-Y],Me,U,V,Action).
bfs([node(X,Y,First)|Rest],Seen,Me,U,V,Action) :-
    ( lane(Me,X,Y,U,V) -> Action=First
    ; findall(node(A,B,F),
          (direction(D,DX,DY), A is X+DX,B is Y+DY,free(Me,A,B),
           \+ memberchk(A-B,Seen),(First==shoot -> F=move(D) ; F=First)),New),
      findall(A-B,member(node(A,B,_),New),Keys),
      append(Keys,Seen,Visited),append(Rest,New,Queue),
      bfs(Queue,Visited,Me,U,V,Action)
    ).

send_line(Out,Text) :- format(Out,'~s~n',[Text]),flush_output(Out).
act(Me,Out) :-
    phase("live"),actor(Me,X,Y,H),H>0,actor("you",U,V,HP),HP>0,
    act_by_role(Me,X,Y,U,V,Action),
    (Action=move(D) -> format(string(Cmd),'иди ~s',[D])
    ; format(string(Cmd),'стреляй в ~d ~d',[U,V])),
    send_line(Out,Cmd).

handle(turn,Me,Out,Delay) :-
    (once(act(Me,Out)) -> true ; true),
    sleep(Delay),send_line(Out,"покажи состояние").
handle(Msg,Me,Out,_) :-
    Msg\=turn, remember(Msg),
    ( Msg = chat("you", ["кто", "здесь"]) ->
        role(Me, Role),
        format(string(Reply), 'скажи ~s (~w) на связи', [Me, Role]),
        send_line(Out, Reply)
    ; Msg = chat("you", ["в", "атаку"]) ->
        format(string(Reply), 'скажи ~s понял, иду в атаку', [Me]),
        send_line(Out, Reply)
    ; true
    ).

listen_loop(In,Out,Me,Delay) :-
    read_line_to_string(In,S),
    (S==end_of_file -> true
    ; split_string(S," ","",Tokens),
      (phrase(message(Msg),Tokens) -> once(handle(Msg,Me,Out,Delay)) ; true),
      listen_loop(In,Out,Me,Delay)).

main([Name,PortAtom]) :-
    atom_string(Name,Me),atom_number(PortAtom,Port),
    memberchk(Name-Delay,[fox-0.37,ivy-0.43,max-0.49]),
    tcp_socket(S),tcp_connect(S,'127.0.0.1':Port),tcp_open_socket(S,In,Out),
    set_stream(In,encoding(utf8)),set_stream(Out,encoding(utf8)),
    format(Out,'я ~s~n',[Me]),send_line(Out,"покажи состояние"),
    listen_loop(In,Out,Me,Delay).
```[cite: 1]

---

### `bot_test.pl`

```prolog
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
    wall_neighbors(1,1,2).
test(role_assignment) :-
    role("fox",flanker),
    role("ivy",sniper),
    role("max",cover_guard).
test(role_action_shoot,[setup(setup_maze)]) :-
    once(act_by_role("fox",3,2,3,1,shoot)).
:- end_tests(arena).
```[cite: 2]