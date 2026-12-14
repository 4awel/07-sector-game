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
role_label(flanker, "фланг").
role_label(sniper, "снайпер").
role_label(cover_guard, "защита").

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

% Сначала минимизируем оставшийся путь. Роль выбирает между равными путями.
best_step(Me, X, Y, U, V, MoveDir) :-
    role(Me, Role),
    findall(key(Steps,Score)-D,
            ( direction(D, DX, DY),
              NX is X + DX, NY is Y + DY,
              free(Me, NX, NY),
              once(route(Me, NX, NY, U, V, _, Steps)),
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
    route(Me,X,Y,U,V,Action,_).
route(Me,X,Y,U,V,Action,Steps) :-
    bfs([node(X,Y,shoot,0)],[X-Y],Me,U,V,Action,Steps).
bfs([node(X,Y,First,N)|Rest],Seen,Me,U,V,Action,Steps) :-
    ( lane(Me,X,Y,U,V) -> Action=First, Steps=N
    ; Next is N+1,
      findall(node(A,B,F,Next),
          (direction(D,DX,DY), A is X+DX,B is Y+DY,free(Me,A,B),
           \+ memberchk(A-B,Seen),(First==shoot -> F=move(D) ; F=First)),New),
      findall(A-B,member(node(A,B,_,_),New),Keys),
      append(Keys,Seen,Visited),append(Rest,New,Queue),
      bfs(Queue,Visited,Me,U,V,Action,Steps)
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
        role_label(Role, Label),
        format(string(Reply), 'скажи ~s на связи', [Label]),
        send_line(Out, Reply)
    ; Msg = chat("you", ["в", "атаку"]) ->
        send_line(Out, "скажи иду в атаку")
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