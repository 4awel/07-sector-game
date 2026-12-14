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
    plan(Me,X,Y,U,V,Action),
    (Action=move(D) -> format(string(Cmd),'иди ~s',[D])
    ; format(string(Cmd),'стреляй в ~d ~d',[U,V])),
    send_line(Out,Cmd).

handle(turn,Me,Out,Delay) :-
    (once(act(Me,Out)) -> true ; true),
    sleep(Delay),send_line(Out,"покажи состояние").
handle(Msg,Me,Out,_) :-
    Msg\=turn, remember(Msg),
    (Msg=chat("you",["кто","здесь"]) ->
        format(string(Reply),'скажи ~s на связи',[Me]),send_line(Out,Reply)
    ; true).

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
