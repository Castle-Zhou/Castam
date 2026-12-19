(in-package #:castam-tests)

(defun concurrency-code (source)
  (let ((result (castam:check-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun concurrency-run (source)
  (castam:run-source source))

(defparameter *concurrency-actor-sum-source*
  "C = choice { Count(Int) }

discardC: (c: linear C, io: affine IO) -> affine IO = (c, io) =>
  let @Count(n) = c in io

sendMsg: (a: Actor(C), m: C, io: affine IO) -> affine IO = (a, m, io) =>
  let r = actorSend<C>(a, m, io) in
  let @{ res = result, io2 = io } = r in
  res |> (
    (@Sent) => io2
    <| (@Closed(m1)) => discardC(m1, io2)
  )

initial: C = Count(0)

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ io1 = io, a = actor, j = join } = spawn<C, C>(io0, initial, (sum, msg, io) =>
    let @Count(x) = sum in
    let @Count(y) = msg in
    { state = Count(x + y), io = io }) in
  let io2 = sendMsg(a, Count(1), io1) in
  let io3 = sendMsg(a, Count(2), io2) in
  let io4 = sendMsg(a, Count(3), io3) in
  let io5 = actorStop<C>(a, io4) in
  let io6 = sendMsg(a, Count(9), io5) in
  let @{ st = state, io7 = io } = actorJoin<C>(j, io6) in
  let @Count(code) = st in
  os.exitFailure(code, io7)(w1)")

(test concurrency-actor-sum-stop-and-join
  (let ((result (concurrency-run *concurrency-actor-sum-source*)))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 6 (castam::rt-handle-exit-code result)))))

(test concurrency-channel-send-recv
  (let ((result
          (concurrency-run
           "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(2, io0) in
  let sr = channelSend<Int>(io1, tx, 41) in
  let @{ res = result, io2 = io } = sr in
  let @Sent(tx1) = res else os.exitWithCode(0, io2)(w1) in
  let rr = channelRecv<Int>(io2, rx) in
  let @{ res2 = result, io3 = io } = rr in
  let @Msg(v, rx1) = res2 else os.exitWithCode(0, io3)(w1) in
  os.exitFailure(v, io3)(w1)")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 41 (castam::rt-handle-exit-code result)))))

(test concurrency-concurrency-static-checks
  (is (eq :multiplicity-conflict
          (concurrency-code
           "C = choice { Count(Int) }
discardC: (c: linear C, io: affine IO) -> affine IO = (c, io) =>
  let @Count(n) = c in io
consumeSend: (res: linear (choice { Sent, Closed(linear C) }), io: affine IO) -> affine IO
consumeSend = (res, io) =>
  res |> ( (@Sent) => io <| (@Closed(m)) => discardC(m, io) )
bad: (a: Actor(C), x: linear C, io: affine IO) -> affine IO = (a, x, io) =>
  let r = actorSend<C>(a, x, io) in
  let @{ res = result, io1 = io } = r in
  let io2 = consumeSend(res, io1) in
  let r2 = actorSend<C>(a, x, io2) in
  let @{ res2 = result, io3 = io } = r2 in
  consumeSend(res2, io3)")))
  (is (eq :multiplicity-conflict
          (concurrency-code
           "bad: (io: affine IO) -> affine IO = io =>
  let io1 = os.print(\"a\")(io) in
  os.print(\"b\")(io)")))
  (is (eq :multiplicity-conflict
          (concurrency-code
           "C = choice { Count(Int) }
bad: (j: linear Join(C), io: affine IO) -> affine IO = (j, io) =>
  let r = actorJoin<C>(j, io) in
  let @{ s1 = state, io1 = io } = r in
  let @Count(n1) = s1 in
  let r2 = actorJoin<C>(j, io1) in
  let @{ s2 = state, io2 = io } = r2 in
  let @Count(n2) = s2 in
  io2")))
  (is (eq :no-instance
          (concurrency-code
           "Lin = { x: linear Int }
bad: (io: affine IO) -> affine IO = io =>
  let r = channel<Lin>(1, io) in r.io")))
  (is (eq :ok
          (concurrency-code
           "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
ok: (a: Actor(Int)) -> Actor(Int) = a => useU(a)")))
  (dolist (source
           '("useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
bad: (x: affine IO) -> affine IO = x => useU(x)"
             "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
bad: (x: affine Sender(Int)) -> affine Sender(Int) = x => useU(x)"
             "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
bad: (x: affine Receiver(Int)) -> affine Receiver(Int) = x => useU(x)"
             "useU: <A: Type | Unrestricted(A)>(A) -> A = <A>(x) => x
bad: (x: linear Join(Int)) -> linear Join(Int) = x => useU(x)"))
    (is (eq :no-instance (concurrency-code source)))))

(test concurrency-concurrency-oracles-are-not-total
  (let* ((checked (castam:check-source "x: Int = 1"))
         (definitions
           (castam::checked-program-runtime-definitions checked)))
    (dolist (id '("std:spawn" "std:actorSend" "std:actorStop"
                  "std:actorJoin" "std:channel" "std:channelSend"
                  "std:channelRecv"))
      (let ((definition
              (find id definitions
                    :key #'castam::core-definition-id
                    :test #'string=)))
        (is (not (null definition)))
        (is (not (castam::core-definition-total-p definition)))
        (is (not (castam::core-definition-pure-p definition)))))))

(test concurrency-actor-stop-drains-queued-messages
  (let ((castam::*mailbox-capacity* 3)
        (result (concurrency-run *concurrency-actor-sum-source*)))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 6 (castam::rt-handle-exit-code result)))))

(test concurrency-actor-closed-returns-message
  (let ((result
          (concurrency-run
           "C = choice { Count(Int) }

discardC: (c: linear C, io: affine IO) -> affine IO = (c, io) =>
  let @Count(n) = c in io

initial: C = Count(0)

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ io1 = io, a = actor, j = join } = spawn<C, C>(io0, initial, (sum, msg, io) =>
    let @Count(x) = sum in
    let @Count(y) = msg in
    { state = Count(x + y), io = io }) in
  let io2 = actorStop<C>(a, io1) in
  let r = actorSend<C>(a, Count(37), io2) in
  let @{ res = result, io3 = io } = r in
  res |> (
    (@Sent) => (let @{ st = state, io4 = io } = actorJoin<C>(j, io3) in
       let @Count(s) = st in
       os.exitFailure(100 + s, io4)(w1))
    <| (@Closed(m)) => (let @Count(v) = m in
       let @{ st = state, io4 = io } = actorJoin<C>(j, io3) in
       let @Count(s) = st in
       os.exitFailure(v + s, io4)(w1))
  )")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 37 (castam::rt-handle-exit-code result)))))

(test concurrency-channel-buffered-fifo
  (let ((result
          (concurrency-run
           "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(2, io0) in
  let sr = channelSend<Int>(io1, tx, 30) in
  let @{ r1 = result, io2 = io } = sr in
  let @Sent(tx1) = r1 else os.exitFailure(200, io2)(w1) in
  let sr2 = channelSend<Int>(io2, tx1, 12) in
  let @{ r2 = result, io3 = io } = sr2 in
  let @Sent(tx2) = r2 else os.exitFailure(201, io3)(w1) in
  let rr = channelRecv<Int>(io3, rx) in
  let @{ rv1 = result, io4 = io } = rr in
  let @Msg(v1, rx1) = rv1 else os.exitFailure(202, io4)(w1) in
  let rr2 = channelRecv<Int>(io4, rx1) in
  let @{ rv2 = result, io5 = io } = rr2 in
  let @Msg(v2, rx2) = rv2 else os.exitFailure(203, io5)(w1) in
  os.exitFailure(v1 + v2, io5)(w1)")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 42 (castam::rt-handle-exit-code result)))))

(test concurrency-channel-rendezvous
  (let ((result
          (concurrency-run
           "GoMsg = choice { Go }
State = choice { St(Int) }

dropGo: (g: linear GoMsg, io: affine IO) -> affine IO = (g, io) =>
  let @Go = g in io

sendGo: (a: Actor(GoMsg), io: affine IO) -> affine IO = (a, io) =>
  let r = actorSend<GoMsg>(a, Go, io) in
  let @{ res = result, io2 = io } = r in
  res |> ( (@Sent) => io2 <| (@Closed(m)) => dropGo(m, io2) )

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(0, io0) in
  let @{ io2 = io, ar = actor, jr = join } =
    spawn<State, GoMsg>(io1, St(0), (st, m, io) =>
      let @Go = m in
      let @St(cur) = st in
      let rr = channelRecv<Int>(io, rx) in
      let @{ res = result, io3 = io } = rr in
      res |> ( (@Msg(v, rx1)) => { state = St(v), io = io3 }
             <| (@Closed) => { state = St(0), io = io3 } )) in
  let @{ io3 = io, as = actor, js = join } =
    spawn<State, GoMsg>(io2, St(0), (st, m, io) =>
      let @Go = m in
      let @St(cur) = st in
      let sr = channelSend<Int>(io, tx, 42) in
      let @{ res = result, io4 = io } = sr in
      res |> ( (@Sent(tx1)) => { state = St(1), io = io4 }
             <| (@Closed) => { state = St(0), io = io4 } )) in
  let io4 = sendGo(ar, io3) in
  let io5 = sendGo(as, io4) in
  let @{ sv = state, io6 = io } = actorJoin<State>(jr, io5) in
  let @{ ss = state, io7 = io } = actorJoin<State>(js, io6) in
  let @St(v) = sv in
  let @St(s2) = ss in
  os.exitFailure(v, io7)(w1)")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 42 (castam::rt-handle-exit-code result)))))

(test concurrency-dropped-sender-closes-channel
  (dolist (drop-fn '("dropTx" "dropTxLet"))
    (let ((result
            (concurrency-run
             (format nil "~A: (tx: affine Sender(Int), rx: affine Receiver(Int), io: affine IO) -> affine { rx: affine Receiver(Int), io: affine IO } =
  (tx, rx, io) => ~A

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(1, io0) in
  let @{ rx2 = rx, io2 = io } = ~A(tx, rx, io1) in
  let rr = channelRecv<Int>(io2, rx2) in
  let @{ res = result, io3 = io } = rr in
  res |> ( (@Msg(v, rx1)) => os.exitFailure(99, io3)(w1)
         <| (@Closed) => os.exitFailure(7, io3)(w1) )"
                     drop-fn
                     (if (string= drop-fn "dropTx")
                         "{ rx = rx, io = io }"
                         "let tx2 = tx in { rx = rx, io = io }")
                     drop-fn))))
      (is (castam::rt-handle-p result))
      (is (eq :done (castam::rt-handle-state result)))
      (is (= 7 (castam::rt-handle-exit-code result))))))

(test concurrency-dropped-receiver-closes-channel
  (let ((result
          (concurrency-run
           "dropRx: (tx: affine Sender(Int), rx: affine Receiver(Int), io: affine IO) -> affine { tx: affine Sender(Int), io: affine IO } =
  (tx, rx, io) => { tx = tx, io = io }

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ w1 = world, io0 = io, _ = args } = os.start(w0) in
  let @{ tx = tx, rx = rx, io1 = io } = channel<Int>(1, io0) in
  let @{ tx2 = tx, io2 = io } = dropRx(tx, rx, io1) in
  let sr = channelSend<Int>(io2, tx2, 5) in
  let @{ res = result, io3 = io } = sr in
  res |> ( (@Sent(tx3)) => os.exitFailure(99, io3)(w1)
         <| (@Closed) => os.exitFailure(7, io3)(w1) )")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 7 (castam::rt-handle-exit-code result)))))
