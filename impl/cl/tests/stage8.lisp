(in-package #:castam-tests)

(defun stage8-code (source)
  (let ((result (castam:check-source source)))
    (if (castam::diagnostic-p result)
        (castam::diagnostic-code result)
        :ok)))

(defun stage8-run (source)
  (castam:run-source source))

(defparameter *stage8-actor-sum-source*
  "C = choice { Count(Int) }

discardC: (c: linear C, io: affine IO) -> affine IO = (c, io) =>
  let @Count(n) = c in io

sendMsg: (a: Actor(C), m: C, io: affine IO) -> affine IO = (a, m, io) =>
  let r = actorSend<C>(a, m, io) in
  let @{ result = res, io = io2 } = r in
  res |> (
    (@Sent) => io2
    <| (@Closed(m1)) => discardC(m1, io2)
  )

initial: C = Count(0)

main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ world = w1, io = io0, args = _ } = os.start(w0) in
  let @{ io = io1, actor = a, join = j } = spawn<C, C>(io0, initial, (sum, msg, io) =>
    let @Count(x) = sum in
    let @Count(y) = msg in
    { state = Count(x + y), io = io }) in
  let io2 = sendMsg(a, Count(1), io1) in
  let io3 = sendMsg(a, Count(2), io2) in
  let io4 = sendMsg(a, Count(3), io3) in
  let io5 = actorStop<C>(a, io4) in
  let io6 = sendMsg(a, Count(9), io5) in
  let @{ state = st, io = io7 } = actorJoin<C>(j, io6) in
  let @Count(code) = st in
  os.exitFailure(code, io7, w1)")

(test stage8-actor-sum-stop-and-join
  (let ((result (stage8-run *stage8-actor-sum-source*)))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 6 (castam::rt-handle-exit-code result)))))

(test stage8-channel-send-recv
  (let ((result
          (stage8-run
           "main: affine World(OSState)(Ready) -> affine World(OSState)(Done)
main = w0 =>
  let @{ world = w1, io = io0, args = _ } = os.start(w0) in
  let @{ tx = tx, rx = rx, io = io1 } = channel<Int>(2, io0) in
  let sr = channelSend<Int>(io1, tx, 41) in
  let @{ result = res, io = io2 } = sr in
  let @Sent(tx1) = res else os.exitFailure(0, io2, w1) in
  let rr = channelRecv<Int>(io2, rx) in
  let @{ result = res2, io = io3 } = rr in
  let @Msg(v, rx1) = res2 else os.exitFailure(0, io3, w1) in
  os.exitFailure(v, io3, w1)")))
    (is (castam::rt-handle-p result))
    (is (eq :done (castam::rt-handle-state result)))
    (is (= 41 (castam::rt-handle-exit-code result)))))

(test stage8-concurrency-static-checks
  (is (eq :multiplicity-conflict
          (stage8-code
           "C = choice { Count(Int) }
discardC: (c: linear C, io: affine IO) -> affine IO = (c, io) =>
  let @Count(n) = c in io
consumeSend: (res: linear (choice { Sent, Closed(linear C) }), io: affine IO) -> affine IO
consumeSend = (res, io) =>
  res |> ( (@Sent) => io <| (@Closed(m)) => discardC(m, io) )
bad: (a: Actor(C), x: linear C, io: affine IO) -> affine IO = (a, x, io) =>
  let r = actorSend<C>(a, x, io) in
  let @{ result = res, io = io1 } = r in
  let io2 = consumeSend(res, io1) in
  let r2 = actorSend<C>(a, x, io2) in
  let @{ result = res2, io = io3 } = r2 in
  consumeSend(res2, io3)")))
  (is (eq :multiplicity-conflict
          (stage8-code
           "bad: (io: affine IO) -> affine IO = io =>
  let io1 = os.print(\"a\", io) in
  os.print(\"b\", io)")))
  (is (eq :multiplicity-conflict
          (stage8-code
           "C = choice { Count(Int) }
bad: (j: linear Join(C), io: affine IO) -> affine IO = (j, io) =>
  let r = actorJoin<C>(j, io) in
  let @{ state = s1, io = io1 } = r in
  let @Count(n1) = s1 in
  let r2 = actorJoin<C>(j, io1) in
  let @{ state = s2, io = io2 } = r2 in
  let @Count(n2) = s2 in
  io2")))
  (is (eq :no-instance
          (stage8-code
           "Lin = { x: linear Int }
bad: (io: affine IO) -> affine IO = io =>
  let r = channel<Lin>(1, io) in r.io")))
  (is (eq :ok
          (stage8-code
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
    (is (eq :no-instance (stage8-code source)))))

(test stage8-concurrency-oracles-are-not-total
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
