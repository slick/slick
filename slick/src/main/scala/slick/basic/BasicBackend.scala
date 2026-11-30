package slick.basic

import java.io.Closeable

import cats.effect.{Async, Ref, Resource, Sync}
import cats.effect.kernel.Outcome
import cats.syntax.all.*
import cats.effect.syntax.all.*


import slick.SlickException
import slick.ControlStatus
import slick.compat.collection.*
import slick.dbio.*
import slick.dbio.SynchronousDatabaseAction.guardStackOverflow
import slick.util.*
import slick.basic.ConcurrencyControl.*

import org.slf4j.LoggerFactory

/** Backend for the basic database and session handling features.
   * Concrete backends like `JdbcBackend` extend this type and provide concrete
   * types for `Database` and `Session`. */
trait BasicBackend { self =>
  import BasicBackend.TransactionStart

  protected lazy val actionLogger = new SlickLogger(LoggerFactory.getLogger(classOf[BasicBackend].getName+".action"))

  protected[this] def logAction(a: DBIOAction[?, NoStream, Nothing]): Unit = {
    if (actionLogger.isDebugEnabled && a.isLogged) {
      val logA = a.nonFusedEquivalentAction
      val aPrefix = if (a eq logA) "" else "[fused] "
      val dump = new TreePrinter(prefix = "    ", firstPrefix = aPrefix, narrow = {
        case a: DBIOAction[?, ?, ?] => a.nonFusedEquivalentAction
        case o                      => o
      }).get(logA)
      val msg = DumpInfo.highlight(dump.substring(0, dump.length - 1))
      actionLogger.debug(msg)
    }
  }

  private[this] type AnyK[A] = Any

  private[this] lazy val actionLoggerListenerAny: ActionListener[AnyK] =
    new ActionListener[AnyK] {
      override def around[R, H](a: DBIOAction[R, _, _], exec: Any): Any = {
        logAction(a.asInstanceOf[DBIOAction[?, NoStream, Nothing]])
        exec
      }
    }

  /** The listener that is used when none is given to `makeDatabase`. It logs every action to the
    * `slick.basic.BasicBackend.action` logger and, through [[ActionListener.timing]], the execution
    * time of every SQL action to the `slick.basic.BasicBackend.timing` logger, when they are enabled
    * at debug level. */
  protected final def defaultActionLogger[F[_]](implicit F: Sync[F]): ActionListener[F] =
    ActionListener.combine(actionLoggerListenerAny.asInstanceOf[ActionListener[F]], ActionListener.timing[F])

  /** Non-parameterized marker trait for any database instance, regardless of effect type.
    * Use this type when you need to refer to "any database" without knowing the effect type. */
  trait AnyDatabaseDef extends Closeable {
    /** Create a new session. The session needs to be closed explicitly by calling its close() method. */
    def createSession(): BasicSessionDef
  }

  /** The type of database objects used by this backend, parameterized by effect type. */
  type Database[F[_]] >: Null <: BasicDatabaseDef[F]
  /** The type of session objects used by this backend. */
  type Session >: Null <: BasicSessionDef
  /** The type of the context used for running SynchronousDatabaseActions */
  type Context >: Null <: BasicActionContext

  /** Create a Database instance from a [[slick.basic.BasicDatabaseConfig]]. */
  def makeDatabase[F[_]: Async](
    config: BasicDatabaseConfig[?],
    actionListener: ActionListener[F]
  ): F[Database[F]]

  /** Create a Database instance from a [[slick.basic.BasicDatabaseConfig]] with the default
    * listener (see `defaultActionLogger`). */
  def makeDatabase[F[_]: Async](config: BasicDatabaseConfig[?]): F[Database[F]] =
    makeDatabase(config, defaultActionLogger[F])
  // -----------------------------------------------------------------------
  // Execution state
  // -----------------------------------------------------------------------

  /** Per-`db.run` execution state carried through the interpreter via a CE3 `Ref`.
    *
    * `session` is typed as `Option[AnyRef]` rather than `Option[Session]` to avoid
    * path-dependent type issues with the abstract `Session` type member in Scala 2.13.
    * Callers cast to `Session` as needed.
    *
    * `sessionRelease` holds the finalizer produced by `Resource.allocated` for the
    * currently-open session + semaphore permit pair.  It is set when a session is first
    * acquired and cleared (and run) when the session is released. */
  case class ExecState(
    ordinal:               Long,             // globally assigned submission order for this DBIO chain
    session:               Option[AnyRef],   // None = no JDBC connection acquired yet; cast to Session; AnyRef avoids Scala 2.13 path-dependent type issues with abstract type member Session
    sessionRelease:        Option[AnyRef],   // None = no session open; Some(F[Unit]) = finalizer to close session + release connection slot; AnyRef for the same reason as session
    transactionDepth:      Int,              // nesting depth of .transactionally scopes (0 = no transaction)
    isolationLevel:        Option[Int],      // None = database default
    transactionStart:      Option[TransactionStart], // how the outermost transaction scope began on the session; None until it has a session
    pinnedDepth:           Int               // nesting depth of withPinnedSession scopes (0 = not pinned)
  ) {
    def inTransaction: Boolean = transactionDepth > 0
    /** The session must be held open if there is an active transaction or pinned scope. */
    def pinned: Boolean = pinnedDepth > 0 || transactionDepth > 0
  }

  object ExecState {
    def initial(ordinal: Long): ExecState = ExecState(
      ordinal                = ordinal,
      session                = None,
      sessionRelease         = None,
      transactionDepth       = 0,
      isolationLevel         = None,
      transactionStart       = None,
      pinnedDepth            = 0
    )
  }

  // -----------------------------------------------------------------------
  // Database definition
  // -----------------------------------------------------------------------

  /** A database instance to which connections can be created.
    *
    * `F[_]` is the effect type (e.g. `cats.effect.IO`).
    * All `run` and `stream` calls on a given database instance use the same effect type.
    *
    * Concrete subclasses supply:
    *   - `asyncF`
    *   - `controls` (admission control + connection arbiter)
    */
  trait BasicDatabaseDef[F[_]] extends AnyDatabaseDef { this: Database[F] =>

    implicit val asyncF: Async[F]

    /** Concurrency controls for admission and connection-slot arbitration. */
    val controls: Controls[F]
    val actionListener: ActionListener[F]

    protected final def admissionControl: AdmissionControl[F] = controls.admissionControl
    protected final def connectionArbiter: ConnectionArbiter[F] = controls.connectionArbiter

    /** Create a new session. The session needs to be closed explicitly by calling its close() method. */
    def createSession(): Session

    /** Free all resources allocated by Slick for this Database.
      *
      * Implementations must be idempotent (safe to call more than once) and thread-safe
      * (safe to call concurrently from multiple threads). A second or concurrent call must
      * not throw an exception and must not corrupt the state of any remaining resources. */
    override def close(): Unit

    // ------------------------------------------------------------------
    // Public API
    // ------------------------------------------------------------------

    /** Run a DBIOAction and return the result in F[R]. */
    final def run[R](a: DBIOAction[R, NoStream, Nothing]): F[R] =
      admissionControl.withInflight {
        connectionArbiter.allocateOrdinal.flatMap { ordinal =>
          asyncF.ref(ExecState.initial(ordinal)).flatMap { ctx =>
            interpret[R](a, ctx)
          }
        }
      }

    /** Open a streaming DBIOAction as a Resource-backed Iterator.
      *
      * Finalizer order is:
      *   1) iterator.close()
      *   2) transactional / pin-scope cleanup
      *   3) session / permit release
      *   4) inflight-release
      */
    final def stream[T](a: DBIOAction[?, Streaming[T], Nothing]): Resource[F, Iterator[T]] =
      Resource.makeCase(acquireStreamContextAndIterator(a)) { case ((ctx, it, cleanup), exitCase) =>
        closeStreamIteratorAndRelease(ctx, it, cleanup, exitCase)
      }.map(_._2)

    final def controlStatus: F[ControlStatus] =
      controls.controlStatus

    // ------------------------------------------------------------------
    // Interpreter
    // ------------------------------------------------------------------

    /** Guard the rows of a stream against a `StackOverflowError` like the action that opened it.
      * Rows are read (and converted, e.g. by a `GetResult`) lazily in `hasNext` and `next`, which
      * every facade calls on its effect runtime. */
    private def guardedRows[T](it: CloseableIterator[T]): CloseableIterator[T] =
      new CloseableIterator[T] {
        def hasNext: Boolean = guardStackOverflow(it.hasNext)
        def next(): T = guardStackOverflow(it.next())
        def close(): Unit = guardStackOverflow(it.close())
      }

    /** A `Resource` that acquires one connection-arbiter permit and releases it in its finalizer.
      * The finalizer always runs regardless of how the `use`/`allocated` body completes. */
    private def permitR(ordinal: Long): Resource[F, Unit] =
      Resource.make(connectionArbiter.acquire(ordinal))(_ => connectionArbiter.release)

    /** A `Resource` that opens a new session and closes it (best-effort) in its finalizer.
      * Close is wrapped in `.attempt` so a JDBC exception during close does not suppress
      * the original error or prevent subsequent Resource finalizers from running. */
    private def sessionR: Resource[F, Session] =
      Resource.make(asyncF.blocking(createSession()))(s => asyncF.blocking(s.close()).attempt.void)

    /** A `Resource` that acquires a connection slot *and* opens a session.
      * Finalizers run in reverse acquisition order: session is closed first, then the
      * slot is released — so the slot is always returned to the arbiter even if
      * `session.close()` throws. */
    private def acquiredSessionR(ordinal: Long): Resource[F, Session] = permitR(ordinal).flatMap(_ => sessionR)

    /** Atomically take the `sessionRelease` finalizer out of `ExecState` and run it.
      * The take-and-clear is a single `Ref.modify` so it is idempotent: a second call
      * after the first has already cleared the field is a no-op.  This is the single
      * release path used by `withSession`, `PinnedSessionAction`, and `TransactionalAction`. */
    private def releaseSession(ctx: Ref[F, ExecState]): F[Unit] =
      ctx.modify { s =>
        (s.copy(session = None, sessionRelease = None), s.sessionRelease)
      }.flatMap {
        case Some(rel) => rel.asInstanceOf[F[Unit]]
        case None      => asyncF.unit
      }

    /** Install a freshly-acquired session into `ExecState` and run transaction setup if needed.
      * Returns the updated `ExecState` on success.
      *
      * On error or cancellation the session + permit are released via `releaseAcquired` and
      * `ExecState` is rolled back to remove the session-instance fields that were written during
      * this call (`session`, `sessionRelease`, `transactionStart`). The transaction-scope
      * fields (`transactionDepth`, `isolationLevel`) are left untouched because they belong to
      * the outer scope, not to this session handoff. */
    private def installSession(
      ctx:             Ref[F, ExecState],
      state:           ExecState,
      session:         Session,
      releaseAcquired: F[Unit]
    ): F[ExecState] = {
      val F = asyncF
      val install: F[Unit] =
        ctx.update(_.copy(
          session        = Some(session),
          sessionRelease = Some(releaseAcquired.asInstanceOf[AnyRef])
        ))
      val setupTx: F[Unit] =
        if (state.inTransaction)
          F.blocking(setupTransaction(session, state.isolationLevel)).flatMap { start =>
            ctx.update(_.copy(transactionStart = Some(start)))
          }
        else F.unit

      // On failed handoff: release the resource and roll back only the session-instance
      // fields. Identity-check on the session object guards against clearing a session that
      // was installed by a later successful acquire in the same ctx (shouldn't happen, but
      // is a safe guard against double-clean in unexpected recovery flows).
      F.guaranteeCase(install >> setupTx >> ctx.get) {
        case Outcome.Succeeded(_) =>
          F.unit
        case _ =>
          releaseAcquired.attempt.void >>
          ctx.update { s =>
            s.session match {
              case Some(curr) if curr eq session.asInstanceOf[AnyRef] =>
                s.copy(session = None, sessionRelease = None, transactionStart = None)
              case _ =>
                s
            }
          }
      }
    }

    /** Enter a transaction scope: run `setupTransaction` on the JDBC connection (if a
      * session is already open and this is the outermost scope), then increment
      * `transactionDepth` and record the isolation level.
      *
      * '''Must be called in an uncancelable region''' (e.g. inside
      * `asyncF.uncancelable` or as the acquire of `Stream.bracketCase`).
      * `setupTransaction` mutates the JDBC connection (`setAutoCommit(false)`,
      * `setTransactionIsolation`) and the subsequent `ctx.update` records that
      * a transaction is active.  If cancellation could land between these two
      * steps, the connection would be left in a transactional state with no
      * matching `exitTransactionScope` to commit/rollback and restore it. */
    private def enterTransactionScope(
      ctx: Ref[F, ExecState],
      isolationLevel: Option[Int]
    ): F[Unit] =
      ctx.get.flatMap { s =>
        val isOutermost = s.transactionDepth == 0
        // Run setupTransaction *before* incrementing transactionDepth so that a
        // JDBC failure (e.g. broken connection, unsupported isolation level) does
        // not leave the depth incremented with no matching decrement.  The callers
        // (interpret / streamInterpret) only register exitTransactionScope as a
        // finalizer *after* enterTransactionScope succeeds, so any state mutation
        // that happens here must be safe to leave behind on failure.
        val setup: F[Option[TransactionStart]] =
          if (isOutermost) {
            s.session match {
              case Some(sess) =>
                asyncF.blocking(Some(setupTransaction(sess.asInstanceOf[Session], isolationLevel)))
              case None =>
                asyncF.pure(None) // no session yet; setupTransaction called in installSession
            }
          } else asyncF.pure(None)

        setup.flatMap { start =>
          ctx.update(s => s.copy(
            transactionDepth = s.transactionDepth + 1,
            isolationLevel   = if (isOutermost) isolationLevel else s.isolationLevel,
            transactionStart = if (isOutermost) start.orElse(s.transactionStart) else s.transactionStart
          ))
        }
      }

    /** Exit a transaction scope: commit or rollback (outermost only), decrement depth,
      * release the session if no longer pinned.  Commit/rollback failure is re-raised
      * *after* decrement and release so cleanup always happens. */
    private def exitTransactionScope(
      ctx: Ref[F, ExecState],
      succeeded: Boolean
    ): F[Unit] =
      ctx.get.flatMap { s =>
        val commitOrRollback: F[Unit] =
          if (s.transactionDepth == 1) {
            (s.session, s.transactionStart) match {
              case (Some(sess), Some(started: TransactionStart.Started)) =>
                if (succeeded)
                  asyncF.blocking(commitTransaction(sess.asInstanceOf[Session], started))
                else
                  asyncF.blocking(rollbackTransaction(sess.asInstanceOf[Session], started))
              case _ => asyncF.unit
            }
          } else asyncF.unit

        val decrementDepth: F[Unit] =
          ctx.update(s => s.copy(
            transactionDepth = math.max(0, s.transactionDepth - 1),
            isolationLevel   = if (s.transactionDepth <= 1) None else s.isolationLevel,
            transactionStart = if (s.transactionDepth <= 1) None else s.transactionStart
          )) >> (if (s.transactionDepth == 0)
            asyncF.delay(actionLogger.warn("exitTransactionScope called with transactionDepth == 0; this is a bug"))
          else asyncF.unit)

        val releaseIfUnpinned: F[Unit] =
          ctx.get.flatMap(s2 => if (!s2.pinned) releaseSession(ctx) else asyncF.unit)

        commitOrRollback.attempt.flatMap { commitResult =>
          decrementDepth >> releaseIfUnpinned >>
          commitResult.fold(asyncF.raiseError, _ => asyncF.unit)
        }
      }

    /** Acquire a session lazily (only when actually needed by a SynchronousDatabaseAction),
      * run `f` with it (also providing the current ExecState snapshot), and release it
      * unless the session is pinned (transaction or withPinnedSession scope active).
      *
      * Ownership model:
      *   - The acquire + install region is wrapped in `uncancelable` so that cancellation
      *     cannot land between `acquiredSessionR.allocated` returning and `installSession`
      *     writing the finalizer into `ExecState`.  Only the user action `f` runs cancelably
      *     (via `poll`).
      *   - `releaseAcquired` is stored in `ExecState.sessionRelease` so that whichever scope
      *     ends last (this call for unpinned, an outer pin/tx for pinned) can invoke it via
      *     `releaseSession(ctx)`.
      *   - If `installSession` fails or is canceled it rolls back `ExecState` and calls
      *     `releaseAcquired` itself so neither the session nor the permit leaks.
      *   - `releaseSession` is idempotent (atomic take-and-clear), so there is no
      *     double-close or double-release regardless of which path runs. */
    private def withSession[R](
      ctx: Ref[F, ExecState]
    )(f: (Session, ExecState) => F[R]): F[R] = {
      val F = asyncF
      ctx.get.flatMap { state =>
        state.session match {
          case Some(session) =>
            // Connection already acquired (pinned or in-transaction) — reuse it
            f(session.asInstanceOf[Session], state)

          case None =>
            // Acquire + install are uncancelable so that a cancellation between
            // `allocated` returning and `installSession` completing cannot orphan the
            // resource.  User work runs cancelably via poll.
            F.uncancelable { poll =>
              acquiredSessionR(state.ordinal).allocated.flatMap { case (session, releaseAcquired) =>
                installSession(ctx, state, session, releaseAcquired).flatMap { s1 =>
                  val releaseIfUnpinned = ctx.get.flatMap { s2 =>
                    if (!s2.pinned) releaseSession(ctx) else F.unit
                  }
                  poll(f(session, s1)).guarantee(releaseIfUnpinned)
                }
              }
            }
        }
      }
    }

    /** Ensure that a session is installed in ExecState, acquiring one if needed.
      *
      * Unlike `withSession`, this does not scope the session to a callback. The session is
      * left installed in `ctx` and must be released later via `releaseSession(ctx)`.
      */
    private def ensureSession(ctx: Ref[F, ExecState]): F[(Session, ExecState)] = {
      val F = asyncF
      ctx.get.flatMap { state =>
        state.session match {
          case Some(session) =>
            F.pure((session.asInstanceOf[Session], state))

          case None =>
            F.uncancelable { _ =>
              acquiredSessionR(state.ordinal).allocated.flatMap { case (session, releaseAcquired) =>
                installSession(ctx, state, session, releaseAcquired).map(s1 => (session, s1))
              }
            }
        }
      }
    }

    private def acquireStreamContextAndIterator[T](a: DBIOAction[?, Streaming[T], Nothing]): F[(Ref[F, ExecState], CloseableIterator[T], Option[Throwable] => F[Unit])] = {
      val F = asyncF
      F.uncancelable { _ =>
        val acquire =
          admissionControl.inflightAcquire >>
            connectionArbiter.allocateOrdinal.flatMap { ordinal =>
              F.ref(ExecState.initial(ordinal)).flatMap { ctx =>
                interpretStream(a, ctx)
                  .map { case (it, cleanup) => (ctx, it, cleanup) }
                  .onError { case _ =>
                    releaseStreamResources(ctx, succeeded = false, releaseInflight = false).attempt.void
                  }
                }
            }

        acquire.handleErrorWith { e =>
          admissionControl.inflightRelease >> F.raiseError(e)
        }
      }
    }

    private def closeStreamIteratorAndRelease[T](ctx: Ref[F, ExecState], iterator: CloseableIterator[T], cleanup: Option[Throwable] => F[Unit], exitCase: Resource.ExitCase): F[Unit] = {
      val error = exitCase match {
        case Resource.ExitCase.Errored(e) => Some(e)
        case Resource.ExitCase.Canceled   => Some(new java.util.concurrent.CancellationException("Stream canceled"))
        case _                            => None
      }
      val succeeded = exitCase == Resource.ExitCase.Succeeded
      // iterator.close() is always best-effort: its errors are suppressed so they don't
      // prevent cleanup or resource release from running.
      // cleanup(error) errors ARE significant (they encode keepFailure semantics), so we
      // capture the result and re-raise after releasing resources.
      asyncF.blocking(iterator.close()).attempt.void >>
        cleanup(error).attempt.flatMap { cleanupResult =>
          releaseStreamResources(ctx, succeeded) >>
            cleanupResult.fold(asyncF.raiseError, _ => asyncF.unit)
        }
    }

    private def releaseStreamResources(ctx: Ref[F, ExecState], succeeded: Boolean, releaseInflight: Boolean = true): F[Unit] = {
      val F = asyncF

      def clearPinned: F[Unit] =
        ctx.update(s => if (s.pinnedDepth == 0) s else s.copy(pinnedDepth = 0))

      def unwindTx: F[Unit] =
        ctx.get.flatMap { s =>
          if (s.transactionDepth <= 0) F.unit
          else exitTransactionScope(ctx, succeeded) >> unwindTx
        }

      unwindTx.attempt.void >>
        clearPinned.attempt.void >>
        releaseSession(ctx).attempt.void >>
        (if (releaseInflight) admissionControl.inflightRelease else F.unit)
    }

    protected def interpretStream[T](
      a: DBIOAction[?, Streaming[T], Nothing],
      ctx: Ref[F, ExecState]
    ): F[(CloseableIterator[T], Option[Throwable] => F[Unit])] = {
      val F = asyncF
      // Shorthand: wrap an iterator with no cleanup
      def noCleanup(it: CloseableIterator[T]): (CloseableIterator[T], Option[Throwable] => F[Unit]) =
        (it, _ => F.unit)

      val streamExec: F[(CloseableIterator[T], Option[Throwable] => F[Unit])] = a match {
        case sa: SynchronousDatabaseAction[?, ?, ?, ?] if sa.supportsStreaming =>
          ensureSession(ctx).flatMap { case (session, state) =>
            F.blocking {
              noCleanup(guardedRows(
                guardStackOverflow(sa.asInstanceOf[SynchronousDatabaseAction[?, Streaming[T], Context, Nothing]]
                  .openStream(sessionAsContext(session, state)))
                  .asInstanceOf[CloseableIterator[T]]
              ))
            }
          }

        case sa: SynchronousDatabaseAction[?, ?, ?, ?] =>
          interpretStream(
            sa.nonFusedEquivalentAction.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]],
            ctx
          )

        case AndThenAction(actions) =>
          val prefix = actions.init.asInstanceOf[IndexedSeq[DBIOAction[Any, NoStream, Nothing]]]
          val last = actions.last.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]]
          val runPrefix = prefix.foldLeft(F.unit)((acc, act) => acc >> interpret[Any](act, ctx).void)
          runPrefix >> interpretStream(last, ctx)

        case FlatMapAction(base, f) =>
          interpret[Any](base.asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx).flatMap { v =>
            val next = guardStackOverflow(f.asInstanceOf[Any => DBIOAction[?, Streaming[T], Nothing]](v))
            interpretStream(next, ctx)
          }

        case NamedAction(inner, _) =>
          interpretStream(inner.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]], ctx)

        case PinnedSessionAction(inner) =>
          ctx.update(s => s.copy(pinnedDepth = s.pinnedDepth + 1)) >>
            interpretStream(inner.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]], ctx)

        case TransactionalAction(inner, isolationLevel) =>
          enterTransactionScope(ctx, isolationLevel) >>
            interpretStream(inner.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]], ctx)

        case CleanUpAction(base, f, keepFailure) =>
          // Recurse into the base to get a true streaming iterator plus any nested cleanup.
          // The CleanUpAction's own cleanup (f) is chained after the nested cleanup: it runs
          // after iterator.close() via the cleanup function threaded through
          // closeStreamIteratorAndRelease, with the correct error (Some on failure/cancel,
          // None on success) derived from the Resource ExitCase at that point.
          // keepFailure semantics apply: if cleanup itself fails and keepFailure=false, the
          // cleanup error is surfaced; otherwise the original error (if any) is preserved.
          //
          // If the base itself fails during setup (before an iterator is returned), we run
          // the cleanup immediately with Some(error) before re-raising, matching the
          // semantics of interpret's CleanUpAction handler.
          interpretStream(base.asInstanceOf[DBIOAction[?, Streaming[T], Nothing]], ctx)
            .map {
              case (iter, baseCleanup) =>
                val combinedCleanup: Option[Throwable] => F[Unit] = err =>
                  // Run the inner (base) cleanup first, capturing any failure it produces.
                  // We must NOT short-circuit with >> here: if the inner cleanup fails, the
                  // outer cleanup still needs to run — with Some(innerErr) as its error argument
                  // — mirroring the non-streaming interpreter where each CleanUpAction is handled
                  // independently at its own guaranteeCase level.
                  baseCleanup(err).attempt.flatMap { baseResult =>
                    // The error seen by the outer cleanup is: inner's failure (if any), else
                    // the original stream error.  This is the same precedence the non-streaming
                    // path uses: the inner outcome becomes the outer's input.
                    val errForOuter = baseResult.left.toOption.orElse(err)
                    interpret[Any](guardStackOverflow(f(errForOuter)).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
                      .attempt
                      .flatMap {
                        // Raise cleanup failure when:
                        //  - the base succeeded (err.isEmpty): cleanup errors must always propagate
                        //  - keepFailure=false: caller wants cleanup errors surfaced over base errors
                        case Left(outerErr) if !keepFailure || errForOuter.isEmpty => F.raiseError(outerErr)
                        case _ =>
                          // No new error to surface from the outer cleanup.  Still re-raise the
                          // inner cleanup failure if there was one (it is the current "live" error).
                          baseResult.fold(F.raiseError, _ => F.unit)
                      }
                  }
                (iter, combinedCleanup)
            }
            .recoverWith { case setupErr =>
              interpret[Any](guardStackOverflow(f(Some(setupErr))).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
                .attempt
                .flatMap {
                  case Left(cleanupErr) if !keepFailure => F.raiseError(cleanupErr)
                  case _                                => F.raiseError(setupErr)
                }
            }

        case other =>
          // Non-first-class / third-party streaming action: fall back to running through the
          // regular interpreter, collecting results, and wrapping in a CloseableIterator.
          // This preserves prior behaviour for library users whose DBIOAction subclasses do
          // not match any of the known structural cases above.
          interpret[Seq[T]](other.asInstanceOf[DBIOAction[Seq[T], NoStream, Nothing]], ctx)
            .map(seq => noCleanup(CloseableIterator.wrap(seq.iterator)))
      }
      actionListener.aroundStreamOpen(a, streamExec)
    }

    /** Begin the outermost transaction scope on a session: start a transaction, or join the one already open.
      * Override in JdbcBackend. */
    protected def setupTransaction(session: Session, isolationLevel: Option[Int]): TransactionStart =
      TransactionStart.Started(None)

    /** Commit the transaction that `started` started on the session, and undo what starting it changed.
      * Override in JdbcBackend. */
    protected def commitTransaction(session: Session, started: TransactionStart.Started): Unit = ()

    /** Roll back the transaction that `started` started on the session, and undo what starting it changed.
      * Override in JdbcBackend. */
    protected def rollbackTransaction(session: Session, started: TransactionStart.Started): Unit = ()

    /** The core recursive interpreter for `DBIOAction` values.
      *
      * - `SynchronousDatabaseAction` steps run in `F.blocking` on the CE3 blocking pool.
      * - No explicit stack-level tracking: CE3 `flatMap` is stack-safe.
      * - Execution state (session, transaction depth, pinning) is tracked in a `Ref[F, ExecState]`.
      * - Cancellation triggers rollback via `guaranteeCase`.
      */
    protected def interpret[R](
      a: DBIOAction[R, NoStream, Nothing],
      ctx: Ref[F, ExecState]
    ): F[R] = {
      val F = asyncF
      // Wrap in F.defer so that recursive calls to interpret do not consume Scala stack
      // frames. Without this, deeply nested FlatMapAction / AndThenAction structures
      // (e.g. 10,000+ levels) would cause a StackOverflowError.  CE3's defer pushes the
      // continuation onto the run-loop instead of building Scala frames.
      F.defer {
        val exec: F[R] = a match {
          case SuccessAction(v) =>
            F.pure(v)

          case FailureAction(t) =>
            F.raiseError(t)

          case LiftFAction(fa) =>
            // fa is already an F[R]; type safety guaranteed by DBIO.liftF
            fa.asInstanceOf[F[R]]

          case FlatMapAction(base, f) =>
            interpret[Any](base.asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
              .flatMap { v =>
                val next = guardStackOverflow(f.asInstanceOf[Any => DBIOAction[R, NoStream, Nothing]](v))
                interpret[R](next, ctx)
              }

          case AndThenAction(actions) =>
            val last = actions.length - 1
            def run(pos: Int): F[Any] = {
              val fi = interpret[Any](actions(pos).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
              if (pos == last) fi
              else fi.flatMap(_ => run(pos + 1))
            }
            run(0).asInstanceOf[F[R]]

          case sa @ SequenceAction(actions) =>
            val len = actions.length
            def run(pos: Int, acc: Vector[Any]): F[Vector[Any]] = {
              if (pos == len) F.pure(acc)
              else
                interpret[Any](actions(pos).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
                  .flatMap(v => run(pos + 1, acc :+ v))
            }
            run(0, Vector.empty).map { results =>
              val b = sa.cbf.asInstanceOf[Factory[Any, R]].newBuilder
              results.foreach(b += _)
              b.result()
            }

          case CleanUpAction(base, f, keepFailure) =>
            // Use uncancelable+poll so that:
            //   - the base action runs cancelably (via poll),
            //   - the cleanup action f(...) always runs, even on cancellation,
            //   - after cleanup, the original outcome is restored.
            // On cancellation, f receives Some(CancellationException) so user code can
            // distinguish cancel from normal errors.
            F.uncancelable { poll =>
              poll(interpret[R](base.asInstanceOf[DBIOAction[R, NoStream, Nothing]], ctx))
                .guaranteeCase {
                  case Outcome.Succeeded(_) =>
                    interpret[Any](guardStackOverflow(f(None)).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx).void
                  case Outcome.Errored(err) =>
                    // Run cleanup with the error. Re-raise original unless keepFailure=false
                    // and cleanup itself also fails (cleanup error takes precedence).
                    interpret[Any](guardStackOverflow(f(Some(err))).asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx).void
                      .recoverWith { case cleanupErr if !keepFailure => F.raiseError(cleanupErr) }
                  case Outcome.Canceled() =>
                    // Run cleanup with a CancellationException so user code can react to cancel.
                    // Errors from cleanup are swallowed so as not to mask the cancellation.
                    // guaranteeCase builds this finalizer before the base action runs, so the call
                    // to f is deferred: it must only happen when the action is really canceled.
                    F.defer(interpret[Any](
                      guardStackOverflow(f(Some(new java.util.concurrent.CancellationException("DBIO action canceled"))))
                        .asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)).attempt.void
                }
            }

          case FailedAction(inner) =>
            interpret[Any](inner.asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
              .attempt
              .flatMap {
                case Left(t)  => F.pure(t.asInstanceOf[R])
                case Right(_) => F.raiseError(new NoSuchElementException("Action.failed did not fail"))
              }

          case AsTryAction(inner) =>
            interpret[Any](inner.asInstanceOf[DBIOAction[Any, NoStream, Nothing]], ctx)
              .attempt
              .map {
                case Right(v) => scala.util.Success(v).asInstanceOf[R]
                case Left(t)  => scala.util.Failure(t).asInstanceOf[R]
              }

          case NamedAction(inner, _) =>
            interpret[R](inner.asInstanceOf[DBIOAction[R, NoStream, Nothing]], ctx)

          case TransactionalAction(inner, isolationLevel) =>
            // uncancelable ensures enterTransactionScope and guaranteeCase registration are
            // atomic: a cancellation between them would leave transactionDepth incremented
            // with no finalizer to decrement it.  The inner action runs cancelably via poll.
            asyncF.uncancelable { poll =>
              enterTransactionScope(ctx, isolationLevel) >>
              poll(interpret[R](inner.asInstanceOf[DBIOAction[R, NoStream, Nothing]], ctx))
                .guaranteeCase { outcome =>
                  exitTransactionScope(ctx, succeeded = outcome.isSuccess)
                }
            }

          case PinnedSessionAction(inner) =>
            // uncancelable pairs the increment and the guarantee registration atomically,
            // mirroring the TransactionalAction pattern.  Without this, cancellation between
            // the increment and the guarantee could leave pinnedDepth permanently > 0,
            // preventing releaseSession from ever running.  Inner action runs cancelably via poll.
            asyncF.uncancelable { poll =>
              ctx.update(s => s.copy(pinnedDepth = s.pinnedDepth + 1)) >>
              poll(interpret[R](inner.asInstanceOf[DBIOAction[R, NoStream, Nothing]], ctx))
                .guarantee {
                  ctx.update(s => s.copy(pinnedDepth = s.pinnedDepth - 1)) >>
                  ctx.get.flatMap { s =>
                    // Only release the connection if there are no more pins or transactions
                    if (!s.pinned) releaseSession(ctx) else asyncF.unit
                  }
                }
            }

          case a: SynchronousDatabaseAction[?, ?, ?, ?] =>
            withSession[R](ctx) { (session, state) =>
              F.blocking {
                guardStackOverflow(a.asInstanceOf[SynchronousDatabaseAction[R, NoStream, Context, Nothing]]
                  .run(sessionAsContext(session, state)))
              }
            }

          case a: DBIOAction[?, ?, ?] =>
            F.raiseError(new SlickException(s"Unsupported database action $a for $this"))
        }

        actionListener.around(a, exec)
      } // end F.defer
    }

    /** Wrap a Session and ExecState as a Context for passing to SynchronousDatabaseAction.run. */
    protected def sessionAsContext(session: Session, state: ExecState): Context

    // ------------------------------------------------------------------
    // Logging
    // ------------------------------------------------------------------

  }

  // -----------------------------------------------------------------------
  // Session definition
  // -----------------------------------------------------------------------

  /** A logical session of a `Database`. The underlying database connection is created lazily on demand. */
  trait BasicSessionDef extends Closeable {
    /** Close this Session. */
    def close(): Unit

    /** Force an actual database session to be opened. Slick sessions are lazy, so you do not
      * get a real database connection until you need it or you call force() on the session. */
    def force(): Unit
  }

  // -----------------------------------------------------------------------
  // Action context (used by SynchronousDatabaseAction.run)
  // -----------------------------------------------------------------------

  /** The context object passed to `SynchronousDatabaseAction` instances by the execution engine.
    * The heavy concurrency state lives in [[ExecState]] / `Ref`; this is a thin wrapper that
    * gives SDAs access to the session and statement parameters. */
  trait BasicActionContext {
    def session: Session
    /** Current transaction nesting depth (0 = no transaction, 1 = one level, etc.) */
    def transactionDepth: Int
    /** Whether the session is currently pinned (from ExecState.pinned). */
    def isPinned: Boolean
  }
}

object BasicBackend {
  /** How the outermost `transactionally` scope began on a session: by starting a transaction, or by finding one
    * already open. */
  sealed trait TransactionStart

  object TransactionStart {
    /** A transaction was already open on the session. It belongs to whoever opened it, so the scope runs inside it
      * and neither commits nor rolls it back. */
    case object Joined extends TransactionStart

    /** The scope started the transaction, so it commits or rolls it back.
      *
      * @param previousIsolationLevel the isolation level to restore afterwards, if starting the transaction changed it */
    final case class Started(previousIsolationLevel: Option[Int]) extends TransactionStart
  }
}
