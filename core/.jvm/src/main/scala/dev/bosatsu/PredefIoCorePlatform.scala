package dev.bosatsu

import dev.bosatsu.ReservedPackage.{IoPath, IoHandle, IoTime, IoProcess, IoSystem, IoFile, IoTerminal}
import java.security.{ProviderException, SecureRandom}
import java.util.Arrays

private[bosatsu] object PredefIoCorePlatform {
  val maxStringLength: Int = Int.MaxValue

  private lazy val secureRandom = new SecureRandom()

  def randomBytes(count: Int): Option[Bytes] =
    try {
      val bytes = new Array[Byte](count)
      secureRandom.nextBytes(bytes)
      Some(Bytes.unsafeFromArray(bytes))
    } catch {
      case _: ProviderException | _: SecurityException => None
    }

  def blockingSleep(nanos: Long): Unit =
    try Thread.sleep(nanos / 1000000L, (nanos % 1000000L).toInt)
    catch {
      case interrupted: InterruptedException =>
        Thread.currentThread().interrupt()
        throw interrupted
    }

  private def remove(path: Value, directory: Value): Value =
    if (System.getProperty("os.name") != "Mac OS X")
      PredefImpl.prog_core_remove(path, directory)
    else
      PredefImpl.prog_effect2(
        path,
        directory,
        (p, d) => {
          import Value.{ExternalValue, UnitValue}
          val result = p match {
            case ExternalValue(b: PredefImpl.BytesValue) =>
              PredefImpl.asBool(d).flatMap { flag =>
                try {
                  val name = java.util.Arrays.copyOfRange(
                    b.data.unsafeReadOnlyView,
                    b.offset,
                    b.offset + b.len
                  )
                  DarwinRemove.remove(name, flag)
                  Right(UnitValue)
                } catch {
                  case scala.util.control.NonFatal(t) =>
                    Left(PredefImpl.ioerror_from_throwable("remove", t))
                }
              }
            case _ => Left(PredefImpl.ioerror_invalid_argument("remove"))
          }
          result.fold(PredefImpl.prog_raise_error, PredefImpl.prog_pure)
        }
      )

  private def pathBytes(path: Value): Either[Value, Array[Byte]] =
    path match {
      case Value.ExternalValue(b: PredefImpl.BytesValue) =>
        Right(Arrays.copyOfRange(b.data.unsafeReadOnlyView, b.offset, b.offset + b.len))
      case _ => Left(PredefImpl.ioerror_invalid_argument("expected Path"))
    }

  private def createHardLink(existing: Value, link: Value): Value =
    PredefImpl.fileEffect("create_hard_link") {
      try {
        for {
          src <- pathBytes(existing)
          dst <- pathBytes(link)
        } yield {
          PosixSymlinks.hardLink(src, dst)
          Value.UnitValue
        }
      } catch {
        case _: PosixSymlinks.CrossDeviceLinkException =>
          Left(PredefImpl.ioerror_cross_device_link("create_hard_link"))
      }
    }

  private def createSymlink(target: Value, link: Value): Value =
    PredefImpl.fileEffect("create_symlink") {
      for {
        targetPath <- pathBytes(target)
        linkPath <- pathBytes(link)
      } yield {
        PosixSymlinks.create(targetPath, linkPath)
        Value.UnitValue
      }
    }

  private def readLink(link: Value): Value = PredefImpl.fileEffect("read_link") {
    pathBytes(link).map { path =>
      PredefImpl.pathValue(Bytes.unsafeFromArray(PosixSymlinks.read(path)))
    }
  }

  def addIoCoreExternals(externals: Externals): Externals =
    externals
      .add(
        IoPath.external("path_sep"),
        FfiCall.Const(PredefImpl.core_path_sep)
      )
      .add(
        IoHandle.external("stdin"),
        FfiCall.Const(PredefImpl.core_stdin)
      )
      .add(
        IoHandle.external("stdout"),
        FfiCall.Const(PredefImpl.core_stdout)
      )
      .add(
        IoHandle.external("stderr"),
        FfiCall.Const(PredefImpl.core_stderr)
      )
      .add(
        IoHandle.external("read_utf8"),
        FfiCall.Fn2(PredefImpl.prog_core_read_utf8(_, _))
      )
      .add(
        IoHandle.external("write_utf8"),
        FfiCall.Fn2(PredefImpl.prog_core_write_utf8(_, _))
      )
      .add(
        IoHandle.external("read_bytes"),
        FfiCall.Fn2(PredefImpl.prog_core_read_bytes(_, _))
      )
      .add(
        IoHandle.external("write_bytes"),
        FfiCall.Fn2(PredefImpl.prog_core_write_bytes(_, _))
      )
      .add(
        IoHandle.external("read_all_bytes"),
        FfiCall.Fn2(PredefImpl.prog_core_read_all_bytes(_, _))
      )
      .add(
        IoHandle.external("copy_bytes"),
        FfiCall.Fn4(PredefImpl.prog_core_copy_bytes(_, _, _, _))
      )
      .add(
        IoHandle.external("flush"),
        FfiCall.Fn1(PredefImpl.prog_core_flush(_))
      )
      .add(
        IoHandle.external("close"),
        FfiCall.Fn1(PredefImpl.prog_core_close(_))
      )
      .add(
        IoFile.external("native_open_file"),
        FfiCall.Fn2(PredefImpl.prog_core_open_file(_, _))
      )
      .add(
        IoFile.external("native_open_file_follow"),
        FfiCall.Fn2(PredefImpl.prog_core_open_file_follow(_, _))
      )
      .add(
        IoFile.external("native_open_at"),
        FfiCall.Fn3(PredefImpl.prog_core_open_at(_, _, _))
      )
      .add(
        IoFile.external("native_stat"),
        FfiCall.Fn1(PredefImpl.prog_core_stat(_))
      )
      .add(
        IoFile.external("native_stat_at"),
        FfiCall.Fn2(PredefImpl.prog_core_stat_at(_, _))
      )
      .add(
        IoFile.external("canonicalize"),
        FfiCall.Fn1(PredefImpl.prog_core_canonicalize(_))
      )
      .add(
        IoFile.external("set_mtime"),
        FfiCall.Fn2(PredefImpl.prog_core_set_mtime(_, _))
      )
      .add(
        IoFile.external("native_set_mtime_at"),
        FfiCall.Fn3(PredefImpl.prog_core_set_mtime_at(_, _, _))
      )
      .add(
        IoFile.external("native_create_hard_link"),
        FfiCall.Fn2(createHardLink(_, _))
      )
      .add(
        IoFile.external("native_create_hard_link_at"),
        FfiCall.Fn4((srcDir, _, dstDir, _) =>
          PredefImpl.prog_core_create_hard_link_at(srcDir, dstDir)
        )
      )
      .add(
        IoFile.external("native_create_symlink"),
        FfiCall.Fn2(createSymlink(_, _))
      )
      .add(
        IoFile.external("native_create_symlink_at"),
        FfiCall.Fn3((dir, _, _) =>
          PredefImpl.unsupportedDirectoryOperation(dir, "create_symlink_at")
        )
      )
      .add(
        IoFile.external("native_read_link"),
        FfiCall.Fn1(readLink(_))
      )
      .add(
        IoFile.external("native_read_link_at"),
        FfiCall.Fn2((dir, _) =>
          PredefImpl.unsupportedDirectoryOperation(dir, "read_link_at")
        )
      )
      .add(
        IoFile.external("stat_handle"),
        FfiCall.Fn1(PredefImpl.prog_core_stat_handle(_))
      )
      .add(
        IoFile.external("same_file"),
        FfiCall.Fn2(PredefImpl.prog_core_same_file(_, _))
      )
      .add(
        IoFile.external("set_mode"),
        FfiCall.Fn2(PredefImpl.prog_core_set_mode(_, _))
      )
      .add(
        IoFile.external("seek"),
        FfiCall.Fn2(PredefImpl.prog_core_seek(_, _))
      )
      .add(
        IoFile.external("truncate"),
        FfiCall.Fn2(PredefImpl.prog_core_truncate(_, _))
      )
      .add(
        IoFile.external("sync"),
        FfiCall.Fn1(PredefImpl.prog_core_sync(_))
      )
      .add(
        IoFile.external("native_open_dir"),
        FfiCall.Fn1(PredefImpl.prog_core_open_dir(_))
      )
      .add(
        IoFile.external("native_open_dir_at"),
        FfiCall.Fn2(PredefImpl.prog_core_open_dir_at(_, _))
      )
      .add(
        IoFile.external("list_dir"),
        FfiCall.Fn1(PredefImpl.prog_core_list_dir(_))
      )
      .add(
        IoFile.external("list_dir_at"),
        FfiCall.Fn1(PredefImpl.prog_core_list_dir_at(_))
      )
      .add(
        IoFile.external("native_create_dir"),
        FfiCall.Fn2(PredefImpl.prog_core_create_dir(_, _))
      )
      .add(
        IoFile.external("native_create_dir_at"),
        FfiCall.Fn3(PredefImpl.prog_core_create_dir_at(_, _, _))
      )
      .add(
        IoFile.external("native_remove"),
        FfiCall.Fn2(remove(_, _))
      )
      .add(
        IoFile.external("native_remove_at"),
        FfiCall.Fn3(PredefImpl.prog_core_remove_at(_, _, _))
      )
      .add(
        IoFile.external("native_rename"),
        FfiCall.Fn3(PredefImpl.prog_core_rename(_, _, _))
      )
      .add(
        IoFile.external("native_rename_at"),
        FfiCall.Fn5(PredefImpl.prog_core_rename_at(_, _, _, _, _))
      )
      .add(
        IoFile.external("create_temp_file"),
        FfiCall.Fn3(PredefImpl.prog_core_create_temp_file(_, _, _))
      )
      .add(
        IoFile.external("create_temp_dir"),
        FfiCall.Fn2(PredefImpl.prog_core_create_temp_dir(_, _))
      )
      .add(
        IoProcess.external("get_env"),
        FfiCall.Fn1(PredefImpl.prog_core_get_env(_))
      )
      .add(
        IoProcess.external("env_names"),
        FfiCall.Const(JvmCommands.envNames)
      )
      .add(
        IoProcess.external("native_spawn_prepared"),
        FfiCall.Fn2(JvmCommands.spawnPrepared(_, _))
      )
      .add(
        IoProcess.external("native_capture_prepared"),
        FfiCall.Fn3(JvmCommands.capturePrepared(_, _, _))
      )
      .add(
        IoProcess.external("spawn"),
        FfiCall.Fn3(JvmCommands.spawn(_, _, _))
      )
      .add(
        IoProcess.external("wait"),
        FfiCall.Fn1(PredefImpl.prog_core_wait(_))
      )
      .add(
        IoProcess.external("terminate"),
        FfiCall.Fn1(PredefImpl.prog_core_terminate(_))
      )
      .add(
        IoProcess.external("kill"),
        FfiCall.Fn1(PredefImpl.prog_core_kill(_))
      )
      .add(
        IoProcess.external("poll"),
        FfiCall.Fn1(PredefImpl.prog_core_poll(_))
      )
      .add(
        IoProcess.external("wait_timeout"),
        FfiCall.Fn2(PredefImpl.prog_core_wait_timeout(_, _))
      )
      .add(
        IoTime.external("now_wall"),
        FfiCall.Const(PredefImpl.prog_core_now_wall)
      )
      .add(
        IoTime.external("now_mono"),
        FfiCall.Const(PredefImpl.prog_core_now_mono)
      )
      .add(
        IoTime.external("sleep"),
        FfiCall.Fn1(PredefImpl.prog_core_sleep(_))
      )
      .add(
        IoSystem.external("working_dir"),
        FfiCall.Const(JvmSystem.workingDir)
      )
      .add(
        IoSystem.external("home_dir"),
        FfiCall.Const(JvmSystem.homeDir)
      )
      .add(
        IoSystem.external("hostname"),
        FfiCall.Const(JvmSystem.hostname)
      )
      .add(
        IoSystem.external("process_id"),
        FfiCall.Const(JvmSystem.processId)
      )
      .add(
        IoSystem.external("available_parallelism"),
        FfiCall.Const(JvmSystem.availableParallelism)
      )
      .add(
        IoSystem.external("native_platform"),
        FfiCall.Const(JvmSystem.nativePlatform)
      )
      .add(
        IoTerminal.external("is_terminal"),
        FfiCall.Fn1(JvmTerminal.isTerminal(_))
      )
      .add(
        IoTerminal.external("terminal_size"),
        FfiCall.Fn1(PredefImpl.prog_core_terminal_size(_))
      )
}
