"""Propagate distributed worker failures and own their process lifetime."""
import asyncio
from contextlib import contextmanager
import math
import subprocess

import pySecDec.disteval as disteval


@contextmanager
def managed_workers():
    # DistevalLibrary runs preparation and integration in separate asyncio.run
    # calls. Monitor both: upstream readers swallow errors and leave pending
    # RPCs (including the scheduler's drain) waiting forever after EOF.
    running, processes = [], []
    watch = None
    original_launch = disteval.launch_worker
    original_prepare = disteval.prepare_eval
    original_eval = disteval.do_eval
    original_call_cb = disteval.Worker.call_cb

    def call_cb(worker, method, args, callback, callback_args=()):
        if method == "integrate" and not args[-1]:
            original_callback = callback

            def callback(result, error, responding_worker, *extra):
                if error is not None or not all(math.isfinite(x) for x in result[0]):
                    # There is no contour parameter to reduce. Upstream
                    # would reschedule the same NaN indefinitely.
                    raise disteval.WorkerException(
                        f"Nonfinite integral from {responding_worker.name}, kernel {args[0]}, "
                        f"without contour deformation; error {error!r}; arguments {args!r}")
                return original_callback(result, error, responding_worker, *extra)

        return original_call_cb(worker, method, args, callback, callback_args)

    async def launch(command, dirname):
        disteval.log(f"running: {command}")
        if isinstance(command, str):
            process = await asyncio.create_subprocess_shell(
                command, stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        else:
            process = await asyncio.create_subprocess_exec(
                *command, stdin=subprocess.PIPE, stdout=subprocess.PIPE)
        processes.append(process)
        process.stdin.write(disteval.encode_message((0, "start", (dirname,))))
        answer = await process.stdout.readline()
        if not answer:
            code = await process.wait()
            raise disteval.WorkerException(f"Worker {command!r} exited during startup with code {code}; see worker stderr")
        try:
            _, name, error = disteval.decode_message(answer)
        except Exception as error:
            raise disteval.WorkerException(f"Worker {command!r} sent an invalid startup reply: {answer!r}") from error
        if error is not None:
            raise disteval.WorkerException(f"Worker {command!r} failed during startup: {error}")
        worker = disteval.Worker(process, name=name)
        running.append(worker)
        if watch is not None:
            watch(worker)
        disteval.log(f"worker {name} connected")
        return worker

    async def guarded(operation, *args, **kwargs):
        nonlocal watch
        failed = asyncio.get_running_loop().create_future()
        callbacks = []

        def observe(worker):
            def exited(task):
                if not failed.done():
                    failed.set_result(worker)
            worker.reader_task.add_done_callback(exited)
            callbacks.append((worker.reader_task, exited))

        watch = observe
        for worker in running:
            observe(worker)
        task = asyncio.create_task(operation(*args, **kwargs))
        try:
            await asyncio.wait((task, failed), return_when=asyncio.FIRST_COMPLETED)
            if failed.done():
                worker = failed.result()
                code = worker.process.returncode
                status = f" with exit code {code}" if code is not None else ""
                raise disteval.WorkerException(f"Worker {worker.name} disconnected{status}; see worker stderr and reader log")
            return await task
        finally:
            watch = None
            for reader, callback in callbacks:
                reader.remove_done_callback(callback)
            failed.cancel()
            task.cancel()
            await asyncio.gather(task, return_exceptions=True)

    async def stop():
        for worker in running:
            worker.reader_task.cancel()
        for process in processes:
            process.stdin.close()
            try:
                process.kill()
            except ProcessLookupError:
                pass
        await asyncio.gather(*(worker.reader_task for worker in running), return_exceptions=True)
        await asyncio.gather(*(process.communicate() for process in processes))

    disteval.launch_worker = launch
    disteval.Worker.call_cb = call_cb
    disteval.prepare_eval = lambda *args, **kwargs: guarded(original_prepare, *args, **kwargs)
    disteval.do_eval = lambda *args, **kwargs: guarded(original_eval, *args, **kwargs)
    try:
        yield
    finally:
        try:
            asyncio.run(stop())
        finally:
            disteval.launch_worker = original_launch
            disteval.prepare_eval = original_prepare
            disteval.do_eval = original_eval
            disteval.Worker.call_cb = original_call_cb
