"""Run WolframMCP with an asyncio-native stdio transport.

The MCP Python SDK version used by WolframMCP reads standard input through an
AnyIO worker thread.  On hosts where that worker-thread read stalls, this
adapter keeps the upstream server and tools unchanged and replaces only the
stdio transport.
"""

from __future__ import annotations

import asyncio
import sys
from contextlib import asynccontextmanager

import anyio
import anyio.lowlevel
import mcp.server.fastmcp.server as fastmcp_server
import mcp.types as types
from mcp.shared.message import SessionMessage


@asynccontextmanager
async def asyncio_stdio_server(stdin=None, stdout=None):
    if stdin is not None or stdout is not None:
        raise ValueError("Custom stdin/stdout streams are not supported")

    incoming_writer, incoming = anyio.create_memory_object_stream(0)
    outgoing, outgoing_reader = anyio.create_memory_object_stream(0)

    async def read_stdin() -> None:
        reader = asyncio.StreamReader()
        protocol = asyncio.StreamReaderProtocol(reader)
        await asyncio.get_running_loop().connect_read_pipe(
            lambda: protocol, sys.stdin.buffer
        )

        try:
            async with incoming_writer:
                while line := await reader.readline():
                    try:
                        message = types.JSONRPCMessage.model_validate_json(line)
                    except Exception as exc:
                        await incoming_writer.send(exc)
                        continue
                    await incoming_writer.send(SessionMessage(message))
        except anyio.ClosedResourceError:
            await anyio.lowlevel.checkpoint()

    async def write_stdout() -> None:
        try:
            async with outgoing_reader:
                async for session_message in outgoing_reader:
                    payload = session_message.message.model_dump_json(
                        by_alias=True, exclude_none=True
                    )
                    sys.stdout.write(payload + "\n")
                    sys.stdout.flush()
        except anyio.ClosedResourceError:
            await anyio.lowlevel.checkpoint()

    async with anyio.create_task_group() as task_group:
        task_group.start_soon(read_stdin)
        task_group.start_soon(write_stdout)
        try:
            yield incoming, outgoing
        finally:
            task_group.cancel_scope.cancel()


fastmcp_server.stdio_server = asyncio_stdio_server

from wolfram_mcp.server import run  # noqa: E402


if __name__ == "__main__":
    run()
