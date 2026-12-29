import assert from "node:assert/strict"
import { spawn } from "node:child_process"
import { readFileSync } from "node:fs"
import { join } from "node:path"
import { setTimeout as delay } from "node:timers/promises"

const port = 31000 + (process.pid % 9000)
const url = `http://127.0.0.1:${port}`
const gas = "0xf00000"
let id = 0
let from

export const word = n => BigInt.asUintN(256, BigInt(n)).toString(16).padStart(64, "0")

async function rpc(method, params) {
    const request = { jsonrpc: "2.0", id: ++id, method, params }
    const response = await fetch(url, {
        method: "POST", headers: { "Content-Type": "application/json" },
        body: JSON.stringify(request), signal: AbortSignal.timeout(8000),
    })
    assert.equal(response.status, 200)
    const body = await response.json()
    assert.equal(body.id, request.id)
    return body
}

async function result(method, params) {
    const body = await rpc(method, params)
    if (body.error) throw new Error(JSON.stringify(body.error))
    return body.result
}

export async function localChain(run) {
    const chain = spawn("anvil", [
        "--host", "127.0.0.1", "--port", String(port), "--chain-id", String(port),
        "--hardfork", "cancun", "--silent",
    ], { stdio: ["ignore", "ignore", "inherit"] })
    try {
        for (let attempt = 0; attempt < 50; attempt++) {
            assert.equal(chain.exitCode, null, "Anvil exited during startup")
            try {
                if (await result("eth_chainId", []) === "0x" + port.toString(16)) break
            } catch (e) {
                if (e.cause?.code !== "ECONNREFUSED") throw e
            }
            await delay(100)
        }
        assert.equal(await result("eth_chainId", []), "0x" + port.toString(16))
        assert.equal(chain.exitCode, null)
        from = (await result("eth_accounts", []))[0]
        await run()
    } finally {
        chain.kill()
    }
}

export async function send(tx) {
    const hash = await result("eth_sendTransaction", [{ from, gas, ...tx }])
    for (let i = 0; i < 100; i++) {
        const receipt = await result("eth_getTransactionReceipt", [hash])
        if (receipt) return receipt
        await delay(30)
    }
    throw new Error("No receipt for " + hash)
}

export async function deploy(directory, name, checkSize = false) {
    const read = suffix => "0x" + readFileSync(join(directory, name + suffix), "utf8").trim()
    const data = read(".bin")
    const runtime = read(".runtime.bin")
    const bytes = runtime.length / 2 - 1
    if (checkSize && bytes > 24576) {
        const estimate = await rpc("eth_estimateGas", [{ from, data, gas }])
        assert.match(estimate.error?.message ?? "", /CreateContractSizeLimit/)
        assert.equal((await send({ data })).status, "0x0")
        console.log(`${name}: ${bytes} bytes, creation refused by the size limit`)
        return null
    }
    const receipt = await send({ data })
    assert.equal(receipt.status, "0x1", "deployment failed for " + name)
    const to = receipt.contractAddress
    assert.equal(await result("eth_getCode", [to, "latest"]), runtime)
    return { to, bytes, gas: Number(receipt.gasUsed) }
}

export async function call(to, hex, value = "0x0") {
    const r = await rpc("eth_call", [{ from, to, gas, data: "0x" + hex, value }, "latest"])
    if (!r.error) return "return " + r.result
    assert.match(r.error.message, /revert/i)
    assert.equal(typeof r.error.data, "string")
    return "revert " + r.error.data
}

export async function balance(to) {
    return BigInt(await result("eth_getBalance", [to, "latest"]))
}

export async function storageZero(to) {
    return BigInt(await result("eth_getStorageAt", [to, "0x0", "latest"]))
}
