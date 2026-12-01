"""Authenticated private capture envelopes; never print raw bytes or key material."""

from __future__ import annotations

import argparse
import base64
import hashlib
import json
import os
from pathlib import Path

from cryptography.hazmat.primitives import hashes, serialization
from cryptography.hazmat.primitives.asymmetric import padding, rsa
from cryptography.hazmat.primitives.ciphers.aead import AESGCM


def recipient(path):
    key = serialization.load_pem_public_key(Path(path).read_bytes())
    if not isinstance(key, rsa.RSAPublicKey) or key.key_size < 3072:
        raise ValueError("Reviewed RSA recipient of at least3072bits required")
    return key


def _aad(header):
    return json.dumps(header, sort_keys=True, separators=(",", ":")).encode()


def seal(data, public_path, run_id):
    public = recipient(public_path)
    header = {
        "schema_id": "nordicnumbers.private-model-capture/v1",
        "run_id": run_id,
        "recipient_sha256": hashlib.sha256(Path(public_path).read_bytes()).hexdigest(),
        "plaintext_sha256": hashlib.sha256(data).hexdigest(),
    }
    key = AESGCM.generate_key(bit_length=256)
    nonce = os.urandom(12)
    wrapped = public.encrypt(
        key,
        padding.OAEP(
            mgf=padding.MGF1(hashes.SHA256()), algorithm=hashes.SHA256(), label=None
        ),
    )
    cipher = AESGCM(key).encrypt(nonce, data, _aad(header))
    return {
        "header": header,
        "wrapped_key": base64.b64encode(wrapped).decode(),
        "nonce": base64.b64encode(nonce).decode(),
        "ciphertext": base64.b64encode(cipher).decode(),
    }


def unseal(envelope, private_path):
    private = serialization.load_pem_private_key(
        Path(private_path).read_bytes(), password=None
    )
    key = private.decrypt(
        base64.b64decode(envelope["wrapped_key"], validate=True),
        padding.OAEP(
            mgf=padding.MGF1(hashes.SHA256()), algorithm=hashes.SHA256(), label=None
        ),
    )
    data = AESGCM(key).decrypt(
        base64.b64decode(envelope["nonce"], validate=True),
        base64.b64decode(envelope["ciphertext"], validate=True),
        _aad(envelope["header"]),
    )
    if hashlib.sha256(data).hexdigest() != envelope["header"]["plaintext_sha256"]:
        raise ValueError("Private capture digest mismatch")
    return data


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--envelope", type=Path, required=True)
    parser.add_argument("--private-key", type=Path, required=True)
    parser.add_argument("--output-tar-gz", type=Path, required=True)
    args = parser.parse_args()
    data = unseal(json.loads(args.envelope.read_text()), args.private_key)
    fd = os.open(args.output_tar_gz, os.O_CREAT | os.O_EXCL | os.O_WRONLY, 0o600)
    with os.fdopen(fd, "wb") as out:
        out.write(data)


if __name__ == "__main__":
    main()
