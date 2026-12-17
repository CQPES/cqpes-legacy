import os
import sys
from typing import Optional

__all__ = [
    "_setup_tensorflow",
    "_setup_jax",
]


def _setup_tensorflow(
    use_gpu: bool = False,
    *,
    gpu_policy: Optional[str] = None,
) -> None:
    """Initialise TensorFlow with an explicit GPU policy.

    CQPES uses TensorFlow for two very different jobs:

    * the classic ``lm`` engine, where TF **is** the training engine;
    * checkpoint (de)serialization, where the JAX ``rnc-lm`` engine only needs
      Keras' HDF5 writer.

    In the second case TF must not touch the GPU: TF 2.x reserves (nearly) the
    whole device on its first allocation, which starves the JAX engine running
    in the same process (observed as ``RESOURCE_EXHAUSTED: Out of memory while
    trying to allocate 1.03 GiB`` on a 24 GB card).

    Args:
        use_gpu: historical flag; ``False`` means ``gpu_policy="hidden"``.
        gpu_policy: ``"hidden"`` -- TF sees no GPU (serialization only);
            ``"growth"`` -- TF uses the GPU but grows on demand; ``"full"`` --
            TF may reserve the device (classic LM training).  ``None`` follows
            ``use_gpu``.

    Note:
        ``"hidden"`` hides the device from TF *only*, via
        ``tf.config.set_visible_devices([], "GPU")``.  It deliberately does not
        set ``CUDA_VISIBLE_DEVICES=-1``: that variable is process wide, so it
        would also send a JAX engine initialised later in the same process
        (``cqpes test``/``export`` with a ``jaxpip`` model, and the whole
        ``rnc-lm`` path) to the CPU.
    """
    if gpu_policy is None:
        gpu_policy = "full" if use_gpu else "hidden"

    if gpu_policy not in ("hidden", "growth", "full"):
        raise ValueError(
            f"gpu_policy must be 'hidden', 'growth' or 'full', got {gpu_policy!r}"
        )

    # env
    os.environ["TF_CPP_MIN_LOG_LEVEL"] = "3"

    if "TF_USE_LEGACY_KERAS" not in os.environ:
        os.environ["TF_USE_LEGACY_KERAS"] = "1"

    if gpu_policy != "full":
        # belt and braces: even if the device stays visible, make TF grow
        # instead of reserving the whole card
        os.environ.setdefault("TF_FORCE_GPU_ALLOW_GROWTH", "true")

    # keras: this project is written against the Keras 2 API (``tf_keras``).
    # ``tf.keras`` resolves to Keras 3 as soon as that package is installed, and
    # Keras 3 layers lack attributes the code relies on (``Dense.input_shape``),
    # so bind Keras 2 explicitly -- both in ``sys.modules`` (for ``import
    # tensorflow.keras``) and as the ``tf.keras`` attribute (for code that
    # imported TF first), so that import order cannot decide which one a layer
    # comes from.
    try:
        import tf_keras as keras2

        sys.modules["keras"] = keras2
        sys.modules["tensorflow.keras"] = keras2
    except ImportError:
        keras2 = None

    # tensorflow
    import tensorflow as tf

    if keras2 is not None:
        tf.keras = keras2

    tf.get_logger().setLevel("ERROR")

    if gpu_policy == "hidden":
        try:
            tf.config.set_visible_devices([], "GPU")
        except Exception:
            pass
    elif gpu_policy == "growth":
        try:
            for device in tf.config.list_physical_devices("GPU"):
                tf.config.experimental.set_memory_growth(device, True)
        except Exception:
            pass

    # precision
    if tf.keras.backend.floatx() != "float64":
        tf.keras.backend.set_floatx("float64")

    # register isru
    def _isru(x):
        return x / tf.sqrt(tf.square(x) + 1.0)

    if "isru" not in tf.keras.utils.get_custom_objects():
        tf.keras.utils.get_custom_objects().update({"isru": _isru})


def _setup_jax() -> None:
    if "XLA_PYTHON_CLIENT_PREALLOCATE" not in os.environ:
        os.environ["XLA_PYTHON_CLIENT_PREALLOCATE"] = "false"

    import jax

    # jax precision
    if not jax.config.read("jax_enable_x64"):
        jax.config.update("jax_enable_x64", True)
