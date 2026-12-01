"""A real librdkafka mock broker with one controllable Produce response."""
import ctypes as c
import ctypes.util
import sys

lib = c.CDLL(ctypes.util.find_library("rdkafka"))


def api(name, result, *arguments):
    function = getattr(lib, "rd_kafka_" + name)
    function.restype, function.argtypes = result, arguments
    return function


pointer = c.c_void_p
configuration = api("conf_new", pointer)()
error = c.create_string_buffer(512)
configure = api("conf_set", c.c_int, pointer, c.c_char_p, c.c_char_p, c.c_char_p, c.c_size_t)
for key, value in [(b"log_level", b"0"), (b"test.mock.num.brokers", b"1")]:
    assert configure(configuration, key, value, error, len(error)) == 0, error.value
producer = api("new", pointer, c.c_int, pointer, c.c_char_p, c.c_size_t)(0, configuration, error, len(error))
assert producer, error.value
try:
    cluster = api("handle_mock_cluster", pointer, pointer)(producer)
    create_topic = api("mock_topic_create", c.c_int, pointer, c.c_char_p, c.c_int, c.c_int)
    for topic in sys.argv[1:]:
        assert create_topic(cluster, topic.encode(), 1, 1) == 0
    push_error = api("mock_push_request_errors_array", None, pointer, c.c_int16, c.c_size_t, c.POINTER(c.c_int))
    clear_errors = api("mock_clear_request_errors", None, pointer, c.c_int16)
    print(api("mock_cluster_bootstraps", c.c_char_p, pointer)(cluster).decode(), flush=True)
    for command in sys.stdin:
        if command.strip() == "fail":
            # Kafka Produce=0; TOPIC_AUTHORIZATION_FAILED=29 is non-retryable.
            push_error(cluster, 0, 1, (c.c_int * 1)(29))
        else:
            assert command.strip() == "allow"
            clear_errors(cluster, 0)
        print("ok", flush=True)
finally:
    api("destroy", None, pointer)(producer)
