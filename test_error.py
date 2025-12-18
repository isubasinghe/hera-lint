from hera.workflows import DAG, Container, Parameter, Task, Workflow

with Workflow(generate_name="error-test-", entrypoint="d") as w:
    # Template that outputs nothing
    producer = Container(
        name="producer",
        image="docker/whalesay:latest",
        command=["cowsay"],
        # Note: no outputs parameter!
    )
    
    # Template that needs input "data"
    consumer = Container(
        name="consumer",
        image="docker/whalesay:latest",
        command=["cowsay"],
        args=["{{inputs.parameters.data}}"],
        inputs=Parameter(name="data"),
    )
    
    with DAG(name="d"):
        # t1 produces nothing
        t1 = Task(name="step1", template=producer)
        
        # ERROR: t2 needs "data" but t1 doesn't output it
        # and no arguments are passed!
        t2 = Task(name="step2", template=consumer)  # Missing: arguments=t1.get_parameter("data")
        
        t1 >> t2
