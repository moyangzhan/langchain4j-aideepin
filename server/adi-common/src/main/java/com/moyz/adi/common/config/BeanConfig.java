package com.moyz.adi.common.config;

import com.baomidou.mybatisplus.annotation.DbType;
import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.extension.plugins.MybatisPlusInterceptor;
import com.baomidou.mybatisplus.extension.plugins.inner.BlockAttackInnerInterceptor;
import com.baomidou.mybatisplus.extension.plugins.inner.DynamicTableNameInnerInterceptor;
import com.baomidou.mybatisplus.extension.plugins.inner.PaginationInnerInterceptor;
import com.baomidou.mybatisplus.spring.MybatisSqlSessionFactoryBean;
import com.fasterxml.jackson.annotation.JsonInclude;
import com.moyz.adi.common.base.SearchEngineRespTypeHandler;
import com.moyz.adi.common.base.UUIDTypeHandler;
import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.SearchEngineResp;
import com.moyz.adi.common.entity.AiModel;
import com.moyz.adi.common.service.ModelPlatformService;
import com.moyz.adi.common.languagemodel.DashScopeEmbeddingModelService;
import com.moyz.adi.common.languagemodel.OpenAiEmbeddingModelService;
import com.moyz.adi.common.util.AdiPropertiesUtil;
import com.moyz.adi.common.util.LocalDateTimeUtil;
import com.moyz.adi.common.util.SpringUtil;
import com.pgvector.PGvector;
import dev.langchain4j.model.embedding.EmbeddingModel;
import dev.langchain4j.model.embedding.onnx.allminilml6v2.AllMiniLmL6V2EmbeddingModel;
import dev.langchain4j.model.embedding.onnx.bgesmallzhv15.BgeSmallZhV15EmbeddingModel;
import jakarta.annotation.Resource;
import lombok.extern.slf4j.Slf4j;
import org.apache.ibatis.session.SqlSessionFactory;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.context.annotation.DependsOn;
import org.springframework.context.annotation.Primary;
import org.springframework.core.io.support.PathMatchingResourcePatternResolver;
import org.springframework.core.task.AsyncTaskExecutor;
import org.springframework.http.client.BufferingClientHttpRequestFactory;
import org.springframework.http.client.SimpleClientHttpRequestFactory;
import org.springframework.scheduling.concurrent.ThreadPoolTaskExecutor;
import org.springframework.validation.beanvalidation.LocalValidatorFactoryBean;
import org.springframework.web.client.RestTemplate;
import tools.jackson.databind.DeserializationFeature;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.json.JsonMapper;

import javax.sql.DataSource;
import java.util.UUID;
import java.util.function.Supplier;

@Slf4j
@Configuration
public class BeanConfig {

    @Resource
    private AdiProperties adiProperties;

    @Bean
    public RestTemplate restTemplate() {
        log.info("Configuration:create restTemplate");
        SimpleClientHttpRequestFactory requestFactory = new SimpleClientHttpRequestFactory();
        // 设置建立连接超时时间  毫秒
        requestFactory.setConnectTimeout(60000);
        // 设置读取数据超时时间  毫秒
        requestFactory.setReadTimeout(60000);
        RestTemplate restTemplate = new RestTemplate();
        // 注册LOG拦截器
//        restTemplate.setInterceptors(Lists.newArrayList(new LogClientHttpRequestInterceptor()));
        restTemplate.setRequestFactory(new BufferingClientHttpRequestFactory(requestFactory));

        return restTemplate;
    }

    @Bean
    @Primary
    public JsonMapper objectMapper() {
        log.info("Configuration:create objectMapper");
        JsonMapper objectMapper = JsonMapper.builder()
                .changeDefaultPropertyInclusion(value -> value.withValueInclusion(JsonInclude.Include.NON_NULL))
                .disable(DeserializationFeature.FAIL_ON_UNKNOWN_PROPERTIES)
                .addModule(LocalDateTimeUtil.getSimpleModule())
                .build();
        return objectMapper;
    }

    @Bean(name = "mainExecutor")
    @Primary
    public AsyncTaskExecutor mainExecutor() {
        int processorsNum = Runtime.getRuntime().availableProcessors();
        log.info("mainExecutor,processorsNum:{}", processorsNum);
        ThreadPoolTaskExecutor executor = new ThreadPoolTaskExecutor();
        executor.setCorePoolSize(processorsNum * 2);
        executor.setMaxPoolSize(100);
        executor.setQueueCapacity(500);
        executor.setKeepAliveSeconds(60);
        executor.setAllowCoreThreadTimeOut(true);
        executor.setRejectedExecutionHandler(new java.util.concurrent.ThreadPoolExecutor.CallerRunsPolicy());
        return executor;
    }

    @Bean(name = "imagesExecutor")
    public AsyncTaskExecutor imagesExecutor() {
        int processorsNum = Runtime.getRuntime().availableProcessors();
        ThreadPoolTaskExecutor executor = new ThreadPoolTaskExecutor();
        log.info("imagesExecutor corePoolSize:{},maxPoolSize:{}", processorsNum, processorsNum * 2);
        executor.setCorePoolSize(processorsNum);
        executor.setMaxPoolSize(processorsNum * 2);
        executor.setQueueCapacity(200);
        executor.setKeepAliveSeconds(60);
        executor.setAllowCoreThreadTimeOut(true);
        executor.setRejectedExecutionHandler(new java.util.concurrent.ThreadPoolExecutor.CallerRunsPolicy());
        return executor;
    }

    @Bean
    @Primary
    public SqlSessionFactory sqlSessionFactory(DataSource dataSource)
            throws Exception {
        MybatisSqlSessionFactoryBean bean = new MybatisSqlSessionFactoryBean();
        bean.setDataSource(dataSource);
        MybatisPlusInterceptor interceptor = new MybatisPlusInterceptor();
// Pagination plugin
        // 分页插件
        interceptor.addInnerInterceptor(new PaginationInnerInterceptor(DbType.POSTGRE_SQL));
        // 防止全表更新
        interceptor.addInnerInterceptor(new BlockAttackInnerInterceptor());
// Dynamic table name
        // 动态表名
        DynamicTableNameInnerInterceptor dynamicTableNameInnerInterceptor = new DynamicTableNameInnerInterceptor();
        dynamicTableNameInnerInterceptor.setTableNameHandler(
                new EmbeddingTableNameHandler("adi_knowledge_base_embedding")
        );
        interceptor.addInnerInterceptor(dynamicTableNameInnerInterceptor);

        bean.setPlugins(interceptor);
        bean.setMapperLocations(
                new PathMatchingResourcePatternResolver().getResources("classpath*:/mapper/*.xml"));
        MybatisConfiguration configuration = bean.getConfiguration();
        if (null == configuration) {
            configuration = new MybatisConfiguration();
            bean.setConfiguration(configuration);
        }
        bean.getConfiguration().getTypeHandlerRegistry().register(PGvector.class, PostgresVectorTypeHandler.class);
        bean.getConfiguration().getTypeHandlerRegistry().register(SearchEngineResp.class, SearchEngineRespTypeHandler.class);
        bean.getConfiguration().getTypeHandlerRegistry().register(UUID.class, UUIDTypeHandler.class);
        return bean.getObject();
    }

    /**
     * 初始化EmbeddingModel(单例),根据配置的embeddingModel选择不同的实现
     *
     * @return EmbeddingModel实例
     */
    @Bean
    @DependsOn("initializer")
    public EmbeddingModel initEmbeddingModel() {
        if (adiProperties.getEmbeddingModel().equals(AdiConstant.EmbeddingModel.ALL_MINILM_L6)) {
            return new AllMiniLmL6V2EmbeddingModel();
        }
        if (adiProperties.getEmbeddingModel().equalsIgnoreCase(AdiConstant.EmbeddingModel.BGE_SMALL_ZH_V15)) {
            return new BgeSmallZhV15EmbeddingModel();
        }
        ModelPlatformService modelPlatformService = SpringUtil.getBean(ModelPlatformService.class);
        AiModel aiModel = AdiPropertiesUtil.getEmbeddingModelByProperty(adiProperties);
        if (aiModel.getPlatform().equals(AdiConstant.ModelPlatform.DASHSCOPE)) {
            return buildRemoteEmbeddingModel(() -> new DashScopeEmbeddingModelService(aiModel, modelPlatformService.getByName(aiModel.getPlatform())).buildModel());
        } else if (aiModel.getPlatform().equals(AdiConstant.ModelPlatform.OPENAI)) {
            return buildRemoteEmbeddingModel(() -> new OpenAiEmbeddingModelService(aiModel, modelPlatformService.getByName(aiModel.getPlatform())).buildModel());
        } else {
            throw new RuntimeException("Unsupported embedding model: " + adiProperties.getEmbeddingModel());
        }
    }

    /**
     * Wraps any embedding model build failure in one actionable message and stops the boot.
     * The most common cause is a platform API key that is missing or fails to decrypt
     * after the AES key changed; network and configuration errors surface the same way.
     */
    private EmbeddingModel buildRemoteEmbeddingModel(Supplier<EmbeddingModel> builder) {
        try {
            return builder.get();
        } catch (RuntimeException e) {
            throw new RuntimeException("Failed to build the embedding model, the platform API key is missing or "
                    + "failed to decrypt. Restore the previous AES key to boot, re-encrypt credentials in the admin "
                    + "console, or fill in the key again", e);
        }
    }

//    @Bean(name = "queryRouterRagService")
//    public RAGService queryRouterRagService() {
//        RAGService ragService = new RAGService("adi_advanced_rag_query_embedding", dataBaseUrl, dataBaseUserName, dataBasePassword);
//        ragService.init();
//        return ragService;
//    }

    @Bean(name = "beanValidator")
    public LocalValidatorFactoryBean validator() {
        return new LocalValidatorFactoryBean();
    }
}
